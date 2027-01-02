;;;; commands.scm — Transcript rebuild, run stats, shell mode, slash commands, snapshots, and agent-turn loop.

(import (chicken base)
        (chicken file)
        (chicken format)
        (chicken pathname)
        (chicken port)
        (chicken process-context)
        (chicken string)
        (srfi 4))

;;; ---------------------------------------------------------------------------
;;; Agent loop actions inside TUI
;;; ---------------------------------------------------------------------------

;;; Rebuild what the screen showed from a stored transcript (-c, --resume, /resume).

(define (transcript->display-items items shell-name #!optional cfg)
  (let ((out '()) (tools (make-hash-table equal?)))
    (define (push! it) (set! out (cons it out)))
    (define (add-tool! id args)
      (let* ((a (if (string? args) (or (json-parse-safe args) '()) args))
             (cmd (and (pair? a) (json-alist-ref a "command" #f)))
             (to (if (pair? a) (tool-call-timeout a 120) 120))
             (it (make-tool-item id shell-name (if (string? cmd) cmd "") to 'pending "" #f #f)))
        (hash-table-set! tools id it)
        (push! it)))
    (define (set-result! id body)
      (let ((it (hash-table-ref/default tools id #f)))
        (when (and it (string? body))
          (receive (len err? end) (tool-result-status body)
            (vector-set! it 5 (cond (err? 'error) ((eq? end 'skipped) 'skipped) (else 'success)))
            (vector-set! it 6 (display-safe-text (substring body 0 len)))
            (vector-set! it 7 err?)
            (vector-set! it 10 (and (not (eq? end 'skipped)) end))))))
    (define (text-of content)
      (cond ((string? content) content)
            ((vector? content)
             (str-join (filter-map (lambda (b)
                                     (and (pair? b)
                                          (let ((t (json-alist-ref b "type" "")) (x (json-alist-ref b "text" #f)))
                                            (and (string? x) (member t '("text" "input_text" "output_text")) x))))
                                   (vector->list content))
                       "\n"))
            (else "")))
    (do ((i 0 (+ i 1))) ((= i (vector-length items)))
      (let ((it (gemini-view (vector-ref items i))))
        (when (pair? it)
          (let ((role (json-alist-ref it "role" #f)) (type (json-alist-ref it "type" #f)) (content (json-alist-ref it "content" #f))
                (thinking (item-thinking it)))
            ;; The transcript does not keep the label that stood beside the spinner
            (unless (string=? (str-trim thinking) "")
              (push! (vector 'assistant "" thinking (if cfg (spinner-label cfg) ""))))
            (cond
              ((equal? type "function_call") (add-tool! (json-alist-ref it "call_id" "") (json-alist-ref it "arguments" "{}")))
              ((equal? type "function_call_output") (set-result! (json-alist-ref it "call_id" "") (json-alist-ref it "output" "")))
              ((equal? role "tool") (set-result! (json-alist-ref it "tool_call_id" "") content))
              ((equal? role "user")
               (for-each (lambda (b) (set-result! (json-alist-ref b "tool_use_id" "")
                                                  (let ((c (json-alist-ref b "content" ""))) (if (string? c) c (text-of c)))))
                         (blocks-of content "tool_result"))
               (let ((t (without-harness-notes (text-of content))))
                 (when (> (string-length (str-trim t)) 0) (push! (vector 'user t #f)))))
              ((equal? role "assistant")
               (let ((t (text-of content))) (when (> (string-length (str-trim t)) 0) (push! (vector 'assistant t "" ""))))
               (for-each (lambda (b) (add-tool! (json-alist-ref b "id" "") (json-alist-ref b "input" '()))) (blocks-of content "tool_use"))
               (let ((tcs (json-alist-ref it "tool_calls" #f)))
                 (when (vector? tcs)
                   (for-each (lambda (tc)
                               (when (pair? tc)
                                 (let ((f (json-alist-ref tc "function" '())))
                                   (add-tool! (json-alist-ref tc "id" "") (if (pair? f) (json-alist-ref f "arguments" "{}") "{}")))))
                             (vector->list tcs))))))))))
    (reverse out)))

(define (tui-install-session! ts ss)
  (rpc-close! ts)
  (tui-cancel-active! ts #t)
  (ts-steer-queue-set! ts '())
  (ts-followup-queue-set! ts '())
  (ts-wake-queue-set! ts '())
  (ts-wake-after-queue-set! ts '())
  (ts-session-set! ts ss)
  (ed-hist-idx-set! (ts-editor ts) -1)
  (ts-flips-set! ts '())
  (ts-items-set! ts (transcript->display-items (ss-items-vec ss) (ss-shell-name ss) (ts-cfg ts)))
  (tui-clear-selection! ts)
  (ts-follow-end?-set! ts #t)
  (ts-dirty?-set! ts #t))

(define (tui-resume! ts dir #!optional paint)
  ;; At startup, draw the conversation before loading the tree. Inside the TUI,
  ;; keep the current session until the new one has loaded successfully.
  (let ((shown #f))
    (define (preview ss)
      (set! shown (ss-items-vec ss))
      (tui-install-session! ts ss)
      (paint))
    ;; The session that is open can have a command running. Its result must be in the file first.
    (when (and (ts-session ts) (string=? dir (ss-dir (ts-session ts))))
      (tui-cancel-active! ts #t))
    (let ((ss (handle-exceptions _ #f (session-load! (ts-cfg ts) dir #t (and paint preview)))))
      (cond ((not ss)
             (when shown
               (ts-session-set! ts #f)
               (ts-items-set! ts '()))
             (tui-append-item! ts (vector 'notice "Could not open that session." #t)))
            ((not (eq? shown (ss-items-vec ss))) (tui-install-session! ts ss))
            (else (ts-dirty?-set! ts #t))))))

(define (tui-fork-from-dir! ts orig-dir)
  (let ((ss (handle-exceptions _ #f (session-fork-from-dir! (ts-cfg ts) orig-dir #t))))
    (if (not ss)
        (tui-append-item! ts (vector 'notice "Could not fork that session." #t))
        (begin
          (tui-install-session! ts ss)
          (tui-flash! ts (string-append "forked · " (session-id ss)) 1800)))))

;; When resuming a session from another directory interactively, ask whether to
;; chdir into the session's directory or fork it into the current directory.
(define (tui-resume-or-ask-dir! ts dir)
  (let* ((meta (session-read-meta dir))
         (scwd (and meta (meta-str meta "cwd")))
         (cur (current-directory)))
    (if (and scwd (> (string-length scwd) 0) (not (string=? scwd cur)))
        (let ((exists? (directory-exists? scwd)))
          (tui-close-panels! ts)
          (ts-dir-prompt-set! ts (vector dir scwd exists? (if exists? 0 1)))
          (ts-dirty?-set! ts #t))
        (tui-resume! ts dir))))


;;; ---------------------------------------------------------------------------
;;; The run in progress: how long, how many tokens, how fast
;;; ---------------------------------------------------------------------------

;; A run lasts from your message until the model stops calling its tool. Tokens are
;; summed over every call of the run. Speed is output tokens over the time the calls
;; took, from request to last event: output a provider does not stream, such as hidden
;; reasoning or the arguments of a call, is generated in that time as well. While a call
;; still streams, its output is estimated at four characters a token.
;; Slots: #(0:start-ms 1:in 2:out 3:call-ms 4:live-chars 5:call-start-ms 6:unused
;;          7:cached 8:ttft-ms 9:calls 10:cost-usd 11:start-wall)
(define (tui-run-begin! ts)
  (when *rpc* (rpc-outcome-set! *rpc* #f))
  (ts-outcome-set! ts #f)
  (unless (ts-run ts)
    (ts-run-set! ts (vector (now-ms) 0 0 0 0 #f #f
                            0 #f 0 0.0 (sys-wall-clock #f)))))

(define (tui-run-delta! ts text)
  (let ((r (ts-run ts)))
    (when r
      (let ((now (now-ms)))
        (unless (vector-ref r 8) (vector-set! r 8 (max 0 (- now (vector-ref r 0)))))
        (vector-set! r 4 (+ (vector-ref r 4) (string-length text)))))))

(define (tui-run-call-end! ts usage)
  (let ((r (ts-run ts))
        (ss (ts-session ts)))
    (when r
      (when (vector-ref r 5)
        (vector-set! r 3 (+ (vector-ref r 3) (max 0 (- (now-ms) (vector-ref r 5))))))
      (vector-set! r 5 #f)
      (vector-set! r 4 0)
      (vector-set! r 9 (+ (vector-ref r 9) 1))
      (when usage
        (let ((in-t (vector-ref usage 0))
              (ca-t (vector-ref usage 1))
              (out-t (vector-ref usage 2)))
          (vector-set! r 1 (+ (vector-ref r 1) in-t))
          (vector-set! r 7 (+ (vector-ref r 7) ca-t))
          (vector-set! r 2 (+ (vector-ref r 2) out-t))
          (when ss
            (vector-set! r 10 (+ (vector-ref r 10)
                                 (usage-cost (ss-model ss) usage)))))))))

(define (tok-per-second tokens ms)
  (and (> tokens 0) (>= ms 250) (/ tokens (/ ms 1000.0))))

;; For the working row: 12s · ↑14.2K ↓40 · ~85 tok/s
(define (tui-run-live-text ts now)
  (let ((r (ts-run ts)))
    (if (not r)
        (fmt-duration (quotient (max 0 (- now (ts-turn-start-ms ts))) 1000))
        (let* ((live? (and (vector-ref r 5) #t))
               (ms (+ (vector-ref r 3) (if live? (- now (vector-ref r 5)) 0)))
               (tps (tok-per-second (+ (vector-ref r 2) (/ (vector-ref r 4) 4.0)) ms)))
          (string-append
           (fmt-duration (quotient (max 0 (- now (vector-ref r 0))) 1000))
           (if (> (+ (vector-ref r 1) (vector-ref r 2)) 0)
               (string-append " · ↑" (fmt-tokens (vector-ref r 1)) " ↓" (fmt-tokens (vector-ref r 2))) "")
           (if tps
               (string-append " · " (if live? "~" "") (number->string (inexact->exact (round tps))) " tok/s")
               ""))))))

;; Dimmed post-turn telemetry row shown beneath completed runs when *debug-view?* is #t.
(define (render-run-stats-row item width)
  (let* ((wall      (vector-ref item 1))
         (dur-ms    (vector-ref item 2))
         (ttft-ms   (vector-ref item 3))
         (in-tok    (vector-ref item 4))
         (ca-tok    (vector-ref item 5))
         (out-tok   (vector-ref item 6))
         (cost      (vector-ref item 8))
         (calls     (vector-ref item 9))
         (proto     (vector-ref item 10))
         (tps       (vector-ref item 11))
         (cache-pct (and (> in-tok 0) (> ca-tok 0)
                         (min 100 (inexact->exact (round (* 100.0 (/ ca-tok in-tok)))))))
         (tok-str   (and (> (+ in-tok out-tok) 0)
                         (string-append "↑" (fmt-tokens in-tok)
                                        (if cache-pct (string-append " (" (number->string cache-pct) "% cached)") "")
                                        " ↓" (fmt-tokens out-tok))))
         (tps-str   (and (number? tps) (> tps 0.0)
                         (string-append (fmt-fixed tps 1) " tok/s")))
         (cost-str  (and (number? cost) (> cost 0.0)
                         (string-append "$" (fmt-fixed cost 4)
                                        (if (memq proto '(claude-code codex grok)) " (sub)" ""))))
         (call-str  (and (> calls 0)
                         (string-append (number->string calls) (if (= calls 1) " call" " calls"))))
         (parts (filter identity
                        (list (and (string? wall) (> (string-length wall) 0) wall)
                              (fmt-precise-ms dur-ms)
                              (and (integer? ttft-ms) (string-append "ttft " (fmt-precise-ms ttft-ms)))
                              tok-str
                              tps-str
                              cost-str
                              call-str
                              (and proto (symbol->string proto))))))
    (truncate-to-width (string-append (gutter-pad) (theme-fg 'dim (str-join parts " · "))) width "…")))

(define (tui-run-end! ts interrupted? #!optional (failed? #f))
  (when (ts-run ts)
    (let* ((r (ts-run ts))
           (now (now-ms))
           (dur-ms (max 0 (- now (vector-ref r 0))))
           (dur (quotient dur-ms 1000))
           (in-tok (vector-ref r 1))
           (out-tok (vector-ref r 2))
           (stream-ms (vector-ref r 3))
           (ca-tok (vector-ref r 7))
           (ttft-ms (vector-ref r 8))
           (calls (vector-ref r 9))
           (cost (vector-ref r 10))
           (eff-ms (if (> stream-ms 0) stream-ms dur-ms))
           (tps (and (> out-tok 0) (>= eff-ms 10) (/ out-tok (/ eff-ms 1000.0))))
           (ss (ts-session ts)))
      (when tps (ts-last-tps-set! ts tps))
      (when (and *debug-view?* (> calls 0))
        (tui-append-item!
         ts
         (vector 'run-stats (sys-wall-clock #f) dur-ms ttft-ms
                 in-tok ca-tok out-tok stream-ms cost calls
                 (and ss (ss-proto ss)) tps)))
      (ts-run-set! ts #f)
      (ts-dirty?-set! ts #t)
      (tui-emit-progress! ts (if failed? 'error 'clear))
      (ts-outcome-set! ts (cond (interrupted? 'stopped) (failed? 'failed) (else 'done)))
      (when *rpc* (rpc-outcome-set! *rpc* (ts-outcome ts)))
      (when interrupted? (tui-append-item! ts (vector 'notice "Interrupted" #f)))
      (unless (or interrupted? (and ss (not (ss-interactive? ss))))
        (tui-alert! ts (string-append (tui-project-name) (if failed? ": failed after " ": done in ") (fmt-duration dur))
                    (tui-last-line ts (if failed? 'notice 'assistant)))))))

;;; ---------------------------------------------------------------------------
;;; Shell mode: the prompt as your own shell
;;; ---------------------------------------------------------------------------

;; "!" at the very start of the prompt is not text, it is a mode: the line is a command
;; for your shell, and the model gets the command and its output with your next message.
;; A second "!" keeps both from the model. A blank after the mark says nothing and is
;; not kept, so "! ls" and "!ls" are the same line. Typing, pasting and recalling
;; history all pass through here, so they agree.
(define (tui-absorb-shell-prefix! ts)
  (let ((ed (ts-editor ts)))
    (unless (ts-login-session ts)
      (let loop ()
        (let ((t (ed-text ed)) (mode (ts-shell-mode ts)))
          (when (> (string-length t) 0)
            (let ((c (string-ref t 0)))
              (when (or (and (char=? c #\!) (not (eq? mode 'private)))
                        (and mode (or (char=? c #\space) (char=? c #\tab))))
                (when (char=? c #\!)
                  (ts-shell-mode-set! ts (if mode 'private 'shared)))
                (ed-text-set! ed (substring t 1))
                (ed-cursor-set! ed (max 0 (- (ed-cursor ed) 1)))
                (loop)))))))))

;; Backspace at the start of a shell prompt takes the mark back: !! -> ! -> a message.
(define (tui-shell-mode-step-out! ts)
  (ts-shell-mode-set! ts (if (eq? (ts-shell-mode ts) 'private) 'shared #f))
  (ts-dirty?-set! ts #t))

;; What Up walks, newest first. In shell mode: your ! commands, from this run and earlier
;; ones. Else the messages of this session, along its current branch. A message sent in
;; this run comes back with its pills.
(define (tui-history-entries ts)
  (let ((ed (ts-editor ts)) (ss (ts-session ts)))
    (editor-history-ensure! ed)
    (cond
      ((not *session-history?*) (ed-history ed))
      ((ts-shell-mode ts) (filter (lambda (h) (str-prefix? "!" h)) (ed-history ed)))
      ((not ss) '())
      (else
       (let ((pilled (filter-map (lambda (h)
                                   (let ((sent (tui-pills-expand ts h 'model)))
                                     (and (not (string=? sent h)) (cons sent h))))
                                 (ed-history ed))))
         (map (lambda (p) (cond ((assoc p pilled) => cdr) (else p)))
              (session-prompts ss)))))))

;; History keeps a command with its mark, so an old command comes back as a command and
;; a draft comes back as the draft it was.
(define (tui-history! ts step!)
  (let ((ed (ts-editor ts)) (mode (ts-shell-mode ts)))
    (when mode
      (ed-text-set! ed (string-append (if (eq? mode 'private) "!!" "!") (ed-text ed)))
      (ts-shell-mode-set! ts #f))
    (step! ed)
    (tui-absorb-shell-prefix! ts)
    (ts-dirty?-set! ts #t)))

;;; ---------------------------------------------------------------------------
;;; Commands: one table, for completion, for /help and for the dispatcher's names
;;; ---------------------------------------------------------------------------

(define *slash-commands*
  '(("/models"     "[filter]"   "choose a model")
    ("/thinking"   "[level]"    "how hard it thinks")
    ("/login"      "[provider]" "manage providers or sign in")
    ("/logout"     "[provider]" "sign out")
    ("/resume"     "[id]"       "open another session")
    ("/tree"       ""           "branch or fork from an earlier turn")
    ("/name"       "[text]"     "name this session")
    ("/new"        ""           "start a new session")
    ("/clear"      ""           "start a new session")
    ("/rpc"        "[on|off]"   "allow this account to control this session")
    ("/btw"        "[question]" "ask without changing the conversation")
    ("/diff"       ""           "what is not committed")
    ("/export"     "[file]"     "write the conversation as markdown")
    ("/jobs"       ""           "what runs in the background")
    ("/usage"      ""           "plan and credit use per provider")
    ("/settings"   ""           "what config.sexp holds")
    ("/debug"      ""           "toggle debug telemetry (tok/s, ms timings, timestamps)")
    ("/transcript" ""           "where the model's memory is, and the meter")
    ("/help"       ""           "keys and commands")
    ("/quit"       ""           "leave")))

;; The commands the prompt could still become: its text is "/" and the start of a name.
(define (tui-completions ts)
  (let ((t (ed-text (ts-editor ts))) (c (ts-comp ts)))
    (if (and (not (ts-shell-mode ts)) (not (ts-login-session ts))
             (> (string-length t) 0) (char=? (string-ref t 0) #\/)
             (not (str-index-of t " ")) (not (str-index-of t "\n"))
             (not (and c (string=? (car c) t) (< (cdr c) 0))))
        (filter (lambda (e) (str-prefix? t (car e))) *slash-commands*)
        '())))

(define (tui-completion-index ts matches)
  (let ((c (ts-comp ts)) (t (ed-text (ts-editor ts))))
    (if (and c (string=? (car c) t) (pair? matches))
        (max 0 (min (cdr c) (- (length matches) 1)))
        0)))

(define (tui-completion-move! ts matches delta)
  (ts-comp-set! ts (cons (ed-text (ts-editor ts))
                         (modulo (+ (tui-completion-index ts matches) delta) (length matches))))
  (ts-dirty?-set! ts #t))

(define (render-completion-rows matches idx width max-rows)
  (let* ((n (length matches))
         (vis (max 1 (min n max-rows)))
         (start (max 0 (min (- idx (quotient vis 2)) (- n vis))))
         (label (lambda (e) (if (string=? (cadr e) "") (car e) (string-append (car e) " " (cadr e)))))
         (name-w (list-max (map (lambda (e) (string-length (label e))) matches) 0)))
    (let loop ((es (take (drop matches start) vis)) (i start) (acc '()))
      (if (null? es)
          (reverse acc)
          (let* ((e (car es))
                 (sel? (= i idx))
                 (pad (make-string (max 0 (- name-w (string-length (label e)))) #\space)))
            (loop (cdr es) (+ i 1)
                  (cons (truncate-to-width
                         (string-append " " (if sel? (theme-fg 'accent "›") " ")
                                        (make-string (- (gutter-width) 2) #\space)
                                        (theme-fg (if sel? 'accent 'text) (car e))
                                        (if (string=? (cadr e) "") "" (theme-fg 'dim (string-append " " (cadr e))))
                                        pad "   " (theme-fg 'dim (caddr e)))
                         width "…")
                        acc)))))))


(define (tui-start-llm-turn! ts #!optional (settings #f))
  (tui-apply-held-model! ts settings)
  (tui-run-begin! ts)
  (let ((ss (tui-ensure-session! ts)))
    (session-ingest-child-costs! ss)
    (session-ingest-name! ss)
    (if (session-over-budget? ss)
        (begin
          (ts-retry-set! ts #f)
          (tui-append-item! ts (vector 'notice
                                       (string-append "Session budget reached ($" (fmt-fixed (ss-total-cost ss) 4)
                                                      " / $" (fmt-fixed (ss-budget ss) 2)
                                                      "). Raise or clear the budget in `/settings` → `Agent & Safety` to continue.")
                                       #t))
          (tui-flash! ts "budget reached" 2500 #t)
          (ts-phase-set! ts 'idle)
          (tui-run-end! ts #f #t))
        (begin
          (session-renew-oauth! ss (ts-cfg ts))
          (tui-rotate-spinner! ts)
          (tui-emit-progress! ts 'indeterminate)
          (ts-turn-start-ms-set! ts (now-ms))
          (model-used! (ss-provider ss) (ss-model ss))
          ;; Add streaming assistant placeholder item
          (let* ((asst (vector 'assistant "" "" (ts-sp-label ts)))
                 (sync (vector asst #f #f 0))
                 (sys-p (build-system-prompt (ss-shell-name ss)
                                             (ss-proto ss) (session-prompt-files! ss (ts-cfg ts))
                                             #f (ss-interactive? ss)))
                 (req (prov-build-request (ss-proto ss) (ss-model ss) sys-p
                                          (ss-items-vec ss) (ss-shell-name ss)
                                          provider: (ss-provider ss)
                                          thinking: (ss-thinking ss)
                                          session-id: (session-id ss)
                                          default-timeout-s: (cfg-default-timeout-s (ts-cfg ts)))))
            (let ((ps (handle-exceptions exn
                        (begin
                          (tui-append-item! ts (vector 'notice (string-append "Request error: " (condition->message exn)) #t))
                          (ts-retry-set! ts #f)
                          (ts-phase-set! ts 'idle)
                          (tui-run-end! ts #f #t)
                          #f)
                        (prov-start-stream!
                         (ss-proto ss) (ss-base-url ss) (ss-api-key ss) req (ss-dir ss)
                         extra-headers: (ss-extra-headers ss) idle-s: (cfg-idle-s (ts-cfg ts))
                         ;; An automatic continuation cannot pause for a budget check.
                         on-continue: (and (not (ss-budget ss)) (lambda (ps) (tui-continue-response! ts ps sync)))
                         on-text: (lambda (d)
                                    (tui-run-delta! ts d)
                                    (vector-set! sync 1 #t))
                         on-thinking: (lambda (d)
                                        (tui-run-delta! ts d)
                                        (vector-set! sync 2 #t))))))
              (when ps
                (vector-set! (ts-run ts) 5 (now-ms))
                (tui-append-item! ts asst)
                (ts-stream-set! ts ps)
                (ts-stream-sync-set! ts sync)
                (ts-phase-set! ts 'streaming))))))))

;; Local prompts are #(text (provider model thinking) force?). Commands and RPC
;; messages have no selection of their own. A request can use only one model.
(define (tui-deliver-steering! ts)
  (let ((ss (tui-ensure-session! ts)))
    (let loop ((q (ts-steer-queue ts)) (settings #f) (forced? #f))
      (let ((next (and (pair? q) (vector? (car q)) (vector-ref (car q) 1))))
        (if (or forced? (null? q) (and settings next (not (equal? settings next))))
            (begin
              (ts-steer-queue-set! ts q)
              (tui-start-llm-turn! ts settings))
            (begin
              (tui-send-queued! ts ss (car q))
              (loop (cdr q) (or settings next) (and next (vector-ref (car q) 2)))))))))

(define (tui-start-next-tool! ts)
  (let ((tcs (ts-pending-tcs ts))
        (ss (ts-session ts)))
    (when (or (null? tcs) (pair? (ts-steer-queue ts))) (session-cache-stop! ss))
    (cond
      ;; Steering arrived while running tools: skip remaining unexecuted tool calls cleanly
      ((pair? (ts-steer-queue ts))
       (when (pair? tcs)
         (for-each (lambda (tc)
                     (let* ((cid (vector-ref tc 0))
                            (args (vector-ref tc 2))
                            (cmd (tool-call-command args))
                            (to (tool-call-timeout args (cfg-default-timeout-s (ts-cfg ts))))
                            (t-item (make-tool-item cid (ss-shell-name ss) cmd to 'skipped skipped-result #f #f)))
                       (tui-append-item! ts t-item)
                       (ts-tool-results-set! ts (cons (cons cid skipped-result)
                                                      (ts-tool-results ts)))))
                   tcs)
         (ts-pending-tcs-set! ts '()))
       (let ((edit-st (session-check-transcript-edit! ss))
             (res-list (reverse (ts-tool-results ts))))
         (when (eq? edit-st 'adopted)
           (tui-flash! ts "transcript · edited by the model" 1500))
         (when (string? edit-st)
           (tui-append-item! ts (vector 'notice edit-st #t)))
         (ts-tool-results-set! ts '())
         (tui-egress-check-and-continue! ts res-list edit-st #t)))
      ((null? tcs)
       ;; All tool calls in turn finished: check transcript edit, run egress gate, dispatch next LLM turn
       (let ((edit-st (session-check-transcript-edit! ss))
             (res-list (reverse (ts-tool-results ts))))
         (when (eq? edit-st 'adopted)
           (tui-flash! ts "transcript · edited by the model" 1500))
         (when (string? edit-st)
           (tui-append-item! ts (vector 'notice edit-st #t)))
         (ts-tool-results-set! ts '())
         (tui-egress-check-and-continue! ts res-list edit-st #f)))
      (else
       (let* ((tc (car tcs))
              (cid (vector-ref tc 0))
              (args (vector-ref tc 2))
              (cmd (tool-call-command args))
              (to (tool-call-timeout args (cfg-default-timeout-s (ts-cfg ts))))
              (sh (ss-shell-name ss))
              (t-item (make-tool-item cid sh cmd to 'pending "" #f)))
         (ts-pending-tcs-set! ts (cdr tcs))
         (tui-append-item! ts t-item)
         (let ((sj (shell-job-start! cid sh cmd to
                                     (session-child-env ss (ts-cfg ts) (ss-interactive? ss))
                                     (session-sandbox-spec (ts-cfg ts) ss))))
           (ts-tool-job-set! ts (cons sj t-item))
           (ts-phase-set! ts 'tool)))))))

(define (tui-stop-stream! ts)
  (ts-retry-set! ts #f)
  (when (ts-session ts) (session-cache-stop! (ts-session ts)))
  (when (ts-stream ts)
    (tui-flush-stream! ts (ts-stream ts) (now-ms) #t)
    (prov-abort! (ts-stream ts))
    (ts-stream-set! ts #f)
    (ts-stream-sync-set! ts #f)))

(define (tui-cancel-active! ts #!optional (discard? #f))
  (tui-stop-stream! ts)
  (when (ts-question ts) (tui-answer-question! ts #f))
  (when (ts-askpass ts)
    (tui-fifo-answer! (ts-askpass ts) #f)
    (ts-askpass-set! ts #f))
  (when (ts-secret ts)
    (tui-secret-answer! (vector-ref (ts-secret ts) 2) "refused")
    (ts-secret-set! ts #f))
  (when (ts-egress-gate ts)
    (ts-egress-gate-set! ts #f))
  (when (ts-tool-job ts)
    (let ((sj (car (ts-tool-job ts)))
          (it (cdr (ts-tool-job ts))))
      (shell-job-abort! sj)
      (vector-set! it 5 'error)
      (vector-set! it 6 (tui-shown-output ts sj))
      (vector-set! it 7 #t)
      (vector-set! it 9 (- (now-ms) (sj-start-ms sj)))
      (vector-set! it 10 'cancelled)))
  ;; Providers require one result per call, even if we quit during a batch.
  (when (eq? (ts-phase ts) 'tool)
    (let* ((ss (ts-session ts))
           (sj (and (ts-tool-job ts) (car (ts-tool-job ts))))
           (results (append (reverse (ts-tool-results ts))
                            (if sj
                                (list (cons (sj-call-id sj)
                                            (shell-job-format-result sj (ss-dir ss) (session-next-cmd-seq! ss) (ts-ephemeral-secrets ts))))
                                '())
                            (map (lambda (tc) (cons (vector-ref tc 0) cancelled-result))
                                 (ts-pending-tcs ts))))
           (edit (session-check-transcript-edit! ss)))
      (session-append-tool-results! ss results (and (string? edit) edit)
                                    (and (not discard?) (tui-capture-snapshot! ts)))))
  (ts-tool-job-set! ts #f)
  ;; Leaving, or another session: your command stops too, or its output would land there.
  (when (and discard? (ts-user-job ts)) (tui-cancel-user-job! ts))
  (unless (ts-user-job ts) (ts-ephemeral-secrets-set! ts '()))
  (when (ts-login-session ts)
    (login-abort! (ts-login-session ts))
    (ts-login-session-set! ts #f))
  (ts-pending-tcs-set! ts '())
  (ts-tool-results-set! ts '())
  (ts-wake-queue-set! ts '())
  (ts-wake-after-queue-set! ts '())
  (ts-phase-set! ts 'idle)
  (tui-run-end! ts #t)
  (when discard?
    (ts-outcome-set! ts #f)
    (tui-btw-close! ts))
  (when (tui-has-queued? ts)
    (tui-dequeue-to-editor! ts))
  ;; What stays queued is the output of your ! commands: into the transcript, as when
  ;; the model is idle.
  (let ((left (append (ts-steer-queue ts) (ts-followup-queue ts))))
    (ts-steer-queue-set! ts '())
    (ts-followup-queue-set! ts '())
    (for-each (lambda (m) (when (eq? (car m) 'command) (tui-send-queued! ts (ts-session ts) m))) left)))

;;; ---------------------------------------------------------------------------
;;; Slash commands
;;; ---------------------------------------------------------------------------

(define (tui-active-settings ts)
  (let ((ss (ts-session ts)) (cfg (ts-cfg ts)))
    (if ss (list (ss-provider ss) (ss-model ss) (ss-thinking ss))
        (let ((mp (cfg-display-model-provider cfg)))
          (list (cdr mp) (car mp) (model-resolve-thinking cfg (cdr mp) (car mp) (cfg-thinking cfg)))))))

(define (tui-selected-settings ts)
  (or (ts-held-model ts) (tui-active-settings ts)))

;; Remember choices at selection time. Replaying a queued prompt must not
;; overwrite the user's later preferences.
(define (tui-apply-model! ts prov id thinking save?)
  (let* ((cfg (ts-cfg ts))
         (level (model-resolve-thinking cfg prov id thinking)))
    (when thinking
      (handle-exceptions _ #f (model-used-put! prov id level)))
    (when save?
      (handle-exceptions _ #f (save-user-defaults! prov id)))
    (ts-held-model-set! ts (list prov id level))
    (if (eq? (ts-phase ts) 'idle)
        (tui-apply-held-model! ts)
        (tui-flash! ts (string-append "next · " id " · " level) 2000))))

;; Switch only at a request boundary, after all tool calls have results.
(define (tui-apply-held-model! ts #!optional (queued #f))
  (let ((choice (or queued (ts-held-model ts))))
    (when choice
      (when (equal? choice (ts-held-model ts)) (ts-held-model-set! ts #f))
      (unless (equal? choice (tui-active-settings ts))
        (let ((cfg (ts-cfg ts)) (prov (car choice)) (id (cadr choice)) (level (caddr choice)))
          (unless (equal? prov (cfg-provider cfg)) (cfg-base-url-set! cfg #f))
          (cfg-provider-set! cfg prov)
          (cfg-model-set! cfg id)
          (cfg-thinking-set! cfg level)
          (when (ts-session ts) (session-refresh-endpoint! (ts-session ts) cfg))
          (tui-flash! ts (string-append "model · " id " · " level) 2000))))))

(define (tui-apply-thinking! ts level)
  (let* ((cur (tui-selected-settings ts)) (prov (car cur)) (id (cadr cur)))
    (unless level (handle-exceptions _ #f (model-used-put! prov id #f)))
    (tui-apply-model! ts prov id level #f)))

;; Split "provider/model-id" at the first '/' so OpenRouter ids ("openrouter/a/b") stay intact.
(define (split-model-key k)
  (let ((sl (str-index-of k "/")))
    (and sl (> sl 0) (< (+ sl 1) (string-length k))
         (cons (substring k 0 sl) (substring k (+ sl 1))))))

;; Alt+N: cycle through favourite models (or recent models if no favourites are starred).
(define (tui-cycle-model! ts)
  (let* ((cfg (ts-cfg ts))
         (cur (tui-selected-settings ts))
         (cur-key (model-key (car cur) (cadr cur)))
         (pool (cond
                 ((pair? *favourites*) *favourites*)
                 (else
                  (let ((rec (map car (handle-exceptions _ '() (models-used-read)))))
                    (if (>= (length rec) 2)
                        (take rec (min 8 (length rec)))
                        (map (lambda (m) (model-key (me-provider m) (me-id m)))
                             (collect-available-models cfg (car cur) (cadr cur)))))))))
    (if (< (length pool) 2)
        (tui-flash! ts "star models in /models (ctrl+f) to cycle" 1800)
        (let* ((n (length pool))
               (at (let loop ((xs pool) (i 0))
                     (cond ((null? xs) -1)
                           ((string=? (car xs) cur-key) i)
                           (else (loop (cdr xs) (+ i 1))))))
               (next-key (list-ref pool (modulo (+ at 1) n)))
               (parts (split-model-key next-key)))
          (when parts
            (tui-apply-model! ts (car parts) (cdr parts) #f #f))))))

(define (tui-open-models-panel! ts #!optional (initial-query ""))
  (tui-close-panels! ts)
  (let* ((cfg (ts-cfg ts))
         (cur (tui-selected-settings ts))
         (cur-model (cadr cur))
         (cur-prov (car cur))
         (saved (user-saved-defaults))
         (saved-prov (vector-ref saved 0))
         (saved-model (vector-ref saved 1))
         (raw-models (collect-available-models cfg cur-prov cur-model))
         ;; when each model was last used; the one in use counts as used now
         (used (let* ((rows (handle-exceptions _ '() (models-used-read)))
                      (key (model-key cur-prov cur-model))
                      (row (assoc key rows)))
                 (cons (cons key (cons (now-epoch) (if row (cddr row) '())))
                       rows)))
         ;; Older than five minutes: ask every provider. Otherwise ask only those that
         ;; have no list yet, which is the provider you have just signed in to.
         (jobs (handle-exceptions _ '()
                 (if (catalog-stale?)
                     (begin (catalog-mark!) (catalog-start-refreshes! cfg))
                     (catalog-start-refreshes! cfg #t))))
         (mp (make-model-panel raw-models '() 0 (or initial-query "")
                               cur-prov cur-model saved-prov saved-model (cfg-default-thinking cfg)
                               (caddr cur) #f
                               jobs
                               (if (pair? jobs) "Refreshing model catalogs…" #f)
                               'dim
                               'custom used)))
    (unless *open-providers* (set! *open-providers* (list cur-prov)))
    (mp-refilter! mp (make-model-entry cur-prov cur-model))
    (ts-model-panel-set! ts mp)
    (ts-dirty?-set! ts #t)))

;; Refetch the model lists: when forced (Alt+R), or when the cache is older than
;; five minutes and nothing is in flight. Never called unless the picker is open.
(define (tui-refresh-catalogs! ts force?)
  (let ((mp (ts-model-panel ts)))
    (when (and mp (or force? (and (null? (mp-catalog-jobs mp)) (catalog-stale?))))
      (for-each catalog-job-abort! (mp-catalog-jobs mp))
      (catalog-mark!)
      (let ((jobs (handle-exceptions _ '() (catalog-start-refreshes! (ts-cfg ts)))))
        (mp-catalog-jobs-set! mp jobs)
        (mp-status-text-set! mp (if (pair? jobs) "Refreshing model catalogs…" #f))
        (mp-status-color-set! mp 'dim)
        (ts-dirty?-set! ts #t)))))

(define (tui-open-thinking-panel! ts)
  (tui-close-panels! ts)
  (let* ((cfg (ts-cfg ts))
         (choice (tui-selected-settings ts))
         (m (model-lookup-entry (car choice) (cadr choice)))
         (levels (me-levels m))
         (cur (caddr choice))
         ;; where the model is when it remembers no level
         (saved (entry-resolve-thinking m #f #f (cfg-default-thinking cfg)))
         (idx (let loop ((xs levels) (i 0))
                (cond ((null? xs) 0)
                      ((string=? (car xs) cur) i)
                      (else (loop (cdr xs) (+ i 1)))))))
    (ts-thinking-panel-set! ts (make-thinking-panel levels idx cur saved))
    (ts-dirty?-set! ts #t)))

(define (tui-run-claude-login! ts)
  (let ((cbin (find-in-path "claude")))
    (if (not cbin)
        (tui-append-item! ts (vector 'notice "Cannot log in to `claude-code`: `claude` CLI not found on PATH." #t))
        (receive (ok? who detail) (claude-auth-status)
          (if ok?
              (begin
                (auth-save! "claude-code" `((type . "claude-cli") (account . ,(or who "claude.ai"))))
                (tui-append-item! ts (vector 'notice
                                             (string-append "Logged in to `claude-code` (" (or who "claude.ai") "). Open `/models` (`Ctrl+L`) to select a Claude model.")
                                             #f))
                (tui-flash! ts "logged in · claude-code"))
              ;; Suspend alt-screen & raw TTY cleanly, run `claude auth login` interactively, then restore TUI.
              (begin
                (tty-leave-raw!)
                (let ((rc (proc-run-fg (list cbin "auth" "login") (claude-subscription-env-unset))))
                  (tty-enter-raw!)
                  (tty-set-alt-active! #t)
                  (tty-write-all (tui-enter-alt-seq (ts-cfg ts)))
                  (ts-prev-screen-set! ts #f)
                  (ts-dirty?-set! ts #t)
                  (receive (ok2? who2 detail2) (claude-auth-status)
                    (if ok2?
                        (begin
                          (auth-save! "claude-code" `((type . "claude-cli") (account . ,(or who2 "claude.ai"))))
                          (tui-append-item! ts (vector 'notice
                                                       (string-append "Logged in to `claude-code` (" (or who2 "claude.ai") "). Open `/models` (`Ctrl+L`) to select a Claude model.")
                                                       #f))
                          (tui-flash! ts "logged in · claude-code"))
                        (tui-append-item! ts (vector 'notice
                                                     (string-append "`claude auth login` exited " (number->string rc)
                                                                    " (" detail2 ").")
                                                     #t)))))))))))

(define (tui-start-login! ts prov)
  (when (ts-login-session ts)
    (login-abort! (ts-login-session ts))
    (ts-login-session-set! ts #f))
  (cond
    ((string=? prov "claude-code")
     (tui-run-claude-login! ts))
    ((member prov '("openrouter" "codex" "grok"))
     (let ((ls (handle-exceptions exn
                 (begin
                   (tui-append-item! ts (vector 'notice (string-append "Login failed to start: " (condition->message exn)) #t))
                   #f)
                 (if (string=? prov "grok") (grok-start!) (login-start-oauth! prov)))))
       (when ls
         (ts-login-session-set! ts ls)
         (when (login-session? ls)
           (tui-open-link! ts (ls-auth-url ls))
           (tui-append-item!
            ts
            (vector 'notice
                    (string-append
                     "**Login to `" prov "`**\n"
                     (if (>= (ls-listen-fd ls) 0)
                         (string-append "Listening on `" (ls-redirect-uri ls) "`. Open this URL in your browser:\n")
                         (string-append "Port busy for `" (ls-redirect-uri ls) "` — open this URL and paste the final redirect URL here:\n"))
                     "```text\n" (ls-auth-url ls) "\n```\n"
                     (if (string=? prov "openrouter")
                         "Waiting for OAuth callback… (or paste callback URL / `sk-or-...` API key, `Esc` to cancel)"
                         "Waiting for OAuth callback… (or paste callback URL / code, `Esc` to cancel)"))
                    #f)))
         (tui-flash! ts (string-append "waiting for " prov " login…") 2500))))
    (else
     (tui-append-item! ts (vector 'notice
                                  (string-append "Unknown login provider: `" prov "` (supported: `openrouter`, `claude-code`, `codex`, `grok`)")
                                  #t)))))

(define (tui-open-logout-picker! ts)
  (tui-close-panels! ts)
  (let ((logged (auth-logged-in-providers)))
    (if (null? logged)
        (tui-append-item! ts (vector 'notice "No logged-in providers in `~/.local/state/collar/auth.sexp`." #f))
        (let ((choices (map (lambda (p) (vector p p "remove stored credentials" #f)) logged)))
          (ts-picker-set!
           ts
           (picker-open "logout provider" choices #f
                        (lambda (val)
                          (ts-picker-set! ts #f)
                          (when val
                            (let ((warn (auth-logout! val)))
                              (if warn
                                  (tui-append-item! ts (vector 'notice warn #t))
                                  (tui-flash! ts (string-append "logged out · " val)))))
                          (ts-dirty?-set! ts #t))))))))

;; A setting's choices in the picker, over /settings: Enter keeps the one under the cursor,
;; Esc keeps what was, and either goes back to /settings where it was. on-move shows the
;; choice under the cursor as you move.
(define (tui-open-setting-picker! ts title choices current choose! #!optional (on-move #f))
  (let ((back (ts-settings ts)))
    (tui-close-panels! ts)
    (ts-picker-set!
     ts
     (picker-open title choices current
                  (lambda (val)
                    (ts-picker-set! ts #f)
                    (ts-settings-set! ts back)
                    (cond (val (choose! val))
                          (on-move (on-move current)))
                    (ts-dirty?-set! ts #t))
                  #f on-move))))

(define (tui-choose-spinner! ts val)
  (cfg-spinner-set! (ts-cfg ts) val)
  (handle-exceptions _ #f (save-user-setting! "spinner" val))
  (tui-rotate-spinner! ts))

(define (tui-choose-label! ts val)
  (cfg-spinner-label-set! (ts-cfg ts) val)
  (handle-exceptions _ #f (save-user-setting! "spinnerLabel" val))
  (tui-rotate-spinner! ts))

(define (tui-show-palette! ts name)
  (set-palette! name)
  (ts-prev-screen-set! ts #f))

(define (tui-choose-palette! ts name)
  (tui-show-palette! ts name)
  (handle-exceptions _ #f (save-user-setting! "palette" *palette-name*)))

(define (tui-choose-accent! name)
  (set-accent! name)
  (handle-exceptions _ #f (save-user-setting! "accent" name)))

(define (tui-open-spinner-picker! ts)
  (let ((names (spinner-all-names)))
    (tui-open-setting-picker!
     ts "spinner"
     (cons (vector "random" "shuffle"
                   (string-append "random from all " (number->string (length names)) " spinners every turn")
                   #f)
           (map (lambda (n)
                  (let ((idx (spinner-find-index n)))
                    (vector n n (spinner-preview idx 5) idx)))
                names))
     (or (cfg-spinner (ts-cfg ts)) "random")
     (lambda (val) (tui-choose-spinner! ts val)))))

(define (tui-open-label-picker! ts)
  (tui-open-setting-picker!
   ts "thinking label"
   (cons (vector "random" "shuffle" "random thinking label every turn" #f)
         (map (lambda (l) (vector l l #f #f)) (thinking-all-labels (cfg-nsfw (ts-cfg ts)))))
   (or (cfg-spinner-label (ts-cfg ts)) "random")
   (lambda (val) (tui-choose-label! ts val))))

(define (tui-open-palette-picker! ts)
  (tui-open-setting-picker!
   ts "theme"
   (map (lambda (n) (vector n n (palette-swatches n) #f)) (available-palette-names))
   *palette-name*
   (lambda (name) (tui-choose-palette! ts name))
   (lambda (name) (tui-show-palette! ts name))))

(define (tui-handle-slash! ts line)
  (let* ((trimmed (str-trim line))
         (sp (str-index-of trimmed " "))
         (cmd (if sp (substring trimmed 0 sp) trimmed))
         (arg (if sp (str-trim (substring trimmed (+ sp 1))) "")))
    (cond
      ((or (string=? cmd "/quit") (string=? cmd "/exit") (string=? cmd "/q"))
       (tui-request-quit! ts))
      ((string=? cmd "/help")
       (tui-append-item!
        ts
        (vector 'notice
                (string-append
                 "`enter` send. while it works: steer live if available, else with the next request\n"
                 "`alt+enter` queue for when it is done · `up` take queued messages back\n"
                 "`ctrl+x ctrl+s` send now · a running command continues in the background\n"
                 "`esc` cancel · `esc` twice on empty prompt: session tree (`/tree`)\n"
                 "`ctrl+c` clear prompt (twice to leave) · `ctrl+d` leave\n"
                 "`ctrl+o` cycle commands: collapsed · compact · expanded · `ctrl+t` toggle thoughts\n"
                 "click a command to expand or collapse its output\n"
                 "`ctrl+f` find in the conversation\n"
                 "`ctrl+l` models · `alt+n` cycle favourite models · `tab` complete a command\n"
                 "`ctrl+r` dictate or finish · `esc` discard · end with the send phrase to submit\n"
                 "`alt+r` toggle sending the prompt after silence · `/settings` → Speech sets the phrase and delay\n"
                 "`ctrl+g` write prompt in `$EDITOR` · `down` in empty prompt: jobs\n"
                 "`alt+o` last command output in `$PAGER`\n"
                 "`ctrl+v` paste the clipboard, text or image · or paste an image file path\n\n"
                 "`!` your shell: the model gets the command and its output with your next message\n"
                 "`!!` your shell, and the model sees none of it\n\n"
                 "`/` commands: "
                 (str-join (map (lambda (e) (string-append "`" (car e) "`")) *slash-commands*) " "))
                #f)))
      ((string=? cmd "/rpc") (tui-rpc! ts arg))
      ((string=? cmd "/btw")
       (if (string=? arg "")
           (tui-btw-open! ts)
           (tui-btw-ask! ts arg)))
      ((string=? cmd "/export")
       (let* ((ss (ts-session ts))
              (path (cond ((not (string=? arg "")) (expand-home arg))
                          (ss (string-append "collar-" (session-id ss) ".md"))
                          (else #f))))
         (cond
           ((or (not ss) (null? (ts-items ts))) (tui-flash! ts "no conversation yet" 2000))
           ((file-exists? path)
            (tui-append-item! ts (vector 'notice (string-append "`" path "` exists. Give another name: `/export file`") #t)))
           (else
            (handle-exceptions exn
              (tui-append-item! ts (vector 'notice (string-append "Not exported: " (condition->message exn)) #t))
              (write-file-atomic! path (items->markdown (if (string=? (ss-name ss) "") (session-id ss) (ss-name ss)) (ts-items ts)) #o600)
              (tui-append-item! ts (vector 'notice (string-append "Exported to `" path "`") #f)))))))
      ((string=? cmd "/diff")
       (let ((root (vcs-root (vcs-detect (current-directory)))))
         (if (not root)
             (tui-flash! ts "not in a repository" 2000)
             (tui-lend-terminal!
              ts (list "sh" "-c" *diff-script* "collar" root)
              (lambda (rc) (when (eqv? rc 3) (tui-flash! ts "nothing uncommitted" 2000)))))))
      ((string=? cmd "/jobs")
       (tui-open-jobs-panel! ts))
      ((string=? cmd "/usage")
       (tui-open-usage-panel! ts))
      ((string=? cmd "/settings")
       (tui-open-settings! ts))
      ((string=? cmd "/debug")
       (set! *debug-view?* (not *debug-view?*))
       (handle-exceptions _ #f (save-user-setting! "debugView" *debug-view?*))
       (ts-dirty?-set! ts #t)
       (tui-flash! ts (if *debug-view?* "debug · on" "debug · off") 1400))
      ((string=? cmd "/models")
       (tui-open-models-panel! ts arg))
      ((string=? cmd "/thinking")
       (let* ((cur (tui-selected-settings ts))
              (levels (model-thinking-levels (car cur) (cadr cur))))
         (cond
           ((= (string-length arg) 0) (tui-open-thinking-panel! ts))
           ((string=? arg "reset") (tui-apply-thinking! ts #f))
           ((member arg levels) (tui-apply-thinking! ts arg))
           (else
            (tui-append-item! ts (vector 'notice
                                         (string-append "`" (cadr cur) "` has no thinking level `" arg
                                                        "`. It has: `" (str-join levels "`, `")
                                                        "`. `/thinking reset` forgets the level chosen for it.")
                                         #t))))))
      ((string=? cmd "/login")
       (if (= (string-length arg) 0)
           (tui-open-settings! ts 4)
           (tui-start-login! ts arg)))
      ((string=? cmd "/logout")
       (if (= (string-length arg) 0)
           (tui-open-logout-picker! ts)
           (let ((warn (auth-logout! arg)))
             (if warn
                 (tui-append-item! ts (vector 'notice warn #t))
                 (tui-flash! ts (string-append "logged out · " arg))))))
      ((string=? cmd "/transcript")
       (let ((ss (ts-session ts)))
         (if (not ss)
             (tui-append-item! ts (vector 'notice "No active session yet (created lazily on first prompt)." #f))
             (tui-append-item! ts (vector 'notice
                                          (string-append "`" (ss-transcript-path ss) "`\n" (session-meter-line ss))
                                          #f)))))
      ((string=? cmd "/resume")
       (if (= (string-length arg) 0)
           (tui-open-resume-picker! ts)
           (let ((dir (session-find arg)))
             (if (string? dir)
                 (tui-resume-or-ask-dir! ts dir)
                 (tui-append-item! ts (vector 'notice (session-match-error dir arg) #t))))))
      ((string=? cmd "/tree")
       (tui-open-tree-panel! ts))
      ((string=? cmd "/name")
       (let ((ss (tui-ensure-session! ts)))
         (if (> (string-length arg) 0)
             (begin
               (ss-name-set! ss arg)
               (ss-named?-set! ss #t)
               (if (file-exists? (ss-transcript-path ss))
                   (session-write-meta! ss)
                   (session-write-transcript! ss))
               (ts-dirty?-set! ts #t))
             (tui-append-item! ts (vector 'notice (string-append "`" (session-id ss) "` " (ss-name ss)) #f)))))
      ((or (string=? cmd "/clear") (string=? cmd "/new"))
       (ts-steer-queue-set! ts '())
       (ts-followup-queue-set! ts '())
       (ts-wake-queue-set! ts '())
       (ts-wake-after-queue-set! ts '())
       (tui-cancel-active! ts #t)
       (rpc-close! ts)
       (ts-last-dir-set! ts (tui-saved-dir ts))
       (ts-session-set! ts #f)
       (ts-items-set! ts '())
       (ts-flips-set! ts '())
       (tui-clear-selection! ts)
       (ts-scroll-top-set! ts 0)
       (ts-follow-end?-set! ts #t)
       (ts-dirty?-set! ts #t))
      (else
       (tui-append-item! ts (vector 'notice (string-append "Unknown command: `" cmd "` (try `/help`)") #t))))))

;; Run a command of your own in the session's shell, beside whatever the model does. It
;; starts no turn. queue is where a ! command's output goes if the model still works when
;; it ends: 'steer, with the next request (Enter), or 'followup, after the run (Alt+Enter).
(define (tui-run-user-shell! ts cmd private? queue)
  (let* ((to (cfg-default-timeout-s (ts-cfg ts)))
         (ss (handle-exceptions _ #f (tui-ensure-session! ts)))
         (it (make-tool-item "user" (if private? "!!" "!") cmd to 'pending "" #f)))
    (tui-append-item! ts it)
    (when (eq? (ts-phase ts) 'idle)
      (tui-rotate-spinner! ts)
      (ts-turn-start-ms-set! ts (now-ms)))
    (ts-user-job-set! ts (vector (shell-job-start! "user" (cfg-shell (ts-cfg ts)) cmd to
                                                   (if ss (session-child-env ss (ts-cfg ts)) '())
                                                   (and ss (session-sandbox-spec (ts-cfg ts) ss)))
                                 it queue))))

;; The number of a command's log, taken when the command ends: your command and the
;; model's can run at once, and must not share one.
(define (session-next-cmd-seq! ss)
  (ss-cmd-seq-set! ss (+ (ss-cmd-seq ss) 1))
  (ss-cmd-seq ss))

;; Your command, ended or stopped: its item shows how, and the slot is free again.
(define (tui-end-user-job! ts status code)
  (let* ((sj (vector-ref (ts-user-job ts) 0))
         (it (vector-ref (ts-user-job ts) 1)))
    (vector-set! it 5 status)
    (vector-set! it 6 (tui-shown-output ts sj))
    (vector-set! it 7 (eq? status 'error))
    (vector-set! it 9 (- (now-ms) (sj-start-ms sj)))
    (vector-set! it 10 code)
    (ts-user-job-set! ts #f)
    (ts-dirty?-set! ts #t)))

;; Stop your command: what it printed stays on screen, the model gets none of it.
(define (tui-cancel-user-job! ts)
  (shell-job-abort! (vector-ref (ts-user-job ts) 0))
  (tui-end-user-job! ts 'error 'cancelled)
  (ts-outcome-set! ts 'stopped)
  (unless (ts-tool-job ts) (ts-ephemeral-secrets-set! ts '())))

;; Your command has ended. !! keeps its output from the model. A ! command's output goes
;; to the model while it works, by the queue chosen when it started, or else into the
;; transcript for your next message.
(define (tui-finish-user-job! ts)
  (let* ((job (ts-user-job ts))
         (sj (vector-ref job 0))
         (code (or (sj-exit-code sj) 0))
         (err? (or (not (= code 0)) (sj-timed-out? sj)))
         (private? (string=? (vector-ref (vector-ref job 1) 2) "!!"))
         (background? (eq? (vector-ref job 2) 'background))
         (ephem (ts-ephemeral-secrets ts)))
    (tui-end-user-job! ts (if err? 'error 'success) (if (sj-timed-out? sj) 'timeout code))
    (unless (ts-tool-job ts) (ts-ephemeral-secrets-set! ts '())) ; a password may be for the model's
    (when (ts-session ts) (session-ingest-name! (ts-session ts)))
    (tui-jobs-look-now! ts)
    (unless private?
      (handle-exceptions exn
        (tui-append-item! ts (vector 'notice (format "Not added to the transcript: ~A" exn) #t))
        (let* ((ss (tui-ensure-session! ts))
               (result (shell-job-format-result sj (ss-dir ss) (session-next-cmd-seq! ss) ephem))
               ;; A background result can arrive during another egress prompt.
               ;; Redact it here rather than replacing that prompt.
               (msg (if background?
                        (string-append "Background command finished: " (sj-call-id sj) "\n"
                          (egress-redact result (append (egress-scan-own result (cfg-own-secrets (ts-cfg ts)))
                                                        (egress-scan-patterns result))))
                        (string-append "I ran this myself:\n```\n$ " (sj-command sj) "\n" result "\n```"))))
          (cond
            ((eq? (ts-phase ts) 'idle)
             (tui-take-up-edit! ts ss)       ; the command may have been an edit of the transcript
             (session-append-user! ss msg #f))
            ((or background? (eq? (vector-ref job 2) 'followup))
             (ts-followup-queue-set! ts (append (ts-followup-queue ts) (list (cons 'command msg)))))
            (else
             (ts-steer-queue-set! ts (append (ts-steer-queue ts) (list (cons 'command msg)))))))))))

(define (tui-submit-input! ts #!optional (queue-mode 'steer))
  (let* ((ed (ts-editor ts))
         (mode (ts-shell-mode ts))
         (matches (tui-completions ts))
         (typed (str-trim (ed-text ed)))
         ;; "/lo" and enter is the command the list points at
         (typed (if (and (pair? matches) (not (assoc typed *slash-commands*)))
                    (car (list-ref matches (tui-completion-index ts matches)))
                    typed))
         ;; history keeps a command with its mark
         (text (if mode (string-append (if (eq? mode 'private) "!! " "! ") typed) typed)))
    (cond
      ((= (string-length typed) 0) #f)
      ((and (eq? queue-mode 'force) (ts-tool-job ts) (ts-user-job ts))
       (tui-flash! ts "both shells are busy · draft kept" 1800))
      ((and mode (ts-user-job ts))
       (tui-flash! ts "a command of yours is running" 1400))
      ((and (tui-btw-stream ts) (not mode) (not (slash-command-text? text)))
       (tui-flash! ts "/btw is still answering" 1400))
      (else
       (editor-history-push! ed text (eq? mode 'private) (tui-pills-expand ts text 'editor))
       (ed-hist-idx-set! ed -1)
       (ed-undo-set! ed '())
       (ed-typing?-set! ed #f)
       (ed-text-set! ed "")
       (ed-cursor-set! ed 0)
       (ed-scroll-top-set! ed 0)
       (ts-shell-mode-set! ts #f)
       (ts-comp-set! ts #f)
       (ts-follow-end?-set! ts #t)
       (tui-clear-selection! ts)
       (cond
         (mode
          (tui-run-user-shell! ts (tui-pills-expand ts typed 'model) (eq? mode 'private) queue-mode))
         ((slash-command-text? text)
          (tui-handle-slash! ts text))
         ((ts-login-session ts)
          (let* ((ls (ts-login-session ts))
                 (res (login-submit-manual! ls text)))
            (ts-login-session-set! ts #f)
            (tui-append-item! ts (vector 'notice (cdr res) (eq? (car res) 'error)))
            (when (eq? (car res) 'ok)
              (tui-flash! ts (string-append "logged in · " (ls-provider ls)) 2200))))
         ((ts-btw-panel ts) (tui-btw-ask! ts text))
         ((and (eq? queue-mode 'force) (ts-tool-job ts))
          ;; Transfer the running process and its output pipe. Close this call
          ;; now, then use the usual batch and egress checks for the rest.
          (let* ((job (ts-tool-job ts)) (sj (car job))
                 (result (cons (sj-call-id sj) "Still running in the background. Do not restart this command.")))
            (ts-user-job-set! ts (vector sj (cdr job) 'background))
            (ts-tool-job-set! ts #f)
            (ts-tool-results-set! ts (cons result (ts-tool-results ts)))
            (ts-steer-queue-set! ts (cons (vector text (tui-selected-settings ts) #t) (ts-steer-queue ts)))
            (tui-start-next-tool! ts)))
         ((and (not (eq? queue-mode 'force)) (not (eq? (ts-phase ts) 'idle)))
          (let ((msg (vector text (tui-selected-settings ts) #f)))
            (if (eq? queue-mode 'followup)
                (ts-followup-queue-set! ts (append (ts-followup-queue ts) (list msg)))
                (ts-steer-queue-set! ts (append (ts-steer-queue ts) (list msg)))))
          (ts-dirty?-set! ts #t))
         (else
          (when (eq? (ts-phase ts) 'streaming)
            (tui-stop-stream! ts)
            (tui-run-end! ts #t))
          (let ((ss (tui-ensure-session! ts)))
            (tui-send-user! ts ss text)
            (tui-start-llm-turn! ts))))))))

