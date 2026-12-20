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

;; A stored tool result is the output, then "[exit N]", then sometimes the meter line.
(define (tool-result->display body)
  (let* ((mi (str-index-of body "\n[harness] turn "))
         (b (if mi (substring body 0 mi) body))
         (ti (str-last-index-of b "\n[timed out"))
         (cancelled? (string=? b "[cancelled before execution]"))
         (skipped? (string=? b "[skipped due to user steering]"))
         (ei (or ti (str-last-index-of b "\n[exit ")))
         (code (and ei (not ti)
                    (let* ((rest (substring b (+ ei 7))) (cb (str-index-of rest "]")))
                      (and cb (string->number (substring rest 0 cb)))))))
    (values (if ei (substring b 0 ei) b)
            (or cancelled? (and ti #t) (and code (not (= code 0))))
            (cond (ti 'timeout) (cancelled? 'cancelled) (skipped? 'skipped) (else code)))))

(define (transcript->display-items items shell-name)
  (let ((out '()) (tools (make-hash-table equal?)))
    (define (push! it) (set! out (cons it out)))
    (define (add-tool! id args)
      (let* ((a (if (string? args) (or (json-parse-safe args) '()) args))
             (cmd (and (pair? a) (json-alist-ref a "command" #f)))
             (to (and (pair? a) (json-alist-ref a "timeout_s" #f)))
             (it (make-tool-item id shell-name (if (string? cmd) cmd "") (if (number? to) to 120) 'pending "" #f #f)))
        (hash-table-set! tools id it)
        (push! it)))
    (define (set-result! id body)
      (let ((it (hash-table-ref/default tools id #f)))
        (when (and it (string? body))
          (receive (txt err? end) (tool-result->display body)
            (vector-set! it 5 (cond (err? 'error) ((eq? end 'skipped) 'skipped) (else 'success)))
            (vector-set! it 6 (display-safe-text txt))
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
    (define (blocks content type) (if (vector? content)
                                      (filter (lambda (b) (and (pair? b) (equal? (json-alist-ref b "type" "") type))) (vector->list content))
                                      '()))
    (do ((i 0 (+ i 1))) ((= i (vector-length items)))
      (let ((it (vector-ref items i)))
        (when (pair? it)
          (let ((role (json-alist-ref it "role" #f)) (type (json-alist-ref it "type" #f)) (content (json-alist-ref it "content" #f)))
            (cond
              ((equal? type "function_call") (add-tool! (json-alist-ref it "call_id" "") (json-alist-ref it "arguments" "{}")))
              ((equal? type "function_call_output") (set-result! (json-alist-ref it "call_id" "") (json-alist-ref it "output" "")))
              ((equal? role "tool") (set-result! (json-alist-ref it "tool_call_id" "") content))
              ((equal? role "user")
               (for-each (lambda (b) (set-result! (json-alist-ref b "tool_use_id" "")
                                                  (let ((c (json-alist-ref b "content" ""))) (if (string? c) c (text-of c)))))
                         (blocks content "tool_result"))
               (let* ((t0 (text-of content))
                      (t (if (str-suffix? (string-append "\n\n" moved-text) t0)
                             (substring t0 0 (- (string-length t0) (string-length moved-text) 2))
                             t0)))
                 (when (> (string-length (str-trim t)) 0) (push! (vector 'user t #f)))))
              ((equal? role "assistant")
               (let ((t (text-of content))) (when (> (string-length (str-trim t)) 0) (push! (vector 'assistant t "" ""))))
               (for-each (lambda (b) (add-tool! (json-alist-ref b "id" "") (json-alist-ref b "input" '()))) (blocks content "tool_use"))
               (let ((tcs (json-alist-ref it "tool_calls" #f)))
                 (when (vector? tcs)
                   (for-each (lambda (tc)
                               (when (pair? tc)
                                 (let ((f (json-alist-ref tc "function" '())))
                                   (add-tool! (json-alist-ref tc "id" "") (if (pair? f) (json-alist-ref f "arguments" "{}") "{}")))))
                             (vector->list tcs))))))))))
    (reverse out)))

(define (tui-install-session! ts ss)
  (tui-cancel-active! ts #t)
  (ts-steer-queue-set! ts '())
  (ts-followup-queue-set! ts '())
  (ts-session-set! ts ss)
  (ts-flips-set! ts '())
  (ts-items-set! ts (transcript->display-items (ss-items-vec ss) (ss-shell-name ss)))
  (tui-clear-selection! ts)
  (ts-follow-end?-set! ts #t)
  (ts-dirty?-set! ts #t))

(define (tui-resume! ts dir)
  (let ((ss (handle-exceptions _ #f (session-load! (ts-cfg ts) dir #t))))
    (if (not ss)
        (tui-append-item! ts (vector 'notice "Could not open that session." #t))
        (tui-install-session! ts ss))))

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
;; Slots: #(0:start-ms 1:in 2:out 3:call-ms 4:live-chars 5:call-start-ms 6:changes
;;          7:cached 8:ttft-ms 9:calls 10:cost-usd 11:start-wall)
(define (tui-run-begin! ts)
  (ts-outcome-set! ts #f)
  (unless (ts-run ts)
    (ts-run-set! ts (vector (now-ms) 0 0 0 0 #f (vector 'changes #f #f '())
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
                                 (estimate-cost-usd (ss-model ss) in-t ca-t out-t)))))))))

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
                                        (if (memq proto '(claude-code codex)) " (sub)" ""))))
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
      (when interrupted? (tui-append-item! ts (vector 'notice "Interrupted" #f)))
      (unless interrupted?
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
    ("/login"      "[provider]" "sign in")
    ("/logout"     "[provider]" "sign out")
    ("/resume"     "[id]"       "open another session")
    ("/tree"       ""           "branch or fork from an earlier turn")
    ("/name"       "[text]"     "name this session")
    ("/new"        ""           "start a new session")
    ("/clear"      ""           "start a new session")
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

(define (render-completion-rows matches idx width max-rows #!optional (name-slot 'text))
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
                                        (theme-fg (if sel? 'accent name-slot) (car e))
                                        (if (string=? (cadr e) "") "" (theme-fg 'dim (string-append " " (cadr e))))
                                        pad "   " (theme-fg 'dim (caddr e)))
                         width "…")
                        acc)))))))


;;; ---------------------------------------------------------------------------
;;; A snapshot owns its run's display item until it finishes, even if the model
;;; has already answered or the next run has started.
;;; ---------------------------------------------------------------------------

(define *difft-path* 'unknown)

(define (difft-available?)
  (when (eq? *difft-path* 'unknown)
    (set! *difft-path* (find-in-path "difft")))
  (and *difft-path* #t))

(define (tui-snap-start! ts kind changes #!optional (tool-item #f))
  (when (vector? (ts-vcs ts))
    (let* ((sdir (tui-snap-dir ts))
           (command (if (eq? kind 'names)
                        (vcs-names-command (ts-vcs ts) sdir (vector-ref changes 1) (vector-ref changes 2))
                        (vcs-snapshot-command (ts-vcs ts) sdir))))
      (ts-snap-set! ts (vector (shell-job-start! "changes" "sh" command 10 '()) kind changes tool-item)))))

;; Pin the active run's changes item directly beneath the latest transcript item
;; (so post-turn Σ renders below the final assistant message).
(define (tui-pin-changes-at-end! ts)
  (let ((changes (and (ts-run ts) (vector-ref (ts-run ts) 6))))
    (when (and changes (string? (vector-ref changes 1)))
      (ts-items-set! ts (append (filter (lambda (it) (not (eq? it changes))) (ts-items ts))
                                (list changes)))
      (ts-dirty?-set! ts #t))))

;; Keep expanded paths open, but never keep a patch from the previous comparison.
(define (tui-replace-files! ts changes files)
  (let ((old (vector-ref changes 3)))
    (ts-flips-set! ts
      (filter-map (lambda (f)
                    (if (and (memq (car f) '(file file-force)) (memq (cdr f) old))
                        (let ((next (find (lambda (file) (equal? (change-paths file) (change-paths (cdr f)))) files)))
                          (and next (cons (car f) next)))
                        f))
                  (ts-flips ts)))
    (vector-set! changes 3 files)))

;; Effective open state of a Σ diff section and each file row under *diff-detail* (XOR per-item click flips).
(define (tui-changes-open? ts changes)
  (not (eq? (>= *diff-detail* 1) (flipped? (ts-flips ts) 'changes changes))))

(define (tui-file-open? ts file)
  (not (eq? (>= *diff-detail* 2) (flipped? (ts-flips ts) 'file file))))

(define (tui-patch-wanted? ts file)
  (let ((owner (find (lambda (it)
                       (and (eq? (vector-ref it 0) 'changes)
                            (memq file (vector-ref it 3))))
                     (ts-items ts))))
    (if owner
        (and (tui-changes-open? ts owner) (tui-file-open? ts file))
        (flipped? (ts-flips ts) 'file file))))

(define (tui-patch-eligible? ts file)
  (and (not (change-patch file))
       (or (<= (file-change-line-count file) *diff-inline-limit*)
           (flipped? (ts-flips ts) 'file-force file))))

(define (tui-next-patch-file ts)
  (or (let loop ((items (ts-items ts)))
        (if (null? items)
            #f
            (let ((it (car items)))
              (or (and (eq? (vector-ref it 0) 'changes)
                       (tui-changes-open? ts it)
                       (find (lambda (f)
                               (and (tui-file-open? ts f)
                                    (tui-patch-eligible? ts f)))
                             (vector-ref it 3)))
                  (loop (cdr items))))))
      (let ((hit (find (lambda (f)
                         (and (eq? (car f) 'file)
                              (not (any (lambda (it)
                                          (and (eq? (vector-ref it 0) 'changes)
                                               (memq (cdr f) (vector-ref it 3))))
                                        (ts-items ts)))
                              (tui-patch-eligible? ts (cdr f))))
                       (ts-flips ts))))
        (and hit (cdr hit)))))

(define (tui-changes-tick! ts)
  (let ((sn (ts-snap ts)))
    (when (and sn (shell-job-pump! (vector-ref sn 0)))
      (let* ((sj (vector-ref sn 0))
             (kind (vector-ref sn 1))
             (changes (vector-ref sn 2))
             (t-item (and (> (vector-length sn) 3) (vector-ref sn 3)))
             (out (shell-job-output-string sj))
             (base (vector-ref changes 1)) (latest (vector-ref changes 2))
             (result (and (eqv? (sj-exit-code sj) 0) (not (sj-timed-out? sj))
                          (<= (sj-total-bytes sj) *shell-max-mem-bytes*)
                          (if (eq? kind 'names) (vcs-files out base latest)
                              (let ((id (str-trim out))) (and (vcs-id? id) id))))))
        (ts-snap-set! ts #f)
        (cond
          ((not result)
           (vector-set! changes 1 'failed)
           (tui-replace-files! ts changes '())
           (tui-append-item! ts (vector 'notice "Could not read working-copy changes for this run." #t)))
          ((eq? kind 'base) (vector-set! changes 1 result))
          ((eq? kind 'names) (tui-replace-files! ts changes result))
          (else
           ;; 'after snapshot for a completed tool call
           (when (and t-item (> (vector-length t-item) 13))
             (vector-set! t-item 12 result)
             (when (and (ts-session ts) (string? (vector-ref t-item 11)))
               (session-log-event! (ss-dir (ts-session ts)) "snapshot"
                                   `(("call_id" . ,(or (vector-ref t-item 1) 'null))
                                     ("before" . ,(vector-ref t-item 11))
                                     ("after" . ,result))))
             (when (equal? (vector-ref t-item 11) result)
               (vector-set! t-item 13 '())))
           (when (not (equal? latest result))
             (vector-set! changes 2 result)
             (if (string=? base result)
                 (tui-replace-files! ts changes '())
                 (tui-snap-start! ts 'names changes)))))
        (ts-dirty?-set! ts #t)
        (when (and (not (ts-snap ts)) (eq? (ts-phase ts) 'tool) (not (ts-tool-job ts)) (not (ts-egress-gate ts)))
          (tui-start-next-tool! ts)))))
  ;; Lazy per-tool file delta (only computed for expanded tool calls whose tree changed)
  (let ((td (ts-tool-delta-job ts)))
    (when (and td (shell-job-pump! (car td)))
      (let* ((sj (car td)) (it (cdr td))
             (ok? (and (eqv? (sj-exit-code sj) 0) (not (sj-timed-out? sj))))
             (files (and ok? (vcs-files (shell-job-output-string sj) (vector-ref it 11) (vector-ref it 12)))))
        (vector-set! it 13 (if (list? files) files '()))
        (ts-tool-delta-job-set! ts #f)
        (ts-dirty?-set! ts #t))))
  (when (and (not (ts-tool-delta-job ts)) (vector? (ts-vcs ts)))
    (let ((need (find (lambda (it)
                        (and (eq? (vector-ref it 0) 'tool)
                             (> (vector-length it) 13)
                             (not (vector-ref it 13))
                             (string? (vector-ref it 11))
                             (string? (vector-ref it 12))
                             (not (string=? (vector-ref it 11) (vector-ref it 12)))
                             (or (= *detail* 2) (flipped? (ts-flips ts) 'tool it))))
                      (ts-items ts))))
      (when need
        (let ((cmd (vcs-names-command (ts-vcs ts) (tui-snap-dir ts) (vector-ref need 11) (vector-ref need 12))))
          (ts-tool-delta-job-set! ts (cons (shell-job-start! "tdelta" "sh" cmd 8 '()) need))))))
  ;; Patch reads never delay commands. Only expanded files within inline limit (or forced) need a reader.
  (let ((job (ts-patch-job ts)))
    (when job
      (let ((sj (car job)) (file (cdr job)))
        (cond
          ((not (tui-patch-wanted? ts file))
           (shell-job-abort! sj)
           (ts-patch-job-set! ts #f))
          ((shell-job-pump! sj)
           (change-patch-set! file
             (cond ((or (sj-timed-out? sj) (not (eqv? (sj-exit-code sj) 0))) "Could not read this patch.")
                   ((> (sj-total-bytes sj) *shell-max-mem-bytes*) "Patch exceeds the 2 MiB display limit.")
                   (else (drop-trailing-blank (diff-without-its-title (tui-shown-output ts sj) (last (change-paths file)))))))
           (ts-patch-job-set! ts #f)
           (ts-dirty?-set! ts #t))))))
  (when (and (not (ts-patch-job ts)) (vector? (ts-vcs ts)))
    (let ((next (tui-next-patch-file ts)))
      (when next
        (let ((cmd (vcs-diff-command (ts-vcs ts) (tui-snap-dir ts) next
                                     (and *diff-by-difft?* (difft-available?)))))
          (ts-patch-job-set! ts (cons (shell-job-start! "patch" "sh" cmd 10 '()) next)))))))

(define (tui-start-llm-turn! ts)
  (tui-apply-held-model! ts)
  (tui-run-begin! ts)
  (let ((ss (tui-ensure-session! ts)))
    (session-ingest-child-costs! ss)
    (session-ingest-name! ss)
    (if (session-over-budget? ss)
        (begin
          (tui-append-item! ts (vector 'notice
                                       (string-append "Session budget reached ($" (fmt-fixed (ss-total-cost ss) 4)
                                                      " / $" (fmt-fixed (ss-budget ss) 2)
                                                      "). Raise or clear the budget in `/settings` → `Agent & Safety` to continue.")
                                       #t))
          (tui-flash! ts "budget reached" 2500 #t)
          (ts-phase-set! ts 'idle)
          (tui-run-end! ts #f #t))
        (begin
          ;; Refresh Codex OAuth token lazily if expired before sending
          (when (eq? (ss-proto ss) 'codex)
            (session-refresh-endpoint! ss (ts-cfg ts)))
          (tui-rotate-spinner! ts)
          (tui-emit-progress! ts 'indeterminate)
          (ts-turn-start-ms-set! ts (now-ms))
          (model-used! (ss-provider ss) (ss-model ss))
          ;; Add streaming assistant placeholder item
          (let* ((asst (vector 'assistant "" "" (ts-sp-label ts)))
                 (sync (vector asst #f #f 0))
                 (sys-p (build-system-prompt (ss-shell-name ss) (ss-transcript-path ss)
                                             (ss-proto ss) #f
                                             (cfg-default-memory (ts-cfg ts))
                                             (cfg-system-prompt (ts-cfg ts))))
                 (req (prov-build-request (ss-proto ss) (ss-model ss) sys-p
                                          (ss-items-vec ss) (ss-shell-name ss)
                                          provider: (ss-provider ss)
                                          thinking: (ss-thinking ss)
                                          session-id: (session-id ss))))
            (let ((ps (handle-exceptions exn
                        (begin
                          (tui-append-item! ts (vector 'notice (string-append "Request error: " (condition->message exn)) #t))
                          (ts-phase-set! ts 'idle)
                          (tui-run-end! ts #f #t)
                          #f)
                        (prov-start-stream!
                         (ss-proto ss) (ss-base-url ss) (ss-api-key ss) req (ss-dir ss)
                         extra-headers: (ss-extra-headers ss)
                         on-text: (lambda (d)
                                    (tui-run-delta! ts d)
                                    (vector-set! sync 1 #t))
                         on-thinking: (lambda (d)
                                        (tui-run-delta! ts d)
                                        (vector-set! sync 2 #t))))))
              (when ps
                (vector-set! (ts-run ts) 5 (now-ms))
                (tui-append-item! ts asst)
                (tui-pin-changes-at-end! ts)
                (ts-stream-set! ts ps)
                (ts-stream-sync-set! ts sync)
                (ts-phase-set! ts 'streaming))))))))

(define (tui-deliver-steering! ts)
  (let ((ss (tui-ensure-session! ts))
        (sq (ts-steer-queue ts)))
    (ts-steer-queue-set! ts '())
    (for-each (lambda (msg)
                (tui-send-user! ts ss msg))
              sq)
    (tui-start-llm-turn! ts)))

(define (tui-start-next-tool! ts)
  (let ((tcs (ts-pending-tcs ts))
        (changes (vector-ref (ts-run ts) 6))
        (ss (ts-session ts)))
    (when (and (pair? tcs) (eq? (ts-vcs ts) 'unknown))
      (ts-vcs-set! ts (handle-exceptions _ #f (vcs-detect (current-directory)))))
    (cond
      ;; Steering arrived while running tools: skip remaining unexecuted tool calls cleanly
      ((pair? (ts-steer-queue ts))
       (when (pair? tcs)
         (for-each (lambda (tc)
                     (let* ((cid (vector-ref tc 0))
                            (args (vector-ref tc 2))
                            (cmd (tool-call-command args))
                            (to (tool-call-timeout args (cfg-default-timeout-s (ts-cfg ts))))
                            (t-item (make-tool-item cid (ss-shell-name ss) cmd to 'skipped "[skipped due to user steering]" #f #f)))
                       (tui-append-item! ts t-item)
                       (ts-tool-results-set! ts (cons (cons cid "[skipped due to user steering]")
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
      ((ts-snap ts) (ts-phase-set! ts 'tool))
      ((and (vector? (ts-vcs ts)) (not (vector-ref changes 1)))
       (tui-snap-start! ts 'base changes)
       (ts-phase-set! ts 'tool))
      (else
       (let* ((tc (car tcs))
              (cid (vector-ref tc 0))
              (args (vector-ref tc 2))
              (cmd (tool-call-command args))
              (to (tool-call-timeout args (cfg-default-timeout-s (ts-cfg ts))))
              (sh (ss-shell-name ss))
              (t-item (make-tool-item cid sh cmd to 'pending "" #f))
              (before-snap (or (and (string? (vector-ref changes 2)) (vector-ref changes 2))
                               (and (string? (vector-ref changes 1)) (vector-ref changes 1)))))
         (vector-set! t-item 11 before-snap)
         (ts-pending-tcs-set! ts (cdr tcs))
         (tui-append-item! ts t-item)
         (tui-pin-changes-at-end! ts)
         (let ((sj (shell-job-start! cid sh cmd to
                                     (session-child-env ss (ts-cfg ts))
                                     (session-sandbox-spec (ts-cfg ts) ss))))
           (ts-tool-job-set! ts (cons sj t-item))
           (ts-phase-set! ts 'tool)))))))

(define (tui-cancel-active! ts #!optional (discard? #f))
  (when (ts-stream ts)
    (tui-flush-stream! ts (ts-stream ts) (now-ms) #t)
    (prov-abort! (ts-stream ts))
    (ts-stream-set! ts #f)
    (ts-stream-sync-set! ts #f))
  (when (ts-askpass ts)
    (tui-askpass-answer! (ts-askpass ts) #f "")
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
      (vector-set! it 10 'cancelled)
      (let ((changes (and (ts-run ts) (vector-ref (ts-run ts) 6))))
        (when (and (not discard?) changes (string? (vector-ref changes 1)))
          (tui-snap-start! ts 'after changes it)))))
  ;; Providers require one result per call, even if we quit during a batch.
  (when (eq? (ts-phase ts) 'tool)
    (let* ((ss (ts-session ts))
           (sj (and (ts-tool-job ts) (car (ts-tool-job ts))))
           (results (append (reverse (ts-tool-results ts))
                            (if sj
                                (list (cons (sj-call-id sj)
                                            (shell-job-format-result sj (ss-dir ss) (session-next-cmd-seq! ss) (ts-ephemeral-secrets ts))))
                                '())
                            (map (lambda (tc) (cons (vector-ref tc 0) "[cancelled before execution]"))
                                 (ts-pending-tcs ts))))
           (edit (session-check-transcript-edit! ss)))
      (session-append-tool-results! ss results (and (string? edit) edit))))
  (ts-tool-job-set! ts #f)
  ;; Leaving, or another session: your command stops too, or its output would land there.
  (when (and discard? (ts-user-job ts)) (tui-cancel-user-job! ts))
  (unless (ts-user-job ts) (ts-ephemeral-secrets-set! ts '()))
  (when (ts-login-session ts)
    (login-abort! (ts-login-session ts))
    (ts-login-session-set! ts #f))
  (when (and (ts-snap ts) (or discard? (eq? (vector-ref (ts-snap ts) 1) 'base)))
    (shell-job-abort! (vector-ref (ts-snap ts) 0))
    (ts-snap-set! ts #f))
  (when (and discard? (ts-tool-delta-job ts))
    (shell-job-abort! (car (ts-tool-delta-job ts)))
    (ts-tool-delta-job-set! ts #f))
  (when (and discard? (ts-patch-job ts))
    (shell-job-abort! (car (ts-patch-job ts)))
    (ts-patch-job-set! ts #f))
  (ts-pending-tcs-set! ts '())
  (ts-tool-results-set! ts '())
  (ts-phase-set! ts 'idle)
  (tui-run-end! ts #t)
  (when discard? (ts-outcome-set! ts #f))
  (when (tui-has-queued? ts)
    (tui-dequeue-to-editor! ts)))

;;; ---------------------------------------------------------------------------
;;; Slash commands
;;; ---------------------------------------------------------------------------

;; `thinking` is a level chosen for this model now, which the model then remembers, or
;; #f for the level the model has already.
;; During a turn the transcript holds a call whose result is not in yet, and the next
;; reply comes in the format of the model that runs. So a model chosen then is held,
;; and runs from the next request on, or from the end of the turn.
(define (tui-apply-model! ts prov id thinking save?)
  (if (eq? (ts-phase ts) 'idle)
      (tui-switch-model! ts prov id thinking save?)
      (begin
        (ts-held-model-set! ts (list prov id thinking save?))
        (tui-flash! ts (string-append "model · " id " · from the next request") 2000))))

(define (tui-apply-held-model! ts)
  (let ((h (ts-held-model ts)))
    (when h
      (ts-held-model-set! ts #f)
      (apply tui-switch-model! ts h))))

(define (tui-switch-model! ts prov id thinking save?)
  (let ((cfg (ts-cfg ts)))
    (unless (and (not thinking) (equal? prov (cfg-provider cfg)) (equal? id (cfg-model cfg)))
      (cfg-thinking-set! cfg thinking))
    (cfg-provider-set! cfg prov)
    (cfg-model-set! cfg id)
    ;; Clear stale --base-url override when switching to a different provider
    (cfg-base-url-set! cfg #f)
    (if (ts-session ts)
        (session-refresh-endpoint! (ts-session ts) cfg)
        (cfg-resolve-thinking! cfg prov id))
    (when thinking
      (handle-exceptions _ #f (model-used-put! prov id (cfg-thinking cfg))))
    (when save?
      (handle-exceptions _ #f (save-user-defaults! prov id)))
    (tui-flash! ts
                (string-append (if save? (string-append "default · " prov "/") "model · ")
                               id " · " (cfg-thinking cfg))
                2000)))

;; The model in use remembers `level`. With #f it forgets, and is back at its own level.
(define (tui-apply-thinking! ts level)
  (let* ((cfg (ts-cfg ts))
         (ss (ts-session ts))
         (cur (if ss (cons (ss-model ss) (ss-provider ss)) (cfg-display-model-provider cfg))))
    (handle-exceptions _ #f (model-used-put! (cdr cur) (car cur) level))
    (cfg-thinking-set! cfg level)
    (let ((th (cfg-resolve-thinking! cfg (cdr cur) (car cur))))
      (when ss (ss-thinking-set! ss th))
      (tui-flash! ts (string-append (if level "thinking · " "thinking · reset · ") th) 1600))))

;; Split "provider/model-id" at the first '/' so OpenRouter ids ("openrouter/a/b") stay intact.
(define (split-model-key k)
  (let ((sl (str-index-of k "/")))
    (and sl (> sl 0) (< (+ sl 1) (string-length k))
         (cons (substring k 0 sl) (substring k (+ sl 1))))))

;; Alt+N: cycle through favourite models (or recent models if no favourites are starred).
(define (tui-cycle-model! ts)
  (let* ((cfg (ts-cfg ts))
         (ss (ts-session ts))
         (cur (if ss (cons (ss-model ss) (ss-provider ss)) (cfg-display-model-provider cfg)))
         (cur-key (model-key (cdr cur) (car cur)))
         (pool (cond
                 ((pair? *favourites*) *favourites*)
                 (else
                  (let ((rec (map car (handle-exceptions _ '() (models-used-read)))))
                    (if (>= (length rec) 2)
                        (take rec (min 8 (length rec)))
                        (map (lambda (m) (model-key (me-provider m) (me-id m)))
                             (collect-available-models cfg (cdr cur) (car cur)))))))))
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
         (ss (ts-session ts))
         (cur-pair (if ss (cons (ss-model ss) (ss-provider ss)) (cfg-display-model-provider cfg)))
         (cur-model (car cur-pair))
         (cur-prov (cdr cur-pair))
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
                               (cfg-thinking cfg) #f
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
         (ss (ts-session ts))
         (mp (if ss (cons (ss-model ss) (ss-provider ss)) (cfg-display-model-provider cfg)))
         (m (model-lookup-entry (cdr mp) (car mp)))
         (levels (me-levels m))
         (cur (cfg-resolve-thinking! cfg (cdr mp) (car mp)))
         ;; where the model is when it remembers no level
         (saved (entry-resolve-thinking m #f #f (cfg-default-thinking cfg)))
         (idx (let loop ((xs levels) (i 0))
                (cond ((null? xs) 0)
                      ((string=? (car xs) cur) i)
                      (else (loop (cdr xs) (+ i 1)))))))
    (ts-thinking-panel-set! ts (make-thinking-panel levels idx cur saved))
    (ts-dirty?-set! ts #t)))

(define (tui-run-claude-login! ts)
  (let ((cbin (auth-find-bin "claude")))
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
    ((or (string=? prov "openrouter") (string=? prov "codex"))
     (let ((ls (handle-exceptions exn
                 (begin
                   (tui-append-item! ts (vector 'notice (string-append "Login failed to start: " (condition->message exn)) #t))
                   #f)
                 (login-start-oauth! prov))))
       (when ls
         (ts-login-session-set! ts ls)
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
                  #f))
         (tui-flash! ts (string-append "waiting for " prov " login…") 2500))))
    (else
     (tui-append-item! ts (vector 'notice
                                  (string-append "Unknown login provider: `" prov "` (supported: `openrouter`, `claude-code`, `codex`)")
                                  #t)))))

(define (tui-open-login-picker! ts)
  (tui-close-panels! ts)
  (let* ((logged (auth-logged-in-providers))
         (tag (lambda (p desc)
                (if (member p logged) (string-append "logged in · " desc) desc)))
         (choices (list (vector "openrouter"  "openrouter"  (tag "openrouter"  "OAuth PKCE or API key") #f)
                        (vector "claude-code" "claude-code" (tag "claude-code" "Claude subscription via claude CLI") #f)
                        (vector "codex"       "codex"       (tag "codex"       "Sign in with ChatGPT") #f))))
    (ts-picker-set!
     ts
     (picker-open "login provider" choices #f
                  (lambda (val)
                    (ts-picker-set! ts #f)
                    (when val (tui-start-login! ts val))
                    (ts-dirty?-set! ts #t))))))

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
   ts "palette"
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
       (ts-quit?-set! ts #t))
      ((string=? cmd "/help")
       (tui-append-item!
        ts
        (vector 'notice
                (string-append
                 "`enter` send. while it works: steer, lands after the running command\n"
                 "`alt+enter` queue for when it is done · `up` take queued messages back\n"
                 "`esc` cancel · `esc` twice on empty prompt: session tree (`/tree`)\n"
                 "`ctrl+c` clear prompt (twice to leave) · `ctrl+d` leave\n"
                 "`ctrl+o` cycle commands: collapsed · compact · expanded · `ctrl+t` toggle thoughts\n"
                 "`ctrl+p` cycle `Σ` diffs: collapsed · files · expanded\n"
                 "click a command for output & file delta, or `Σ` for post-turn diffs\n"
                 "`ctrl+l` models · `alt+n` cycle favourite models · `tab` complete a command\n"
                 "`ctrl+g` write prompt in `$EDITOR` · `down` in empty prompt: jobs\n"
                 "`alt+o` last command output in `$PAGER` · `alt+p` / `alt+e` open active diff in pager/editor\n"
                 "`ctrl+v` paste the clipboard, text or image · or paste an image file path\n\n"
                 "`!` your shell: the model gets the command and its output with your next message\n"
                 "`!!` your shell, and the model sees none of it\n\n"
                 "`/` commands: "
                 (str-join (map (lambda (e) (string-append "`" (car e) "`")) *slash-commands*) " "))
                #f)))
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
       (let* ((ss (ts-session ts))
              (cur (if ss (cons (ss-model ss) (ss-provider ss)) (cfg-display-model-provider (ts-cfg ts))))
              (levels (model-thinking-levels (cdr cur) (car cur))))
         (cond
           ((= (string-length arg) 0) (tui-open-thinking-panel! ts))
           ((string=? arg "reset") (tui-apply-thinking! ts #f))
           ((member arg levels) (tui-apply-thinking! ts arg))
           (else
            (tui-append-item! ts (vector 'notice
                                         (string-append "`" (car cur) "` has no thinking level `" arg
                                                        "`. It has: `" (str-join levels "`, `")
                                                        "`. `/thinking reset` forgets the level chosen for it.")
                                         #t))))))
      ((string=? cmd "/login")
       (if (= (string-length arg) 0)
           (tui-open-login-picker! ts)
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
             (if dir
                 (tui-resume-or-ask-dir! ts dir)
                 (tui-append-item! ts (vector 'notice (string-append "No session matches `" arg "`") #t))))))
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
       (tui-cancel-active! ts #t)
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
         (ephem (ts-ephemeral-secrets ts)))
    (tui-end-user-job! ts (if err? 'error 'success) (if (sj-timed-out? sj) 'timeout code))
    (unless (ts-tool-job ts) (ts-ephemeral-secrets-set! ts '())) ; a password may be for the model's
    (when (ts-session ts) (session-ingest-name! (ts-session ts)))
    (tui-jobs-look-now! ts)
    (unless private?
      (handle-exceptions exn
        (tui-append-item! ts (vector 'notice (format "Not added to the transcript: ~A" exn) #t))
        (let* ((ss (tui-ensure-session! ts))
               (msg (string-append "I ran this myself:\n```\n$ " (sj-command sj) "\n"
                                   (shell-job-format-result sj (ss-dir ss) (session-next-cmd-seq! ss) ephem)
                                   "\n```")))
          (cond
            ((eq? (ts-phase ts) 'idle)
             (tui-take-up-edit! ts ss)       ; the command may have been an edit of the transcript
             (session-append-user! ss msg #f))
            ((eq? (vector-ref job 2) 'followup)
             (ts-followup-queue-set! ts (append (ts-followup-queue ts) (list msg))))
            (else
             (ts-steer-queue-set! ts (append (ts-steer-queue ts) (list msg))))))))))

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
      ((and mode (ts-user-job ts))
       (tui-flash! ts "a command of yours is running" 1400))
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
         ((not (eq? (ts-phase ts) 'idle))
          (if (eq? queue-mode 'followup)
              (ts-followup-queue-set! ts (append (ts-followup-queue ts) (list text)))
              (ts-steer-queue-set! ts (append (ts-steer-queue ts) (list text))))
          (ts-dirty?-set! ts #t))
         (else
          (let ((ss (tui-ensure-session! ts)))
            (tui-send-user! ts ss text)
            (tui-start-llm-turn! ts))))))))

