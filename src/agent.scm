;;;; agent.scm — Freehand core: singular shell tool, mutable native transcript.json,
;;;; resource meter and agent loop.

(import (chicken base)
        (chicken file)
        (chicken format)
        (chicken pathname)
        (chicken process-context)
        (chicken string)
        (srfi 4))

;;; ---------------------------------------------------------------------------
;;; Singular shell tool execution
;;; ---------------------------------------------------------------------------

(define *handoff-max-bytes* 65536)        ;; inline shell result plus the log path and truncation notice
(define *shell-max-result-bytes* 51200)    ;; 50 KiB retained inline in tool result: half from each end
(define *shell-max-mem-bytes*    2097152)  ;; 2 MiB hard memory cap while streaming
(define *shell-head-bytes*       65536)    ;; of an output past that cap, what is kept from the start

;; argv for one command. The shell is not started as a login shell: a command sees the
;; environment collar itself has (a development shell's PATH, your variables), not the
;; one a fresh login would build.
(define (shell-command-argv shell-name command)
  (let ((exe (cond
               ((and (string=? shell-name "bash") (get-environment-variable "COLLAR_BASH_BIN")) => identity)
               ((and *shell-path* (string=? (pathname-strip-directory *shell-path*) shell-name)) *shell-path*)
               ((string=? shell-name "bash") (sys-default-bash))
               (else shell-name))))
    (if (string=? shell-name "nu")
        (list exe "--no-config-file" "-c"
              (string-append "$env.config.table.mode = \"none\"; "
                             "$env.config.table.index_mode = \"never\";\n"
                             command))
        (list exe "-c" command))))

(define-record-type shell-job
  (make-shell-job call-id command timeout-s pid fd start-ms deadline-ms
                  chunks total-bytes exit-code timed-out? done?
                  shown-bytes shown-ms answered?)
  shell-job?
  (call-id        sj-call-id)
  (command        sj-command)
  (timeout-s      sj-timeout-s)
  (pid            sj-pid)
  (fd             sj-fd             sj-fd-set!)
  (start-ms       sj-start-ms)
  (deadline-ms    sj-deadline-ms)
  (chunks         sj-chunks         sj-chunks-set!)
  (total-bytes    sj-total-bytes    sj-total-bytes-set!)
  (exit-code      sj-exit-code      sj-exit-code-set!)
  (timed-out?     sj-timed-out?     sj-timed-out?-set!)
  (done?          sj-done?          sj-done?-set!)
  (shown-bytes    sj-shown-bytes    sj-shown-bytes-set!)
  (shown-ms       sj-shown-ms       sj-shown-ms-set!)
  (answered?      sj-answered?      sj-answered?-set!))

(define (shell-job-start! call-id shell-name command timeout-s env-alist #!optional (sandbox-spec #f))
  (let* ((clamped-s (max 1 (min 86400 (if (and (integer? timeout-s) (> timeout-s 0)) timeout-s 120))))
         (now (now-ms))
         (argv (shell-command-argv shell-name command))
         (proc (proc-spawn argv env-alist #t #f sandbox-spec)))
    (if (not proc)
        (make-shell-job call-id command clamped-s -1 -1 now now
                        (list (string-append "collar: failed to exec " shell-name))
                        0 127 #f #t -1 0 #f)
        (make-shell-job call-id command clamped-s
                        (vector-ref proc 0) (vector-ref proc 1)
                        now (+ now (* clamped-s 1000))
                        '() 0 #f #f #f -1 0 #f))))

;; What a call asks the shell to run. A model can send anything: what is not a string
;; runs nothing.
(define (tool-call-command args)
  (let ((c (json-alist-ref args "command" #f)))
    (if (string? c) c "")))

;; The seconds a call may run: those it asked for (a number, or a string of one), rounded
;; up and held to 1..86400, else default-s.
(define (tool-call-timeout args default-s)
  (let* ((v (json-alist-ref args "timeout_s" #f))
         (t (if (string? v) (string->number (str-trim v)) v)))
    (if (and (real? t) (finite? t) (> t 0))
        (min 86400 (max 1 (inexact->exact (ceiling t))))
        default-s)))

;; What the command printed. Of an output past the memory cap, a line stands for the middle.
(define (shell-job-output-string sj)
  (let* ((s (string-concat-rev (sj-chunks sj)))
         (dropped (- (sj-total-bytes sj) (string-length s))))
    (if (> dropped 0)
        (string-append (substring s 0 *shell-head-bytes*)
                       "\n[" (number->string dropped) " bytes were not kept]\n"
                       (substring s *shell-head-bytes* (string-length s)))
        s)))

;; Pump non-blocking stdout/stderr and enforce deadline. Returns #t when finished.
(define (shell-job-pump! sj)
  (if (sj-done? sj)
      #t
      (begin
        ;; Check timeout deadline
        (when (and (>= (now-ms) (sj-deadline-ms sj)) (not (sj-timed-out? sj)))
          (sj-timed-out?-set! sj #t)
          (when (> (sj-pid sj) 0)
            (proc-kill-group! (sj-pid sj) SIGTERM)))
        (when (and (sj-timed-out? sj)
                   (>= (now-ms) (+ (sj-deadline-ms sj) 1500))
                   (> (sj-pid sj) 0))
          (proc-kill-group! (sj-pid sj) SIGKILL))
        ;; Drain pipe
        (when (>= (sj-fd sj) 0)
          (let loop ()
            (let ((chunk (fd-read-nb (sj-fd sj) 16384)))
              (cond
                ((not chunk)
                 (fd-close! (sj-fd sj))
                 (sj-fd-set! sj -1))
                ((string=? chunk "") #f)
                (else
                 (let* ((total (+ (sj-total-bytes sj) (string-length chunk)))
                        (chunks (cons chunk (sj-chunks sj)))
                        (half (quotient *shell-max-mem-bytes* 2)))
                   ;; Past the cap, keep the head and the last half of it, once per further half
                   (sj-chunks-set! sj
                     (if (and (> total *shell-max-mem-bytes*)
                              (> (quotient total half) (quotient (sj-total-bytes sj) half)))
                         (let* ((s (string-concat-rev chunks)) (len (string-length s)))
                           (list (substring s (- len half) len) (substring s 0 *shell-head-bytes*)))
                         chunks))
                   (sj-total-bytes-set! sj total))
                 (unless (sys-term-signal) (loop)))))))
        ;; Reap the shell once and keep its status: something it left running can hold the
        ;; pipe after it exits, and a second waitpid() finds no child to report on.
        (unless (sj-exit-code sj)
          (let ((code (if (> (sj-pid sj) 0) (proc-wait-nb (sj-pid sj)) 127)))
            (when code (sj-exit-code-set! sj code))))
        (when (sj-exit-code sj)
          (cond
            ((< (sj-fd sj) 0)
             (sj-done?-set! sj #t))
            ((sj-timed-out? sj)
             (fd-close! (sj-fd sj))
             (sj-fd-set! sj -1)
             (sj-done?-set! sj #t))))
        (sj-done? sj))))

(define (shell-job-abort! sj)
  (when (and sj (not (sj-done? sj)))
    (when (> (sj-pid sj) 0)
      (proc-stop-group! (sj-pid sj)))
    (when (>= (sj-fd sj) 0)
      (fd-close! (sj-fd sj))
      (sj-fd-set! sj -1))
    (sj-exit-code-set! sj 130)
    (sj-done?-set! sj #t)))

;; Save the retained output in $COLLAR_SESSION/logs/ if it exceeds the inline limit.
;; What the model gets never holds a secret of the session: see secret.scm.
;; One line in $COLLAR_SESSION/events.jsonl: what the harness did, in order.
;; Append-only and never read back by collar or sent to the model, so an
;; edit to it changes nothing. A failed write loses the line, not the turn.
(define (session-log-event! session-dir event fields)
  (handle-exceptions _ #f
    (file-append! (make-pathname session-dir "events.jsonl")
                  (string-append
                   (json->string (cons (cons "ts" (now-epoch)) (cons (cons "event" event) fields)))
                   "\n"))))

(define (shell-job-format-result sj session-dir cmd-seq #!optional (extra-secrets '()))
  (let* ((all-secrets (append extra-secrets (secrets-read session-dir)))
         (raw (secrets-redact (shell-job-output-string sj) all-secrets))
         (len (string-length raw))
         (code (or (sj-exit-code sj) 0))
         (body
          (if (<= len *shell-max-result-bytes*)
              raw
              (let* ((logs-dir (make-pathname session-dir "logs"))
                     (log-path (make-pathname logs-dir (string-append "cmd-" (number->string cmd-seq) ".log")))
                     (half (quotient *shell-max-result-bytes* 2)))
                (mkdir-p-mode! logs-dir #o700)
                (write-file-atomic! log-path raw #o600)
                (string-append (substring raw 0 half)
                               "\n[the middle of " (number->string (sj-total-bytes sj))
                               " bytes of output is left out; log: " log-path "]\n"
                               (substring raw (- len half) len)))))
         (status-line
          (if (sj-timed-out? sj)
              (string-append "\n[timed out after " (number->string (sj-timeout-s sj)) "s; exit " (number->string code) "]")
              (string-append "\n[exit " (number->string code) "]"))))
    (session-log-event! session-dir "command"
                        `(("call_id" . ,(or (sj-call-id sj) 'null))
                          ("command" . ,(secrets-redact (sj-command sj) all-secrets))
                          ("exit" . ,code)
                          ("timed_out" . ,(if (sj-timed-out? sj) #t #f))
                          ("ms" . ,(- (now-ms) (sj-start-ms sj)))
                          ("bytes" . ,(sj-total-bytes sj))))
    (string-append body status-line (if (sj-answered? sj) "\n[question answered]" ""))))

;;; ---------------------------------------------------------------------------
;;; Mutable native transcript.json + resource meter (Freehand Appendix B)
;;; ---------------------------------------------------------------------------

;; Keep a node's items in memory until they have been appended to the log.
(define-record-type tree-span
  (make-tree-span path offset length)
  tree-span?
  (path span-path)
  (offset span-offset)
  (length span-length))

(define-record-type tree-node
  (make-tree-node id parent kind label text err? snapshot? proto ts items-at vcs-tree)
  tree-node?
  (id        tn-id)
  (parent    tn-parent)
  (kind      tn-kind)
  (label     tn-label)
  (text      tn-text)
  (err?      tn-err?)
  (snapshot? tn-snapshot?)
  (proto     tn-proto)
  (ts        tn-ts)
  (items-at  tn-items-at  tn-items-at-set!)
  (vcs-tree  tn-vcs-tree))

(define-record-type session-state
  (make-session-state dir transcript-path proto model provider base-url api-key
                      extra-headers thinking
                      shell-name start-ms turn-count items-vec written? prev-items-vec
                      context-tokens total-in total-cached total-out total-cost
                      cmd-seq interactive? name named? created budget
                      forked-from tree-head tree-next-id tree-nodes tree-pending edit-report prev-tree-head
                      model-entry moved? base-url-given window converted? heard cache)
  session-state?
  (dir             ss-dir)
  (transcript-path ss-transcript-path)
  (proto           ss-proto           ss-proto-set!)
  (model           ss-model           ss-model-set!)
  (provider        ss-provider        ss-provider-set!)
  (base-url        ss-base-url        ss-base-url-set!)
  (api-key         ss-api-key         ss-api-key-set!)
  (extra-headers   ss-extra-headers   ss-extra-headers-set!)
  (thinking        ss-thinking        ss-thinking-set!)
  (shell-name      ss-shell-name)
  (start-ms        ss-start-ms)
  (turn-count      ss-turn-count      ss-turn-count-set!)
  (items-vec       ss-items-vec       ss-items-vec-set!)
  (written?        ss-written?        ss-written?-set!)
  (prev-items-vec  ss-prev-items-vec  ss-prev-items-vec-set!)
  (context-tokens  ss-context-tokens  ss-context-tokens-set!)
  (total-in        ss-total-in        ss-total-in-set!)
  (total-cached    ss-total-cached    ss-total-cached-set!)
  (total-out       ss-total-out       ss-total-out-set!)
  (total-cost      ss-total-cost      ss-total-cost-set!)
  (cmd-seq         ss-cmd-seq         ss-cmd-seq-set!)
  (interactive?    ss-interactive?)
  (name            ss-name            ss-name-set!)
  (named?          ss-named?          ss-named?-set!)
  (created         ss-created)
  (budget          ss-budget          ss-budget-set!)
  (forked-from     ss-forked-from     ss-forked-from-set!)
  (tree-head       ss-tree-head       ss-tree-head-set!)
  (tree-next-id    ss-tree-next-id    ss-tree-next-id-set!)
  (tree-nodes      ss-tree-nodes      ss-tree-nodes-set!)
  (tree-pending    ss-tree-pending    ss-tree-pending-set!)
  (edit-report     ss-edit-report     ss-edit-report-set!)
  (prev-tree-head  ss-prev-tree-head  ss-prev-tree-head-set!)
  (model-entry     ss-model-entry     ss-model-entry-set!)   ;; the catalog's entry for the model: window, images
  (moved?          ss-moved?          ss-moved?-set!)        ;; /tree moved the conversation; the next prompt says so
  ;; The base URL the operator gave, or #f for the provider's own: meta.json keeps it for -c
  (base-url-given  ss-base-url-given  ss-base-url-given-set!)
  (window          ss-window          ss-window-set!)        ;; the model's known window in tokens, or #f
  (converted?      ss-converted?      ss-converted?-set!)    ;; the conversation is in a new form; the next prompt says so
  ;; (ms of the last word to or from the operator, or reminder; replies without text since; reminders)
  (heard           ss-heard           ss-heard-set!)
  (cache           ss-cache           ss-cache-set!))

(define (session-over-budget? ss)
  (let ((b (ss-budget ss)))
    (and (number? b) (> b 0) (>= (ss-total-cost ss) b))))

(define (session-sandbox-spec cfg ss)
  (let ((mode (cond
                ((equal? (cfg-leash cfg) "vault-shield") 1)
                ((equal? (cfg-leash cfg) "workspace")    2)
                (else 0))))
    (when (and (> mode 0) (not (memory-disabled?)))
      (seed-memory-if-missing! (cfg-default-memory cfg))
      (handle-exceptions _ #f
        (mkdir-p-mode! (collar-state-dir) #o700)
        (ensure-file-mode! (collar-memory-path) #o600)))
    (and (> mode 0)
         (vector mode (current-directory) (and ss (ss-dir ss)) (jobs-dir)))))

(define (proto-schema-family proto)
  (case proto
    ((gemini)                 'gemini)
    ((anthropic claude-code)  'anthropic)
    ((openai-responses codex) 'responses)
    (else                     'chat)))

;; The transcript in the form of another API: what was said, the commands and what they
;; printed. Thinking stays behind. A call gets a new ID, because an API can
;; refuse the form of another's, or an ID that occurs again.
(define (transcript-convert proto items)
  (let ((out '()) (text '()) (calls '()) (results '()) (n 0))
    (define (emit! its) (set! out (append (reverse its) out)))
    (define (flush!)
      (let* ((made (reverse calls))
             (asst (if (or (pair? text) (pair? made))
                       (assistant-items proto (str-join (reverse text) "\n") '() (map cdr made)) '())))
        (emit! asst)
        (when (pair? made)
          (emit! (tool-result-items
                  proto
                  (map (lambda (c)
                         (let ((r (assoc (car c) results)))
                           (cons (vector-ref (cdr c) 0) (if r (cdr r) interrupted-result))))
                       made)
                  "" (and (pair? asst) (car asst)))))
        (set! text '())
        (set! calls '())
        (set! results '())))
    (define (blank? t) (string=? (str-trim t) ""))
    (define (say! t)
      (unless (blank? t)
        (when (pair? results) (flush!))
        (set! text (cons t text))))
    (define (call! id name args)
      (when (pair? results) (flush!))
      (set! n (+ n 1))
      (let* ((raw (if (string? args) args (json->string args)))
             (parsed (json-parse-safe raw)))
        (set! calls (cons (cons id (vector (string-append "call_" (number->string n)) name
                                           (if (json-object? parsed) parsed '()) raw))
                          calls))))
    (define (result! id body)
      (when (assoc id calls)
        (set! results (cons (cons id (tree-item-text body)) results))))
    (for-each
     (lambda (native)
       (let* ((it (gemini-view native))
              (type (json-alist-ref it "type")) (role (json-alist-ref it "role")) (content (json-alist-ref it "content")))
         (cond
           ((equal? type "function_call")
            (call! (json-alist-ref it "call_id") (json-alist-ref it "name") (json-alist-ref it "arguments" "{}")))
           ((equal? type "function_call_output") (result! (json-alist-ref it "call_id") (json-alist-ref it "output")))
           ((equal? role "tool") (result! (json-alist-ref it "tool_call_id") content))
           ((equal? role "user")
            (for-each (lambda (b) (result! (json-alist-ref b "tool_use_id") (json-alist-ref b "content")))
                      (blocks-of content "tool_result"))
            (let ((t (tree-item-text content)) (images (item-images native)))
              (when (or (pair? images) (not (blank? t)))
                (flush!)
                (emit! (list (user-item proto t images))))))
           ((equal? role "assistant")
            (say! (tree-item-text content))
            (for-each (lambda (b) (call! (json-alist-ref b "id") (json-alist-ref b "name") (json-alist-ref b "input" '())))
                      (blocks-of content "tool_use"))
            (let ((tcs (json-alist-ref it "tool_calls")))
              (when (vector? tcs)
                (for-each (lambda (c)
                            (let ((f (json-alist-ref c "function" '())))
                              (call! (json-alist-ref c "id") (json-alist-ref f "name") (json-alist-ref f "arguments" "{}"))))
                          (vector->list tcs))))))))
     (vector->list items))
    (flush!)
    (list->vector (reverse out))))

;; Atomically claim a fresh session directory under `root`.
(define (session-alloc-dir! root prefix)
  (let ((base (make-pathname root
                             (string-append prefix
                                            (number->string (now-epoch)) "-"
                                            (number->string (sys-getpid))))))
    (mkdir-p-mode! root #o700)
    (let claim ((dir base) (n 1))
      (cond ((mkdir-new! dir) dir)
            ((file-exists? dir) (claim (string-append base "-" (number->string n)) (+ n 1)))
            (else (error "Cannot create the session directory" dir))))))

;; Settle the thinking level `cfg` holds for this model and return it: the level asked
;; for if the model has it, else the model's own. See model-resolve-thinking.
(define (cfg-resolve-thinking! cfg provider model)
  (let ((th (model-resolve-thinking cfg provider model (cfg-thinking cfg))))
    (cfg-thinking-set! cfg th)
    th))

;; A prompt or /name can start several sessions in the same second after /clear.
(define (session-create! cfg interactive?)
  (receive (proto base-url model api-key provider extra-hdrs) (cfg-resolve-endpoint cfg)
    (let* ((root (if (and (cfg-ephemeral? cfg) (not (cfg-session-dir cfg)))
                     (or (get-environment-variable "TMPDIR") "/tmp")
                     (sessions-root)))
           (sdir (or (cfg-session-dir cfg)
                     (session-alloc-dir! root (if (cfg-ephemeral? cfg) "collar-eph-" "s-"))))
           (tpath (make-pathname sdir "transcript.json")))
      (when (cfg-session-dir cfg) (mkdir-p-mode! sdir #o700))
      (make-session-state sdir tpath proto model provider base-url api-key
                          extra-hdrs (cfg-resolve-thinking! cfg provider model)
                          (cfg-shell cfg) (now-ms) 0 (vector) #f (vector)
                          0 0 0 0 0.0
                          0 interactive? "" #f (now-epoch) (cfg-budget cfg)
                          #f 0 1 '() #f #f 0 (model-lookup-entry provider model) #f
                          (cfg-base-url cfg) #f #f (list (now-ms) 0 0) #f))))

;; Without the thinking: Anthropic blocks, Responses reasoning items and the reasoning
;; field of a Chat message.
(define (strip-thinking items-vec)
  (define (not-thinking? v)
    (not (member (json-alist-ref v "type" #f) '("thinking" "redacted_thinking" "reasoning"))))
  (list->vector
   (map (lambda (it)
          (filter-map (lambda (p)
                        (cond
                          ((member (car p) '("reasoning_content" "reasoning" "reasoning_details")) #f)
                          ((and (string=? (car p) "content") (vector? (cdr p)))
                           (cons "content" (list->vector (filter not-thinking? (vector->list (cdr p))))))
                          (else p)))
                      it))
        (filter not-thinking? (vector->list items-vec)))))

;; The thinking an item shows as text, in any of these forms.
(define (item-thinking it)
  (define (field obj key)
    (let ((t (json-alist-ref obj key)))
      (if (and (string? t) (not (string=? t ""))) (list t) '())))
  (define (fields key name)
    (let ((parts (json-alist-ref it key)))
      (if (vector? parts) (append-map (lambda (p) (field p name)) (vector->list parts)) '())))
  (str-join (append (fields "content" "thinking")
                    (if (equal? (json-alist-ref it "type") "reasoning")
                        (append (fields "summary" "text") (fields "content" "text"))
                        '())
                    (field it "reasoning_content")
                    (field it "reasoning")
                    (fields "reasoning_details" "summary")
                    (fields "reasoning_details" "text"))
            "\n\n"))

;; A model gets the thinking of the one before it. Many take it or ignore it.
(define (thinking-refusal? status text)
  (and (memv status '(400 422))
       (string? text)
       (let ((t (string-downcase text)))
         (any (lambda (w) (str-contains? t w)) '("reasoning" "encrypted" "thinking" "signature" "thought")))))

;; -> what to tell the operator, or #f if there was no thinking to remove.
(define (session-drop-thinking! ss)
  (let ((items (strip-thinking (ss-items-vec ss))))
    (and (not (equal? items (ss-items-vec ss)))
         (begin
           (ss-items-vec-set! ss items)
           (session-write-transcript! ss)
           (session-tree-push! ss 'edit "earlier thinking removed" #f #f #t items)
           "The provider refused the earlier thinking. It was removed from the transcript. Retrying."))))

;; At a model boundary the next request already has a cold cache. Keep the
;; newest 32 KB of successful output, in whole results. Do not move the meter,
;; job notifications, or other text appended after the command's exit status.
(define (handoff-items dir items)
  (let ((left 32768) (changed? #f))
    (define (replace obj field val)
      (map (lambda (p) (if (equal? field (car p)) (cons field val) p)) obj))
    (define (result obj key)
      (let* ((s (json-alist-ref obj key))
             (i (and (string? s) (str-last-index-of s "\n[exit "))))
        (cond
          ((or (not i) (not (equal? (str-index-of s "\n[exit 0]" i) i))
               (str-contains? s "\n[timed out")
               (str-contains? s "\n[question answered]")
               (str-contains? s "\n[job #")
               (str-prefix? "[earlier output, " s)
               (eq? (json-alist-ref obj "is_error") #t)) obj)
          (else
           (let ((old? (<= left 0)))
             (set! left (- left i))
             (if (or (not old?) (< i 1024) (> i *handoff-max-bytes*)) obj
                 (let* ((body (substring s 0 i))
                        (name (string-append "output-" (sha256-hex body)))
                        (path (make-pathname dir name)))
                   (write-file-atomic! path body #o600)
                   (set! changed? #t)
                   (replace obj key (string-append "[earlier output, " (number->string i)
                                                   " bytes; read with: sh -c 'cat \"$COLLAR_SESSION/" name "\"']"
                                                   (substring s i))))))))))
    ;; Visit batches last to first. Scheme does not specify the order of map.
    (define (blocks it key)
      (let loop ((bs (reverse (vector->list (json-alist-ref it key)))) (out '()))
        (if (null? bs) (replace it key (list->vector out))
            (let* ((b (car bs)) (f (json-alist-ref b "functionResponse"))
                   (r (json-alist-ref f "response")))
              (loop (cdr bs)
                    (cons (cond (r (replace b "functionResponse" (replace f "response" (result r "output"))))
                                ((equal? (json-alist-ref b "type") "tool_result") (result b "content"))
                                (else b)) out))))))
    (define (visit it)
      (cond
        ((equal? (json-alist-ref it "type") "function_call_output") (result it "output"))
        ((equal? (json-alist-ref it "role") "tool") (result it "content"))
        ((pair? (gemini-functions it "functionResponse")) (blocks it "parts"))
        ((pair? (blocks-of (json-alist-ref it "content") "tool_result")) (blocks it "content"))
        (else it)))
    ;; Keep a whole batch when a command asked the operator a question.
    (define (question? it)
      (let* ((v (gemini-view it)) (cs (json-alist-ref v "tool_calls")))
        (define (asks? args) (str-contains? (tree-args-cmd args) "collar ask"))
        (or (asks? (json-alist-ref v "arguments"))
            (and (vector? cs)
                 (any (lambda (c) (asks? (json-alist-ref (json-alist-ref c "function") "arguments")))
                      (vector->list cs)))
            (any (lambda (b) (asks? (json-alist-ref b "input")))
                 (blocks-of (json-alist-ref v "content") "tool_use")))))
    (let ((keep (make-vector (vector-length items) #f)))
      (let loop ((i 0) (asked? #f))
        (when (< i (vector-length items))
          (let* ((it (vector-ref items i))
                 (next? (or (question? it)
                            (and asked? (or (equal? (json-alist-ref it "type") "function_call")
                                            (equal? (json-alist-ref it "type") "function_call_output")
                                            (equal? (json-alist-ref it "role") "tool"))))))
            (vector-set! keep i asked?)
            (loop (+ i 1) next?))))
      (let loop ((i (- (vector-length items) 1)) (out '()))
        (if (< i 0) (if changed? (list->vector out) items)
            (let ((it (vector-ref items i)))
              (loop (- i 1) (cons (if (vector-ref keep i) it (visit it)) out))))))))

;; Refresh session endpoint/auth/thinking from cfg (e.g. after /models, /thinking, or Codex refresh).
(define (session-refresh-endpoint! ss cfg)
  (let ((old-proto (ss-proto ss))
        (old-provider (ss-provider ss))
        (old-model (ss-model ss)))
    (receive (proto base-url model api-key provider extra-hdrs) (cfg-resolve-endpoint cfg)
      (let* ((switch? (not (and (eq? old-proto proto) (equal? old-provider provider) (equal? old-model model))))
             (items (ss-items-vec ss))
             (convert? (not (eq? (proto-schema-family old-proto) (proto-schema-family proto))))
             (sent (if (and switch? (not (ss-tree-pending ss)) (zero? (vector-length (ss-prev-items-vec ss))))
                       (handoff-items (ss-dir ss) items) items)))
        (when switch? (session-ensure-tree! ss))
        (ss-proto-set! ss proto)
        (ss-base-url-set! ss base-url)
        (ss-model-set! ss model)
        (ss-api-key-set! ss api-key)
        (ss-provider-set! ss provider)
        (ss-extra-headers-set! ss extra-hdrs)
        (ss-base-url-given-set! ss (cfg-base-url cfg))
        (ss-thinking-set! ss (cfg-resolve-thinking! cfg provider model))
        (ss-model-entry-set! ss (model-lookup-entry provider model))
        (ss-window-set! ss #f)
        (cond
          ((and convert? (> (vector-length items) 0))
           (ss-prev-items-vec-set! ss (vector))      ; a copy in the old form is nothing to go back to
           (ss-items-vec-set! ss (transcript-convert proto sent))
           ;; In the middle of a run there is no next prompt to say it with
           (let* ((items (ss-items-vec ss)) (n (vector-length items)))
             (if (and (> n 0) (pair? (item-call-ids proto (vector-ref items (- n 1)) #t)))
                 (ss-items-vec-set! ss (vec-append-list items (list (user-item proto converted-text '()))))
                 (ss-converted?-set! ss #t)))
           (session-write-transcript! ss)
           (session-tree-push! ss 'edit (string-append "switched to " model) #f #f #t (ss-items-vec ss)))
          ((not (eq? sent items))
           (ss-items-vec-set! ss sent)
           (session-write-transcript! ss)
           (session-tree-push! ss 'edit (string-append "switched to " model) #f #f #t sent))
          ((and switch? (> (vector-length items) 0)) (session-write-meta! ss)))))))

(define (blocks-of content type)
  (if (vector? content)
      (filter (lambda (b) (and (json-object? b) (equal? (json-alist-ref b "type" "") type)))
              (vector->list content))
      '()))

;; Validate native transcript items array for the active provider.
(define (transcript-items-valid? proto items)
  (and (vector? items)
       (let ((n (vector-length items)))
         (let loop ((i 0))
           (or (= i n)
               (let ((it (vector-ref items i)))
                 (and (json-object? it)
                      (case proto
                        ((gemini)
                         (let ((parts (json-alist-ref it "parts")))
                           (and (member (json-alist-ref it "role") '("user" "model"))
                                (vector? parts) (positive? (vector-length parts))
                                (not (any (lambda (p) (not (json-object? p))) (vector->list parts))))))
                        ((anthropic claude-code)
                         (let ((role (json-alist-ref it "role" #f)))
                           (and (string? role)
                                (or (string=? role "user") (string=? role "assistant"))
                                (assoc "content" it))))
                        ((openai-responses codex)
                         (or (string? (json-alist-ref it "type" #f))
                             (string? (json-alist-ref it "role" #f))))
                        (else
                         (string? (json-alist-ref it "role" #f))))
                      (loop (+ i 1)))))))))

;; The encoder already has each item's end offset. Four JSON bytes per token is
;; a size estimate, not the provider's token count or a cache hit report.
(define (prefix-tokens ends n)
  (if (zero? n) 0 (quotient (+ (vector-ref ends (- n 1)) 3) 4)))

(define (edit-report before ends after)
  (let* ((a (vector-length before)) (b (vector-length after))
         (kept (let loop ((i 0))
                 (if (and (< i a) (< i b) (equal? (vector-ref before i) (vector-ref after i)))
                     (loop (+ i 1)) i))))
    (format "[harness] transcript.json: ~A->~A items, ~~~A->~~~A tokens. Unchanged prefix: ~A items (~~~A tokens)."
            a b (prefix-tokens ends a) (prefix-tokens *encoded-ends* b) kept (prefix-tokens ends kept))))

;; What stands before and after the items in transcript.json.
(define *transcript-head* "{\n  \"items\": [")
(define (transcript-foot items)
  (let* ((n (vector-length items)) (sizes (make-vector n)))
    (do ((i 0 (+ i 1))) ((= i n))
      (vector-set! sizes i (prefix-tokens *encoded-ends* (+ i 1))))
    (string-append (if (zero? n) "]" "\n  ]") ",\n  \"prefix_tokens\": " (json->string sizes) "\n}\n")))

(define (session-write-transcript! ss)
  (items-encode! (ss-items-vec ss))
  (write-items-atomic! (ss-transcript-path ss) *transcript-head* (transcript-foot (ss-items-vec ss)) #o600)
  (ss-written?-set! ss #t)
  (session-write-meta! ss))

;;; ---------------------------------------------------------------------------
;;; Sessions are directories. transcript.json is the memory; meta.json is small
;;; and flat so that ls, jq and `collar sessions` can answer "which one was that".
;;; ---------------------------------------------------------------------------

(define (sessions-root) (make-pathname (collar-state-dir) "sessions"))
;; A session keeps the text it started with: after a change to the prompt the provider reads the
;; whole conversation again, and Claude drops its earlier thinking.
(define (session-prompt-files! ss cfg)
  (let ((path (make-pathname (ss-dir ss) "prompt.md")))
    (or (read-file-string path)
        (let ((text (load-prompt-files (cfg-default-memory cfg) (cfg-system-prompt cfg))))
          (write-file-atomic! path text #o600)
          text))))

(define (session-id ss) (pathname-strip-directory (ss-dir ss)))

(define (meta-int m k d)
  (let ((v (json-alist-ref m k d)))
    (if (number? v) (inexact->exact (truncate v)) d)))
(define (meta-str m k)
  (let ((v (json-alist-ref m k ""))) (if (string? v) v "")))

(define (session-write-meta! ss)
  (handle-exceptions _ #f
    (write-file-atomic!
     (make-pathname (ss-dir ss) "meta.json")
     (string-append
      (json->string
       (append
        `(("id" . ,(session-id ss)) ("name" . ,(ss-name ss)) ("named" . ,(ss-named? ss))
          ("cwd" . ,(current-directory))
          ("provider" . ,(or (ss-provider ss) "")) ("model" . ,(or (ss-model ss) ""))
          ("proto" . ,(symbol->string (ss-proto ss)))
          ("created" . ,(ss-created ss)) ("updated" . ,(now-epoch)) ("turns" . ,(ss-turn-count ss))
          ("context" . ,(ss-context-tokens ss)) ("in" . ,(ss-total-in ss)) ("cached" . ,(ss-total-cached ss))
          ("out" . ,(ss-total-out ss)) ("usd" . ,(ss-total-cost ss)))
        (if (string? (ss-base-url-given ss)) `(("baseUrl" . ,(ss-base-url-given ss))) '())
        (let ((ff (ss-forked-from ss)))
          (if (and (string? ff) (> (string-length ff) 0))
              `(("forkedFrom" . ,ff))
              '()))))
      "\n")
     #o600)))

(define (session-dir? dir)
  (and (directory-exists? dir)
       (or (file-exists? (make-pathname dir "meta.json"))
           (file-exists? (make-pathname dir "transcript.json"))
           (file-exists? (make-pathname dir "tree.jsonl"))
           (file-exists? (make-pathname dir "tree.json")))))

(define (session-fallback-meta dir)
  (let* ((id (pathname-strip-directory dir))
         (mt (or (file-mtime-ms (make-pathname dir "transcript.json"))
                 (file-mtime-ms (make-pathname dir "meta.json"))
                 (file-mtime-ms (make-pathname dir "tree.jsonl"))
                 (file-mtime-ms dir)))
         (ts (if mt (quotient mt 1000) (now-epoch))))
    `(("id" . ,id) ("name" . "") ("named" . #f) ("cwd" . "")
      ("provider" . "") ("model" . "") ("proto" . "")
      ("created" . ,ts) ("updated" . ,ts) ("turns" . 0)
      ("context" . 0) ("in" . 0) ("cached" . 0) ("out" . 0) ("usd" . 0.0))))

(define (session-read-meta dir)
  (let* ((raw (read-file-string (make-pathname dir "meta.json")))
         (m (and raw (json-parse-safe raw))))
    (and (json-object? m) m)))

(define (session-recover-items-from-tree dir default-proto)
  (let* ((path (make-pathname dir "tree.jsonl"))
         (log (read-tree-index path))
         (old (make-pathname dir "tree.json"))
         (parsed (cond
                   ((and log (> (string-length log) 0)) (tree-log-parse log path default-proto))
                   ((file-exists? old)
                    (let ((raw (read-file-string old)))
                      (and raw (> (string-length raw) 0) (tree-doc-parse raw default-proto))))
                   (else #f))))
    (and parsed (tree-reconstruct-items (vector-ref parsed 0) (vector-ref parsed 1)))))

;; -> list of (dir . meta), newest first.
(define (sessions-list)
  (let ((root (sessions-root)))
    (if (not (directory-exists? root))
        '()
        (sort (filter-map (lambda (d)
                            (let* ((dir (make-pathname root d))
                                   (m (or (session-read-meta dir)
                                          (and (session-dir? dir) (session-fallback-meta dir)))))
                              (and m (cons dir m))))
                          (directory root))
              (lambda (a b) (> (meta-int (cdr a) "updated" 0) (meta-int (cdr b) "updated" 0)))))))

;; which: #t is the latest session of this directory; a string is an id, the tail of an id,
;; a name, or an absolute --session directory. #f when there is none.
(define (session-find which)
  (let ((all (sessions-list)) (cwd (current-directory)))
    (cond
      ((and (string? which) (absolute-pathname? which) (session-dir? which)) which)
      (else
       (let ((hit (find (if (string? which)
                            (lambda (e)
                              (let ((id (meta-str (cdr e) "id")) (nm (meta-str (cdr e) "name")))
                                (or (string=? id which) (string=? nm which) (str-suffix? which id))))
                            (lambda (e) (string=? (meta-str (cdr e) "cwd") cwd)))
                        all)))
         (and hit (car hit)))))))

;; Open a stored session with the provider, model and base URL it last ran, unless the
;; command line named one. If the wire format changed since (another provider), the
;; transcript is converted the way a model switch does it. Truncated or empty state
;; JSON degrades cleanly instead of failing. show, if given, gets the session as soon as its
;; conversation is known: the tree, which can be many times its size, is read after that.
(define (session-load! cfg dir interactive? #!optional show)
  (and (session-dir? dir)
       (let* ((meta (or (session-read-meta dir) (session-fallback-meta dir)))
              (_ (let ((sp (meta-str meta "provider")) (sm (meta-str meta "model"))
                       (su (let ((u (meta-str meta "baseUrl"))) (and (> (string-length u) 0) u))))
                   (if (cfg-model-named? cfg)
                       (cfg-model-named?-set! cfg #f)
                       (unless (or (string=? sp "") (string=? sm "")
                                   (and (equal? sp (cfg-provider cfg)) (equal? sm (cfg-model cfg))
                                        (or (not su) (equal? su (cfg-base-url cfg)))))
                         (cfg-provider-set! cfg sp)
                         (cfg-model-set! cfg sm)
                         (cfg-base-url-set! cfg su)
                         (cfg-thinking-set! cfg #f)))))
              (tpath (make-pathname dir "transcript.json"))
              (raw (read-file-string tpath))
              (parsed (and raw (> (string-length raw) 0) (json-parse-safe raw)))
              (parsed-items (cond ((vector? parsed) parsed)
                                  ((and (json-object? parsed) (vector? (json-alist-ref parsed "items" #f)))
                                   (json-alist-ref parsed "items" #f))
                                  (else #f))))
         (receive (proto base-url model api-key provider extra-hdrs) (cfg-resolve-endpoint cfg)
           (let* ((stored (meta-str meta "proto"))
                  (old-proto (if (string=? stored "") proto (string->symbol stored)))
                  (items (cond
                           (parsed-items parsed-items)
                           ((and raw (= (string-length (str-trim raw)) 0)) (vector))
                           (else (or (session-recover-items-from-tree dir old-proto) (vector)))))
                  (items (transcript-answer-calls old-proto items))
                  (ff-raw (meta-str meta "forkedFrom"))
                  (ff (and (> (string-length ff-raw) 0) ff-raw))
                  (ss (make-session-state dir tpath old-proto
                                          (meta-str meta "model") (meta-str meta "provider") base-url api-key
                                          extra-hdrs (cfg-resolve-thinking! cfg provider model)
                                          (cfg-shell cfg) (now-ms) (meta-int meta "turns" 0) items #f (vector)
                                          0 0 0 0 0.0
                                          0 interactive? (meta-str meta "name") (eq? (json-alist-ref meta "named" #f) #t)
                                          (meta-int meta "created" (now-epoch)) (cfg-budget cfg)
                                          ff 0 1 '() #f #f 0 (model-lookup-entry provider model) #f
                                          (cfg-base-url cfg) #f #f (list (now-ms) 0 0) #f)))
             (ss-context-tokens-set! ss (meta-int meta "context" 0))
             (ss-total-in-set! ss (meta-int meta "in" 0))
             (ss-total-cached-set! ss (meta-int meta "cached" 0))
             (ss-total-out-set! ss (meta-int meta "out" 0))
             (ss-total-cost-set! ss (let ((v (json-alist-ref meta "usd" 0.0))) (if (number? v) (exact->inexact v) 0.0)))
             ;; On a normal -c, typing and dictation need only the transcript. Keep
             ;; the tree unopened until history, /tree or the first change needs it.
             (ss-tree-nodes-set! ss #f)
             (when show (show ss))
             (unless (and show parsed-items (= (vector-length items) (vector-length parsed-items)))
               (session-ensure-tree! ss))
             (session-refresh-endpoint! ss cfg)
             (session-write-transcript! ss)
             ss)))))

;;; ---------------------------------------------------------------------------
;;; Sidecar session tree (tree.jsonl): non-destructive branching & forking while
;;; keeping transcript.json flat and strictly provider-native (Freehand).
;;; One line per node, and a line {"head": id} when the head moves without a new
;;; node. A step appends its line, so it costs the size of the step and not of the
;;; session. Only loading an old tree.json, repairing a damaged log and forking
;;; write the whole file.
;;; ---------------------------------------------------------------------------

(define (session-tree-path ss)
  (make-pathname (ss-dir ss) "tree.jsonl"))

(define (tree-one-line s max-w)
  (let* ((raw (if (string? s) s ""))
         (flat (str-trim (str-replace-all (str-replace-all (str-replace-all raw "\r\n" " ") "\n" " ") "\t" " ")))
         (clean (let loop ((cur flat))
                  (let ((nxt (str-replace-all cur "  " " ")))
                    (if (string=? nxt cur) cur (loop nxt))))))
    (truncate-to-width clean max-w "…")))

;; A refusal of an optional field is not a refusal of a transcript edit.
(define (session-retry! ss cfg state res)
  (let ((err (cdr (assoc 'error res))))
    (and err (not (session-over-budget? ss))
         (cond
           ((and (eq? (ss-proto ss) 'openai-chat) (memv (cdr (assoc 'status res)) '(400 422))
                 (json-alist-ref (sexp-ref res 'request) "stream_options")
                 (str-contains? (string-downcase err) "stream_options"))
            (let ((url (prov-endpoint-url 'openai-chat (ss-base-url ss))))
              (unless (member url *no-stream-options*)
                (set! *no-stream-options* (cons url *no-stream-options*))))
            (cons 0 "Provider refused stream_options. Trying again without it."))
           ((prov-retry! cfg state res)
            => (lambda (retry)
                 (cons (car retry) (string-append (tree-one-line (terminal-label err) 160) " · " (cdr retry)))))
           (else #f)))))

(define (tool-result-error? body)
  (and (string? body)
       (let* ((mi (str-index-of body "\n[harness] turn "))
              (b (if mi (substring body 0 mi) body)))
         (or (string=? b "[cancelled before execution]")
             (string=? b interrupted-result)
             (and (str-last-index-of b "\n[timed out") #t)
             (let ((ei (str-last-index-of b "\n[exit ")))
               (and ei
                    (let* ((rest (substring b (+ ei 7)))
                           (cb (str-index-of rest "]"))
                           (code (and cb (string->number (substring rest 0 cb)))))
                      (and (integer? code) (not (= code 0))))))))))

(define (tree-format-cmds cmds)
  (cond
    ((null? cmds) "(command)")
    ((null? (cdr cmds)) (tree-one-line (car cmds) 160))
    (else (string-append (tree-one-line (car cmds) 120)
                         " · +" (number->string (- (length cmds) 1)) " more"))))

(define (tree-node-find nodes id)
  (find (lambda (n) (= (tn-id n) id)) nodes))

(define (tn-items n)
  (let ((at (tn-items-at n)))
    (if (vector? at)
        at
        (let ((items (json-parse (file-span (span-path at) (span-offset at) (span-length at)))))
          (unless (vector? items) (error "tn-items: not an array" (tn-id n)))
          items))))

;; Return the log line and the range of its items array within that line.
(define (tree-node-line n moved?)
  (let ((start (out-length)))
    (out-add! "{")
    (json-add-fields! (tree-node-fields n) #f 1)
    (when moved? (out-add! ",\"moved\":true"))
    (out-add! ",\"items\":")
    (let ((pos (out-length)))
      (json-add! (tn-items n) #f 1)
      (let ((len (- (out-length) pos)))
        (out-add! "}\n")
        (values (out-take! start) (- pos start) len)))))

(define (tree-node-fields n)
  (append
   `(("id" . ,(tn-id n))
     ("parent" . ,(tn-parent n))
     ("kind" . ,(symbol->string (tn-kind n)))
     ("label" . ,(tn-label n))
     ("err" . ,(if (tn-err? n) #t #f))
     ("snapshot" . ,(if (tn-snapshot? n) #t #f))
     ("proto" . ,(symbol->string (tn-proto n)))
     ("ts" . ,(tn-ts n)))
   (if (string? (tn-text n)) `(("text" . ,(tn-text n))) '())
   (if (vcs-id? (tn-vcs-tree n)) `(("tree" . ,(tn-vcs-tree n))) '())))

;; path: the log, when obj is from its index (read-tree-index).
(define (json->tree-node obj path default-proto)
  (and (json-object? obj)
       (let* ((id (json-alist-ref obj "id" #f))
              (parent (json-alist-ref obj "parent" #f))
              (kind-s (json-alist-ref obj "kind" #f))
              (label (json-alist-ref obj "label" ""))
              (text (json-alist-ref obj "text" #f))
              (err? (eq? (json-alist-ref obj "err" #f) #t))
              (snap? (eq? (json-alist-ref obj "snapshot" #f) #t))
              (proto-s (json-alist-ref obj "proto" #f))
              (ts (json-alist-ref obj "ts" 0))
              (items (let ((v (json-alist-ref obj "items" #f)))
                       (if (and path (vector? v) (= (vector-length v) 2)
                                (exact-integer? (vector-ref v 0)) (> (vector-ref v 0) 0)
                                (exact-integer? (vector-ref v 1)) (>= (vector-ref v 1) 2))
                           (make-tree-span path (vector-ref v 0) (vector-ref v 1))
                           v)))
              (wt (json-alist-ref obj "tree" #f)))
         (and (integer? id) (> id 0)
              (integer? parent) (>= parent 0)
              (string? kind-s) (member kind-s '("user" "tool" "assistant" "edit"))
              (string? label)
              (or (vector? items) (tree-span? items))
              (make-tree-node id parent (string->symbol kind-s) label
                              (and (string? text) text)
                              err? snap?
                              (if (and (string? proto-s) (> (string-length proto-s) 0))
                                  (string->symbol proto-s)
                                  default-proto)
                              (if (number? ts) (inexact->exact (truncate ts)) 0)
                              items
                              (and (vcs-id? wt) wt))))))

;; Collect ancestor chain from root (or nearest snapshot when stop-at-snapshot? is #t) down to head-id.
;; Returns list of tree-nodes in root->leaf order, or #f on a broken chain. A node stands
;; after its parent in the log, so one pass from the end meets them all.
(define (tree-chain nodes head-id #!optional (stop-at-snapshot? #f))
  (let loop ((ns (reverse nodes)) (cur head-id) (acc '()))
    (cond
      ((<= cur 0) acc)
      ((null? ns) #f)
      ((not (= (tn-id (car ns)) cur)) (loop (cdr ns) cur acc))
      ((and stop-at-snapshot? (tn-snapshot? (car ns))) (cons (car ns) acc))
      (else (loop (cdr ns) (tn-parent (car ns)) (cons (car ns) acc))))))

;; The messages you sent on the way to the head, newest first. The output of a ! command
;; and the end of a job are recorded as yours too, and are left out.
(define (session-prompts ss)
  (session-ensure-tree! ss)
  (filter-map (lambda (n)
                (let ((t (tn-text n)))
                  (and (eq? (tn-kind n) 'user)
                       (string? t)
                       (not (str-prefix? "I ran this myself:\n```\n$ " t))
                       (not (str-prefix? "[job #" t))
                       t)))
              (reverse (or (tree-chain (ss-tree-nodes ss) (ss-tree-head ss)) '()))))

;; Reconstruct native items vector at `head-id`, or #f if the chain is broken.
(define (tree-reconstruct-items nodes head-id)
  (let ((chain (tree-chain nodes head-id #t)))
    (and chain
         (handle-exceptions _ #f
           (list->vector (append-map (lambda (n) (vector->list (tn-items n))) chain))))))

(define (tree-item-text content)
  (cond
    ((string? content) content)
    ((vector? content)
     (str-join (filter-map (lambda (b)
                             (and (json-object? b)
                                  (let ((t (json-alist-ref b "type" ""))
                                        (x (json-alist-ref b "text" #f)))
                                    (and (string? x)
                                         (member t '("text" "input_text" "output_text"))
                                         x))))
                           (vector->list content))
               "\n"))
    (else "")))

(define (tree-args-cmd args)
  (let ((a (if (string? args) (or (json-parse-safe args) '()) args)))
    (let ((c (and (json-object? a) (json-alist-ref a "command" #f))))
      (if (string? c) c ""))))

;; Synthesize a clean linear tree from any existing flat transcript.json items vector.
;; Returns (values nodes head next-id).
(define (tree-synthesize-from-items proto items-vec)
  (let* ((n (vector-length items-vec))
         (now (now-epoch))
         (fam (if (eq? proto 'gemini) 'anthropic (proto-schema-family proto))))
    ;; What a Responses model thought and said, which comes before its commands
    (define (assistant-output? it)
      (or (equal? (json-alist-ref it "type" #f) "reasoning")
          (and (equal? (json-alist-ref it "type" #f) "message")
               (equal? (json-alist-ref it "role" #f) "assistant"))))
    (let loop ((i 0) (parent 0) (next-id 1) (acc '()))
      (if (>= i n)
          (values (reverse acc) parent next-id)
          (let* ((native (vector-ref items-vec i))
                 (it (gemini-view native))
                 (role (and (json-object? it) (json-alist-ref it "role" #f)))
                 (type (and (json-object? it) (json-alist-ref it "type" #f)))
                 (content (and (json-object? it) (json-alist-ref it "content" #f))))
            (define (emit! kind label text err? step-items next-i)
              (let ((node (make-tree-node next-id parent kind label text err? #f proto now
                                          (if (eq? proto 'gemini) (subvector items-vec i next-i) (list->vector step-items)) #f)))
                (loop next-i next-id (+ next-id 1) (cons node acc))))
            (cond
              ;; Anthropic / Claude Code
              ((and (eq? fam 'anthropic) (equal? role "assistant") (pair? (blocks-of content "tool_use")))
               (let* ((uses (blocks-of content "tool_use"))
                      (cmds (map (lambda (b) (tree-args-cmd (json-alist-ref b "input" '()))) uses))
                      (has-res? (and (< (+ i 1) n)
                                     (let ((nx (gemini-view (vector-ref items-vec (+ i 1)))))
                                       (and (json-object? nx)
                                            (equal? (json-alist-ref nx "role" #f) "user")
                                            (pair? (blocks-of (json-alist-ref nx "content" #f) "tool_result")))))))
                 (if has-res?
                     (let* ((nx (gemini-view (vector-ref items-vec (+ i 1))))
                            (rbs (blocks-of (json-alist-ref nx "content" #f) "tool_result"))
                            (err? (and (any (lambda (b)
                                              (let ((c (json-alist-ref b "content" "")))
                                                (tool-result-error? (if (string? c) c (tree-item-text c)))))
                                            rbs) #t)))
                       (emit! 'tool (tree-format-cmds cmds) #f err? (list it nx) (+ i 2)))
                     (emit! 'tool (tree-format-cmds cmds) #f #f (list it) (+ i 1)))))
              ((and (eq? fam 'anthropic) (equal? role "assistant"))
               (let ((txt (tree-item-text content)))
                 (emit! 'assistant (tree-one-line txt 160) #f #f (list it) (+ i 1))))
              ((and (eq? fam 'anthropic) (equal? role "user") (not (pair? (blocks-of content "tool_result"))))
               (let ((txt (tree-item-text content)))
                 (emit! 'user (tree-one-line txt 160) txt #f (list it) (+ i 1))))

              ;; OpenAI Responses / Codex
              ((and (eq? fam 'responses) (equal? type "message") (equal? role "user"))
               (let ((txt (tree-item-text content)))
                 (emit! 'user (tree-one-line txt 160) txt #f (list it) (+ i 1))))
              ((and (eq? fam 'responses)
                    (let command-after? ((j i))
                      (and (< j n)
                           (or (equal? (json-alist-ref (vector-ref items-vec j) "type" #f) "function_call")
                               (and (assistant-output? (vector-ref items-vec j)) (command-after? (+ j 1)))))))
               (let scan ((j i) (step '()) (cmds '()) (err? #f) (saw-out? #f))
                 (if (>= j n)
                     (emit! 'tool (tree-format-cmds (reverse cmds)) #f err? (reverse step) j)
                     (let* ((cur (vector-ref items-vec j))
                            (ct (and (json-object? cur) (json-alist-ref cur "type" #f))))
                       (cond
                         ((and (null? cmds) (assistant-output? cur))
                          (scan (+ j 1) (cons cur step) cmds err? saw-out?))
                         ((and (not saw-out?) (equal? ct "function_call"))
                          (scan (+ j 1) (cons cur step)
                                (cons (tree-args-cmd (json-alist-ref cur "arguments" "{}")) cmds)
                                err? #f))
                         ((equal? ct "function_call_output")
                          (scan (+ j 1) (cons cur step) cmds
                                (or err? (tool-result-error? (json-alist-ref cur "output" "")))
                                #t))
                         (else
                          (emit! 'tool (tree-format-cmds (reverse cmds)) #f err? (reverse step) j)))))))
              ((and (eq? fam 'responses) (assistant-output? it))
               (let scan ((j i) (step '()) (txt ""))
                 (if (and (< j n) (assistant-output? (vector-ref items-vec j)))
                     (let ((cur (vector-ref items-vec j)))
                       (scan (+ j 1) (cons cur step)
                             (string-append txt " " (tree-item-text (json-alist-ref cur "content" #f)))))
                     (emit! 'assistant (tree-one-line txt 160) #f #f (reverse step) j))))

              ;; OpenAI Chat
              ((and (eq? fam 'chat) (equal? role "assistant")
                    (let ((tcs (json-alist-ref it "tool_calls" #f)))
                      (and (vector? tcs) (> (vector-length tcs) 0))))
               (let* ((tcs (vector->list (json-alist-ref it "tool_calls" #())))
                      (cmds (map (lambda (tc)
                                   (let ((f (and (json-object? tc) (json-alist-ref tc "function" '()))))
                                     (tree-args-cmd (if (json-object? f) (json-alist-ref f "arguments" "{}") "{}"))))
                                 tcs)))
                 (let scan ((j (+ i 1)) (step (list it)) (err? #f))
                   (if (and (< j n)
                            (json-object? (vector-ref items-vec j))
                            (equal? (json-alist-ref (vector-ref items-vec j) "role" #f) "tool"))
                       (let ((cur (vector-ref items-vec j)))
                         (scan (+ j 1) (cons cur step)
                               (or err? (tool-result-error? (json-alist-ref cur "content" "")))))
                       (emit! 'tool (tree-format-cmds cmds) #f err? (reverse step) j)))))
              ((and (eq? fam 'chat) (equal? role "assistant"))
               (let ((txt (tree-item-text content)))
                 (emit! 'assistant (tree-one-line txt 160) #f #f (list it) (+ i 1))))
              ((and (eq? fam 'chat) (equal? role "user"))
               (let ((txt (tree-item-text content)))
                 (emit! 'user (tree-one-line txt 160) txt #f (list it) (+ i 1))))

              ;; Fallback for any custom/edited item
              (else
               (emit! 'edit (tree-one-line (or (and (string? role) role) (and (string? type) type) "item") 80)
                      #f #f (list it) (+ i 1)))))))))

(define (tree-head-line head moved?)
  (string-append (json->string `(("head" . ,head) ,@(if moved? '(("moved" . #t)) '()))) "\n"))

;; The whole log: each node, then a head line when the head is not the last node
;; or the conversation was moved.
(define (tree-log-string nodes head moved?)
  (string-append
   (apply string-append (map (lambda (n) (receive (line offset len) (tree-node-line n #f) line)) nodes))
   (if (or moved? (not (= head (if (null? nodes) 0 (tn-id (last nodes))))))
       (tree-head-line head moved?)
       "")))

(define (session-tree-rewrite! ss)
  (handle-exceptions _ #f
    (write-file-atomic! (session-tree-path ss)
                        (tree-log-string (ss-tree-nodes ss) (ss-tree-head ss) (ss-moved? ss))
                        #o600)))

;; Returns where in the log the line begins, or #f.
(define (session-tree-append! ss line)
  (handle-exceptions _ #f
    (file-append! (session-tree-path ss) line #o600)))

(define (session-tree-push! ss kind label text err? snapshot? items-vec #!optional (vcs-tree #f))
  (let* ((id (ss-tree-next-id ss))
         (parent (ss-tree-head ss))
         (node (make-tree-node id parent kind (or label "") (and (string? text) text)
                               (and err? #t) (and snapshot? #t)
                               (ss-proto ss) (now-epoch) items-vec
                               (and (vcs-id? vcs-tree) vcs-tree))))
    (ss-tree-nodes-set! ss (append (ss-tree-nodes ss) (list node)))
    (ss-tree-head-set! ss id)
    (ss-tree-next-id-set! ss (+ id 1))
    (receive (line offset len) (tree-node-line node (ss-moved? ss))
      (let ((at (session-tree-append! ss line)))
        (when at
          (tn-items-at-set! node (make-tree-span (session-tree-path ss) (+ at offset) len)))))
    id))

;; Nearest Git tree snapshot for `node`: for a 'user node, its own pre-turn snapshot;
;; for any other node, the newest snapshot along its ancestor chain (inclusive).
(define (session-tree-node-snapshot nodes node)
  (and node
       (if (eq? (tn-kind node) 'user)
           (tn-vcs-tree node)
           (let ((chain (tree-chain nodes (tn-id node) #f)))
             (and chain
                  (let loop ((rs (reverse chain)))
                    (cond ((null? rs) #f)
                          ((tn-vcs-tree (car rs)) => identity)
                          (else (loop (cdr rs))))))))))

;; The index of tree.jsonl at path replayed: #(nodes head moved? torn), or #f if a complete
;; line is neither a node nor a head line, or there is no node. A last line without its
;; newline is an append that did not finish: it is dropped, and torn is how long it is.
(define (tree-log-parse s path default-proto)
  (let* ((len (string-length s))
         (cut (let loop ((i (- len 1)))
                (cond ((< i 0) 0)
                      ((char=? (string-ref s i) #\newline) (+ i 1))
                      (else (loop (- i 1)))))))
    (let loop ((lines (str-split-lines (if (= cut len) s (substring s 0 cut))))
               (nodes '()) (head 0) (moved? #f))
      (cond
        ((null? lines)
         (and (pair? nodes) (vector (reverse nodes) head moved? (- len cut))))
        ((string=? (car lines) "") (loop (cdr lines) nodes head moved?))
        (else
         (let* ((o (json-parse-safe (car lines)))
                (obj? (json-object? o))
                (h (and obj? (not (json-alist-ref o "id" #f)) (json-alist-ref o "head" #f)))
                (n (and obj? (not h) (json->tree-node o path default-proto)))
                (m (and obj? (eq? (json-alist-ref o "moved" #f) #t))))
           (cond (n (loop (cdr lines) (cons n nodes) (tn-id n) m))
                 ((and (integer? h) (>= h 0)) (loop (cdr lines) nodes h m))
                 (else #f))))))))

;; tree.json, the format before tree.jsonl, as tree-log-parse answers, with #f for torn: the
;; loader writes it as tree.jsonl.
(define (tree-doc-parse raw default-proto)
  (let ((parsed (json-parse-safe raw)))
    (and (json-object? parsed)
         (eqv? (json-alist-ref parsed "version" #f) 1)
         (integer? (json-alist-ref parsed "head" #f))
         (>= (json-alist-ref parsed "head" -1) 0)
         (vector? (json-alist-ref parsed "nodes" #f))
         (let* ((raw-nodes (vector->list (json-alist-ref parsed "nodes" #())))
                (nodes (filter-map (lambda (o) (json->tree-node o #f default-proto)) raw-nodes)))
           (and (= (length nodes) (length raw-nodes))
                (vector nodes (json-alist-ref parsed "head" 0)
                        (eq? (json-alist-ref parsed "moved" #f) #t) #f))))))

(define (session-tree-synthesize! ss)
  (receive (snodes shead snext) (tree-synthesize-from-items (ss-proto ss) (ss-items-vec ss))
    (ss-tree-nodes-set! ss snodes)
    (ss-tree-head-set! ss shead)
    (ss-tree-next-id-set! ss snext)
    (session-tree-rewrite! ss)))

(define (session-ensure-tree! ss)
  (unless (ss-tree-nodes ss) (session-tree-load! ss)))

(define (session-tree-load! ss)
  (let* ((old (make-pathname (ss-dir ss) "tree.json"))
         (path (session-tree-path ss))
         (log (read-tree-index path))
         (parsed (if log
                     (tree-log-parse log path (ss-proto ss))
                     (let ((raw (read-file-string old)))
                       (and raw (tree-doc-parse raw (ss-proto ss))))))
         (recon (and parsed (tree-reconstruct-items (vector-ref parsed 0) (vector-ref parsed 1)))))
    (if recon
        (let ((nodes (vector-ref parsed 0)) (torn (vector-ref parsed 3)))
          (ss-tree-nodes-set! ss nodes)
          (ss-tree-head-set! ss (vector-ref parsed 1))
          (ss-tree-next-id-set! ss (+ 1 (list-max (map tn-id nodes) 0)))
          (ss-moved?-set! ss (vector-ref parsed 2))
          (cond ((not torn) (session-tree-rewrite! ss))
                ((> torn 0) (file-truncate path (- (file-size path) torn))))
          (unless (equal? recon (ss-items-vec ss))
            (session-tree-push! ss 'edit "transcript edited" #f #f #t (ss-items-vec ss))))
        (session-tree-synthesize! ss))
    (when (and (file-exists? old) (file-exists? (session-tree-path ss)))
      (handle-exceptions _ #f (delete-file old)))))

;; Ensure tree state reflects the current transcript (e.g. before opening /tree).
(define (session-tree-sync! ss)
  (session-ensure-tree! ss)
  (when (and (null? (ss-tree-nodes ss)) (> (vector-length (ss-items-vec ss)) 0))
    (session-tree-synthesize! ss))
  (let ((recon (tree-reconstruct-items (ss-tree-nodes ss) (ss-tree-head ss))))
    (unless (and recon (equal? recon (ss-items-vec ss)))
      (session-tree-push! ss 'edit "transcript edited" #f #f #t (ss-items-vec ss)))))

;; Rewind / switch branch inside the current session to `target-id` (0 = empty root).
;; Keeps all existing branches intact in tree.jsonl and updates flat transcript.json.
;; `moved?` is #t when files on disk did not move with the branch (tells the model on next turn),
;; and #f when the working tree was restored to match `target-id`.
(define (session-tree-checkout! ss target-id #!optional (moved? #t))
  (session-tree-sync! ss)
  (let* ((nodes (ss-tree-nodes ss))
         (target (and (> target-id 0) (tree-node-find nodes target-id)))
         (items (if (= target-id 0)
                    (vector)
                    (and target (tree-reconstruct-items nodes target-id)))))
    (and items
         (let ((adapted
                (if (and target
                         (> (vector-length items) 0)
                         (not (eq? (proto-schema-family (tn-proto target))
                                   (proto-schema-family (ss-proto ss)))))
                    (transcript-convert (ss-proto ss) items)
                    items)))
           (ss-items-vec-set! ss adapted)
           (ss-prev-items-vec-set! ss (vector))
           (ss-tree-pending-set! ss #f)
           (ss-edit-report-set! ss #f)
           (ss-tree-head-set! ss target-id)
           (ss-moved?-set! ss moved?)
           (session-log-event! (ss-dir ss) "move" `(("node" . ,target-id) ("files_restored" . ,(not moved?))))
           (ss-context-tokens-set! ss 0)
           (session-write-transcript! ss)
           (ss-converted?-set! ss (not (eq? adapted items)))
           (if (not (eq? adapted items))
               (session-tree-push! ss 'edit (string-append "converted for " (ss-model ss)) #f #f #t adapted)
               (session-tree-append! ss (tree-head-line target-id moved?)))
           #t))))

;; Reconcile HTTP 400 rollback on an edited transcript with both transcript.json and tree.jsonl.
(define (session-rollback-transcript! ss err)
  (ss-items-vec-set! ss (ss-prev-items-vec ss))
  (ss-prev-items-vec-set! ss (vector))
  (ss-tree-pending-set! ss #f)
  (ss-edit-report-set! ss #f)
  (session-write-transcript! ss)
  (let ((prev-h (ss-prev-tree-head ss)))
    (if (and (integer? prev-h) (>= prev-h 0)
             (equal? (tree-reconstruct-items (ss-tree-nodes ss) prev-h) (ss-items-vec ss)))
        (begin
          (ss-tree-head-set! ss prev-h)
          (session-tree-append! ss (tree-head-line prev-h (ss-moved? ss))))
        (session-tree-push! ss 'edit "reverted transcript (HTTP 400)" #f #f #t (ss-items-vec ss))))
  ;; A provider error may quote the request. Show one line to the operator only.
  (let* ((secrets (cons (cons "API key" (ss-api-key ss)) (secrets-read (ss-dir ss))))
         (detail (if (and (string? err) (<= (string-length err) 4096))
                     (tree-one-line (terminal-label (secrets-redact err secrets)) 200)
                     "HTTP 400")))
    (string-append "transcript.json edit reverted. Retrying. " detail)))

;; A fork must not depend on access to another session. Copy only output
;; referenced by the selected history, not secrets or unrelated branches.
(define (fork-outputs! from to history)
  (let ((mark "$COLLAR_SESSION/output-"))
    (let loop ((start 0))
      (let ((i (str-index-of history mark start)))
        (when i
          (let* ((a (+ i (string-length mark))) (b (+ a 64)))
            (when (<= b (string-length history))
              (let* ((hash (substring history a b)) (name (string-append "output-" hash))
                     (dest (make-pathname to name)))
                (when (and (not (any (lambda (c) (not (hex-digit-val c))) (string->list hash)))
                           (not (file-exists? dest)))
                  (let ((body (read-request-file (make-pathname from name) *handoff-max-bytes*)))
                    (when (and body (equal? hash (sha256-hex body)))
                      (write-file-atomic! dest body #o600))))))
            (loop a)))))))

;; Fork an existing session directory into a fresh session in the current directory.
;; Original session directory is left untouched.
(define (session-fork-from-dir! cfg orig-dir interactive?)
  (and (session-dir? orig-dir)
       (let* ((meta (or (session-read-meta orig-dir) (session-fallback-meta orig-dir)))
              (tpath (make-pathname orig-dir "transcript.json"))
              (raw-t (or (read-file-string tpath) "{\"items\":[]}\n"))
              (new-dir (session-alloc-dir! (sessions-root) "s-"))
              (new-id (pathname-strip-directory new-dir))
              (orig-id (let ((id (meta-str meta "id")))
                         (if (> (string-length id) 0) id (pathname-strip-directory orig-dir))))
              (tree-name (if (file-exists? (make-pathname orig-dir "tree.jsonl")) "tree.jsonl" "tree.json"))
              (raw-tree (read-file-string (make-pathname orig-dir tree-name)))
              (new-meta
               `(("id" . ,new-id)
                 ("name" . ,(meta-str meta "name"))
                 ("named" . ,(eq? (json-alist-ref meta "named" #f) #t))
                 ("cwd" . ,(current-directory))
                 ("forkedFrom" . ,orig-id)
                 ("provider" . ,(meta-str meta "provider"))
                 ("model" . ,(meta-str meta "model"))
                 ("proto" . ,(meta-str meta "proto"))
                 ("created" . ,(now-epoch))
                 ("updated" . ,(now-epoch))
                 ("turns" . ,(meta-int meta "turns" 0))
                 ("context" . ,(meta-int meta "context" 0))
                 ("in" . ,(meta-int meta "in" 0))
                 ("cached" . ,(meta-int meta "cached" 0))
                 ("out" . ,(meta-int meta "out" 0))
                 ("usd" . ,(let ((v (json-alist-ref meta "usd" 0.0))) (if (number? v) v 0.0)))
                 ("baseUrl" . ,(meta-str meta "baseUrl")))))
         (fork-outputs! orig-dir new-dir raw-t)
         (when raw-tree (fork-outputs! orig-dir new-dir raw-tree))
         (write-file-atomic! (make-pathname new-dir "transcript.json") raw-t #o600)
         (when raw-tree
           (write-file-atomic! (make-pathname new-dir tree-name) raw-tree #o600))
         (write-file-atomic! (make-pathname new-dir "meta.json")
                             (string-append (json->string new-meta) "\n") #o600)
         (session-load! cfg new-dir interactive?))))

;; Fork the active session from `target-id` (0 = empty root) into a brand-new standalone session.
;; Keeps the original session untouched.
(define (session-fork-at-node! cfg ss target-id interactive?)
  (session-tree-sync! ss)
  (let* ((nodes (ss-tree-nodes ss))
         (target (and (> target-id 0) (tree-node-find nodes target-id)))
         (chain (if (= target-id 0) '() (and target (tree-chain nodes target-id #f))))
         (items (if (= target-id 0) (vector) (and target (tree-reconstruct-items nodes target-id)))))
    (and chain items
         (let* ((adapted
                 (if (and target
                          (> (vector-length items) 0)
                          (not (eq? (proto-schema-family (tn-proto target))
                                    (proto-schema-family (ss-proto ss)))))
                     (transcript-convert (ss-proto ss) items)
                     items))
                (new-dir (session-alloc-dir! (sessions-root) "s-"))
                (new-id (pathname-strip-directory new-dir))

                (new-meta
                 `(("id" . ,new-id)
                   ("name" . ,(ss-name ss))
                   ("named" . ,(ss-named? ss))
                   ("cwd" . ,(current-directory))
                   ("forkedFrom" . ,(session-id ss))
                   ("provider" . ,(or (ss-provider ss) ""))
                   ("model" . ,(or (ss-model ss) ""))
                   ("proto" . ,(symbol->string (ss-proto ss)))
                   ("created" . ,(now-epoch))
                   ("updated" . ,(now-epoch))
                   ("turns" . ,(ss-turn-count ss))
                   ("context" . 0)
                   ("in" . 0)
                   ("cached" . 0)
                   ("out" . 0)
                   ("usd" . 0.0)
                   ("baseUrl" . ,(or (ss-base-url-given ss) "")))))
           (write-file-atomic! (make-pathname new-dir "transcript.json")
                               (string-append (json->pretty-string `(("items" . ,adapted))) "\n") #o600)
           (let ((log (tree-log-string chain target-id (not (= target-id (ss-tree-head ss))))))
             (fork-outputs! (ss-dir ss) new-dir log)
             (write-file-atomic! (make-pathname new-dir "tree.jsonl") log #o600))
           (write-file-atomic! (make-pathname new-dir "meta.json")
                               (string-append (json->string new-meta) "\n") #o600)
           (let ((new (session-load! cfg new-dir interactive?)))
             (when new (ss-converted?-set! new (not (eq? adapted items))))
             new)))))

(define (age-string secs)
  (cond ((< secs 60) (string-append (number->string (max 0 secs)) "s"))
        ((< secs 3600) (string-append (number->string (quotient secs 60)) "m"))
        ((< secs 86400) (string-append (number->string (quotient secs 3600)) "h"))
        (else (string-append (number->string (quotient secs 86400)) "d"))))

(define *name-request-limit* 4096)

(define (session-name-line text)
  (let* ((trimmed (str-trim text))
         (end (str-index-of trimmed "\n")))
    (truncate-to-width (str-trim (terminal-label (if end (substring trimmed 0 end) trimmed))) 60 "")))

;; Leave a name for the parent session to take up before the next model request.
(define (name-main args)
  (let* ((session (nonempty-env "COLLAR_SESSION"))
         (words (if (and (pair? args) (string=? (car args) "--")) (cdr args) args))
         (name (session-name-line (str-join words " "))))
    (define (fail status msg)
      (fprintf (current-error-port) "collar: name: ~A\n" msg)
      status)
    (cond
      ((string=? name "") (fail 2 "usage: collar name <words>"))
      ((not session) (fail 2 "not inside a session"))
      ((> (string-length name) *name-request-limit*) (fail 2 "name is too long"))
      ((let ((m (handle-exceptions _ #f (session-read-meta session))))
         (and m (eq? (json-alist-ref m "named" #f) #t)))
       (fail 1 "named with /name; keeping that name"))
      ((handle-exceptions _ #f (write-file-atomic! (make-pathname session "name.req") name #o600) #t) 0)
      (else (fail 1 "could not leave the name")))))

;; h sessions [--json]: one per line, newest first: id, age, turns, name, cwd.
;; Exit 1 when there are none, as grep does.
(define (sessions-main args)
  (let ((all (sessions-list)) (json? (member "--json" args)) (now (now-epoch)))
    (for-each
     (lambda (e)
       (let ((m (cdr e)))
         (display (if json?
                      (json->string m)
                      (str-join (list (meta-str m "id")
                                      (age-string (- now (meta-int m "updated" now)))
                                      (number->string (meta-int m "turns" 0))
                                      (meta-str m "name")
                                      (meta-str m "cwd"))
                                "\t")))
         (newline)))
     all)
    (if (null? all) 1 0)))

;; The IDs of the calls in an item, or of the results in it.
(define (item-call-ids proto it result?)
  (case (proto-schema-family proto)
    ((gemini) (item-call-ids 'anthropic (gemini-view it) result?))
    ((responses)
     (if (equal? (json-alist-ref it "type") (if result? "function_call_output" "function_call"))
         (list (json-alist-ref it "call_id")) '()))
    ((anthropic)
     (map (lambda (b) (json-alist-ref b (if result? "tool_use_id" "id")))
          (blocks-of (json-alist-ref it "content") (if result? "tool_result" "tool_use"))))
    (else
     (if result?
         (if (equal? (json-alist-ref it "role") "tool") (list (json-alist-ref it "tool_call_id")) '())
         (let ((calls (json-alist-ref it "tool_calls")))
           (if (vector? calls) (map (lambda (c) (json-alist-ref c "id")) (vector->list calls)) '()))))))

(define interrupted-result
  "[interrupted: no result was recorded. The command can have run in part or in full.]")

;; If collar stops before a command returns, its call has no result, and providers refuse
;; the transcript. Put a result directly after each such call. IDs can occur again, so go
;; from the end: a result belongs to the nearest call before it.
(define (transcript-answer-calls proto items)
  (let ((results (make-hash-table)))
    (let loop ((i (- (vector-length items) 1)) (out '()))
      (if (< i 0)
          (list->vector out)
          (let* ((it (vector-ref items i))
                 (calls (item-call-ids proto it #f))
                 (open (filter (lambda (id) (not (hash-table-ref/default results id #f))) calls)))
            (for-each (lambda (id) (hash-table-delete! results id)) calls)
            (for-each (lambda (id) (hash-table-set! results id #t)) (item-call-ids proto it #t))
            (loop (- i 1)
                  (cons it (if (null? open)
                               out
                               (append (tool-result-items
                                        proto (map (lambda (id) (cons id interrupted-result)) open) "" it)
                                       out)))))))))

;; An edit can remove the very command that made it. Its result is not in the
;; file yet. Keep that call, but do not guess which half of an older pair to keep.
(define (transcript-check-tools proto items pending)
  (let ((open (make-hash-table)) (restore '()) (problem #f))
    (define (waiting id) (hash-table-ref/default open id #f))
    (define (reject i why)
      (set! problem (format "items[~A]: ~A. Keep or remove each tool call and its result together" i why)))
    (do ((i 0 (+ i 1))) ((or problem (= i (vector-length items))))
      (let ((it (vector-ref items i)))
        (for-each (lambda (id)
                    (cond ((or (not (string? id)) (string=? id "")) (reject i "tool call has no ID"))
                          ((waiting id) (reject i "duplicate tool call"))
                          (else (hash-table-set! open id i))))
                  (item-call-ids proto it #f))
        (for-each (lambda (id)
                    (if (and (string? id) (waiting id))
                        (hash-table-delete! open id)
                        (reject i "tool result has no matching call")))
                  (item-call-ids proto it #t))))
    (when (and pending (not problem))
      (for-each
       (lambda (it)
         (let* ((calls (item-call-ids proto it #f)) (i (any waiting calls)))
           (when (pair? calls)
             (if i
                 (for-each (lambda (id)
                             (if (waiting id) (hash-table-delete! open id)
                                 (reject i "incomplete tool call batch")))
                           calls)
                 (set! restore (cons it restore))))))
       (car pending)))
    (let ((left (hash-table-keys open)))
      (when (and (not problem) (pair? left))
        (reject (waiting (car left)) "tool call has no matching result")))
    (cond (problem problem)
          ((pair? restore) (vec-append-list items (reverse restore)))
          (else items))))

;; Check if the model edited transcript.json during its bash call.
;; Accepts either `{"items": [...]}` or a bare JSON array `[...]`.
;; Returns #f (unchanged), 'adopted (valid edit adopted), or error-string (reverted).
;;
;; prev-items-vec is the transcript as it was before an edit of the model's that no
;; provider has accepted yet, kept complete with what was appended since. It is empty
;; at every other time. A request that is rejected with HTTP 400 goes back to it, once;
;; a rejection with no edit pending is the provider's answer and is reported as that.
(define (session-check-transcript-edit! ss)
  (items-encode! (ss-items-vec ss))
  (let ((raw (and (not (items-file-same? (ss-transcript-path ss) *transcript-head*
                                         (transcript-foot (ss-items-vec ss))))
                  (read-file-string (ss-transcript-path ss)))))
    (if (not raw)
        #f
        (let* ((parsed (json-parse-safe raw))
               (items (if (json-object? parsed) (json-alist-ref parsed "items" #f) parsed))
               (candidate (if (transcript-items-valid? (ss-proto ss) items)
                              (transcript-check-tools (ss-proto ss) items (ss-tree-pending ss))
                              "malformed JSON or invalid native message schema")))
          (if (vector? candidate)
              (let ((before (ss-items-vec ss)) (ends *encoded-ends*))
                (session-ensure-tree! ss)
                (when (= (vector-length (ss-prev-items-vec ss)) 0)
                  (ss-prev-items-vec-set! ss (ss-items-vec ss))
                  (ss-prev-tree-head-set! ss (ss-tree-head ss)))
                (ss-items-vec-set! ss candidate)
                (session-write-transcript! ss)     ; in the form the next check compares with
                (if (ss-tree-pending ss)
                    (ss-edit-report-set! ss (edit-report before ends candidate))
                    (session-tree-push! ss 'edit "transcript edited" #f #f #t candidate))
                'adopted)
              (begin
                (session-write-transcript! ss)
                (string-append "transcript.json edit reverted: " candidate ".")))))))

;;; When a provider refuses the conversation because it no longer fits the model's
;;; window, collar neither summarises it nor cuts it. The transcript is kept as it is, in
;;; a file beside the live one, and the conversation starts over with one message that
;;; says where that file is. What to take from the record, and when, is the model's to
;;; decide with the shell it has; the record is in the form it has been editing all along.
;;; This is the harness acting at a boundary. Below it, the context is the model's to keep.
;;; (After Alexander Yue's "context retrieval": the full record and good tools, in place
;;; of a summary that someone designed.)

;; Is this the refusal of a request because it was too long or too large? HTTP 413 says
;; so by itself. A 400 over the images is one too: whatever is wrong with them, too
;; many, too big, unreadable, starting over takes them out of the request.
(define (oversize-refusal? status text)
  (or (eqv? status 413)
      (and (eqv? status 400)
           (string? text)
           (let ((t (string-downcase text)))
             (let any ((ws '("prompt is too long" "input is too long" "context length" "context_length"
                             "context window" "maximum context" "too many tokens" "input token count"
                             "exceeds the maximum number of tokens" "image")))
               (and (pair? ws)
                    (or (and (str-contains? t (car ws)) #t)
                        (any (cdr ws)))))))))

;; What the new conversation opens with.
(define (start-over-text record messages)
  (string-append
   "[harness] The provider refused the conversation as it stood, too long or too large, so this is a new one. "
   "You are continuing the same session and task. The full record of it so far is " record
   ": " (number->string messages) " messages in the form your transcript has, the latest last. "
   "Retrieve what you need from it as you go."))

;; Keep the transcript as a file and start over from a pointer to it.
;; -> that file, or #f when the conversation is already nothing but such a pointer
(define (session-start-over! ss)
  (let* ((items (ss-items-vec ss))
         (record (make-pathname (ss-dir ss)
                                (string-append "transcript.turn-" (number->string (ss-turn-count ss)) ".json"))))
    (and (> (vector-length items) 1)
         (handle-exceptions _ #f
           (begin
             (write-file-atomic! record (string-append (json->pretty-string `(("items" . ,items))) "\n") #o600)
             #t))
         (begin
           (ss-items-vec-set! ss (vector))
           (ss-prev-items-vec-set! ss (vector))
           (ss-tree-pending-set! ss #f)
           (ss-edit-report-set! ss #f)
           (ss-context-tokens-set! ss 0)
           (session-append-user! ss (start-over-text record (vector-length items)) #f '() #f)
           (session-tree-push! ss 'edit "context full · started over" #f #f #t (ss-items-vec ss))
           record))))

(define (fmt-fixed n decimals)
  (let* ((scale (expt 10 decimals))
         (rounded (inexact->exact (round (* n scale))))
         (whole (quotient rounded scale))
         (frac (abs (remainder rounded scale)))
         (fstr (number->string frac))
         (pad (make-string (max 0 (- decimals (string-length fstr))) #\0)))
    (string-append (number->string whole) "." pad fstr)))

;; Freehand Appendix B status footer:
;; [harness] turn <t> | context <c>[ / <window>] tokens | total in <i> (cached <k>) out <o> | $<d>[ / $<budget>] | <m> min elapsed
(define (session-meter-line ss)
  (let ((elapsed-min (/ (max 0 (- (now-ms) (ss-start-ms ss))) 60000.0))
        (b (ss-budget ss)))
    (string-append
     "[harness] turn " (number->string (ss-turn-count ss))
     " | context " (number->string (ss-context-tokens ss))
     ;; A request that went through shows that the window is at least that big
     (let ((w (ss-window ss))) (if (and w (<= (ss-context-tokens ss) w)) (string-append " / " (number->string w)) ""))
     " tokens"
     " | total in " (number->string (ss-total-in ss))
     " (cached " (number->string (ss-total-cached ss)) ")"
     " out " (number->string (ss-total-out ss))
     " | $" (fmt-fixed (ss-total-cost ss) 4)
     (if (and (number? b) (> b 0)) (string-append " / $" (fmt-fixed b 2)) "")
     " | " (fmt-fixed elapsed-min 1) " min elapsed")))

;; A model can run commands for an hour without a word to the person who waits. After so many
;; replies without text, or so long with at least one, the meter is followed by a line that
;; asks for a word. A reminder starts both counts again, up to a number of reminders.
(define *silence-replies* 8)
(define *silence-ms* 120000)
(define *silence-reminders* 8)

(define (session-heard! ss)
  (ss-heard-set! ss (list (now-ms) 0 0)))

(define (silence-note ss)
  (let* ((now (now-ms)) (heard (ss-heard ss)) (silent (cadr heard)) (sent (caddr heard)))
    (if (and (ss-interactive? ss) (> silent 0) (< sent *silence-reminders*)
             (or (>= silent *silence-replies*) (>= (- now (car heard)) *silence-ms*)))
        (begin
          (ss-heard-set! ss (list now 0 (+ sent 1)))
          (string-append "\n[harness] The user has not heard from you in a while. "
                         "With your next command, say in a sentence or two what you found and what is left. "
                         "If you repeat yourself or do not get closer, ask the user."))
        "")))

;;; Native transcript append helpers per protocol

(define (vec-append-list vec lst)
  (list->vector (append (vector->list vec) lst)))

;; images: ((media-type . base64) ...), carried in the provider's own form.
(define (user-item proto text images)
  (let* ((responses? (memq proto '(openai-responses codex)))
         (content (cond ((or (eq? proto 'gemini) (pair? images)) (user-content-with-images proto text images))
                        (responses? (vector `(("type" . "input_text") ("text" . ,text))))
                        (else text)))
         (item `(("role" . "user") (,(if (eq? proto 'gemini) "parts" "content") . ,content))))
    (if responses? (cons '("type" . "message") item) item)))

;; Said once, after the prompt that follows a move in /tree.
(define moved-text
  "[harness] The conversation was moved to another point in its history. Files on disk were not changed with it, so they can differ from what the conversation shows.")

;; Said once after the conversation went from one API's form to another's.
(define converted-text
  "[harness] The conversation was converted from the form of another model's API. Messages, inline images, commands and output were converted. Reasoning was not.")

;; The text of a user message without what the harness said in it.
(define (without-harness-notes text)
  (let ((note (find (lambda (n) (str-suffix? n text)) (list moved-text converted-text))))
    (if note
        (let ((before (substring text 0 (- (string-length text) (string-length note)))))
          (without-harness-notes (if (str-suffix? "\n\n" before)
                                     (substring before 0 (- (string-length before) 2))
                                     before)))
        text)))

;; A session is named after the first thing you ask. A command you ran yourself is not that.
(define (session-append-user! ss text #!optional (names? #t) (images '()) (record-tree? #t) (vcs-tree #f) (remote? #f))
  (session-ensure-tree! ss)
  (session-heard! ss)
  (when (and names? (string=? (ss-name ss) ""))
    (let ((ls (str-split-lines (str-trim text))))
      (when (pair? ls) (ss-name-set! ss (truncate-to-width (car ls) 60 "")))))
  (let* ((note (lambda (said? t) (if (and record-tree? said?) (string-append "\n\n" t) "")))
         (sent (string-append text (note (ss-moved? ss) moved-text) (note (ss-converted? ss) converted-text)))
         (item (user-item (ss-proto ss) sent images)))
    (when (> (vector-length (ss-prev-items-vec ss)) 0)
      (ss-prev-items-vec-set! ss (vec-append-list (ss-prev-items-vec ss) (list item))))
    (ss-items-vec-set! ss (vec-append-list (ss-items-vec ss) (list item)))
    (session-write-transcript! ss)
    (when record-tree?
      (ss-moved?-set! ss #f)
      (ss-converted?-set! ss #f)
      (session-tree-push! ss 'user (tree-one-line (if remote? (string-append "rpc · " text) text) 160)
                          (and (not remote?) text) #f #f (vector item) vcs-tree))))

;; thinking-blocks: what the provider's own form has beside text and commands, to go back as it
;; came. A model that does not get its reasoning back makes the same plan again after each command.
(define (assistant-items proto text thinking-blocks tool-calls)
  (case proto
    ((gemini)
     (let ((parts (if (pair? thinking-blocks) thinking-blocks
                      (append (if (string=? text "") '() (list `(("text" . ,text))))
                              (map (lambda (tc)
                                     `(("functionCall" . (("id" . ,(vector-ref tc 0)) ("name" . ,(vector-ref tc 1))
                                                          ("args" . ,(vector-ref tc 2)))))) tool-calls)))))
       (list `(("role" . "model") ("parts" . ,(list->vector parts))))))
    ((anthropic claude-code)
     (let ((blocks
            (append
             (if (list? thinking-blocks) thinking-blocks '())
             (if (> (string-length text) 0)
                 (list `(("type" . "text") ("text" . ,text)))
                 '())
             (map (lambda (tc)
                    `(("type" . "tool_use")
                      ("id" . ,(vector-ref tc 0))
                      ("name" . ,(vector-ref tc 1))
                      ("input" . ,(vector-ref tc 2))))
                  tool-calls))))
       (list `(("role" . "assistant")
               ("content" . ,(if (null? blocks) "" (list->vector blocks)))))))
    ((openai-responses codex)
     (append
      thinking-blocks
      (if (and (> (string-length text) 0)
               (not (any (lambda (b) (equal? (json-alist-ref b "type" #f) "message")) thinking-blocks)))
          (list `(("type" . "message") ("role" . "assistant")
                  ("content" . ,(vector `(("type" . "output_text") ("text" . ,text))))))
          '())
      (map (lambda (tc)
             `(("type" . "function_call")
               ("call_id" . ,(vector-ref tc 0))
               ("name" . ,(vector-ref tc 1))
               ("arguments" . ,(let ((r (vector-ref tc 3)))
                                 (if (> (string-length r) 0) r "{}")))
               ,@(if (eq? proto 'codex)
                     `(("namespace" . ,*codex-tool-namespace*))
                     '())))
           tool-calls)))
    (else
     ;; openai-chat
     (list
      (append
       `(("role" . "assistant")
         ("content" . ,(if (> (string-length text) 0) text 'null)))
       thinking-blocks
       (if (pair? tool-calls)
           `(("tool_calls"
              . ,(list->vector
                  (map (lambda (tc)
                         `(("id" . ,(vector-ref tc 0))
                           ("type" . "function")
                           ("function" . (("name" . ,(vector-ref tc 1))
                                          ("arguments" . ,(let ((r (vector-ref tc 3)))
                                                            (if (> (string-length r) 0) r "{}")))))))
                       tool-calls))))
           '()))))))

(define (session-append-assistant! ss text thinking tool-calls #!optional (thinking-blocks '()))
  (ss-prev-items-vec-set! ss (vector))      ; an answer came: the provider took the transcript as it is
  (if (string=? (str-trim text) "")
      (let ((heard (ss-heard ss))) (ss-heard-set! ss (list (car heard) (+ (cadr heard) 1) (caddr heard))))
      (session-heard! ss))
  (let ((new-items (assistant-items (ss-proto ss) text thinking-blocks tool-calls)))
    (ss-items-vec-set! ss (vec-append-list (ss-items-vec ss) new-items))
    (session-write-transcript! ss)
    (if (pair? tool-calls)
        (let ((cmds (map (lambda (tc) (tree-args-cmd (vector-ref tc 2))) tool-calls)))
          (ss-tree-pending-set! ss (cons new-items cmds))
          (ss-edit-report-set! ss #f))
        (begin
          (ss-tree-pending-set! ss #f)
          (ss-edit-report-set! ss #f)
          (session-tree-push! ss 'assistant (tree-one-line text 160) #f #f #f (list->vector new-items))))))

;; Only the last result carries the warning, job reports and meter.
(define (tool-result-items proto results tail #!optional assistant)
  (let ((family (proto-schema-family proto))
        (calls (let loop ((fs (gemini-functions assistant "functionCall")) (i 0))
                 (if (null? fs) '()
                     (cons (cons (gemini-id (car fs) i) (car fs)) (loop (cdr fs) (+ i 1)))))))
    (let loop ((rs results) (acc '()))
      (if (null? rs)
          (case family
            ((gemini) (list `(("role" . "user") ("parts" . ,(list->vector (reverse acc))))))
            ((anthropic) (list `(("role" . "user") ("content" . ,(list->vector (reverse acc))))))
            (else (reverse acc)))
          (let* ((id (caar rs)) (body (cdar rs))
                 (text (if (null? (cdr rs)) (string-append body tail) body))
                 (item (case family
                         ((gemini) (gemini-result (cdr (assoc id calls)) text))
                         ((anthropic) `(("type" . "tool_result") ("tool_use_id" . ,id) ("content" . ,text)))
                         ((responses) `(("type" . "function_call_output") ("call_id" . ,id) ("output" . ,text)))
                         (else `(("role" . "tool") ("tool_call_id" . ,id) ("content" . ,text))))))
            (loop (cdr rs) (cons item acc)))))))

(define (session-append-tool-results! ss results edit-note #!optional (vcs-tree #f) (wake-note #f))
  (let* ((tail (string-append (if (and (string? wake-note) (> (string-length wake-note) 0))
                                  (string-append "\n\n" wake-note) "")
                              "\n" (session-meter-line ss) (jobs-meter-note (ss-dir ss)) (silence-note ss)))
         (note (cond ((string? edit-note) (string-append "\n[harness warning] " edit-note))
                     ((ss-edit-report ss) (string-append "\n" (ss-edit-report ss)))
                     (else "")))
         (pend (ss-tree-pending ss))
         (assistant (and pend (pair? (car pend)) (caar pend)))
         (new-items (tool-result-items (ss-proto ss) results (string-append note tail) assistant)))
    ;; The model sees this copy only if we retry after HTTP 400.
    (when (> (vector-length (ss-prev-items-vec ss)) 0)
      (let ((retry (string-append "\n[harness warning] The provider rejected the transcript.json edit (HTTP 400). The edit was reverted." tail)))
        (ss-prev-items-vec-set! ss (vec-append-list (ss-prev-items-vec ss) (tool-result-items (ss-proto ss) results retry assistant)))))
    (ss-items-vec-set! ss (vec-append-list (ss-items-vec ss) new-items))
    (session-write-transcript! ss)
    (let* ((asst-items (if pend (car pend) '()))
           (cmds (if pend (cdr pend) '()))
           (edited? (ss-edit-report ss))
           (err? (and (any (lambda (r) (tool-result-error? (cdr r))) results) #t)))
      (ss-tree-pending-set! ss #f)
      (ss-edit-report-set! ss #f)
      (if edited?
          (session-tree-push! ss 'tool (tree-format-cmds cmds) #f err? #t (ss-items-vec ss) vcs-tree)
          (session-tree-push! ss 'tool (tree-format-cmds cmds) #f err? #f
                              (list->vector (append asst-items new-items)) vcs-tree)))))

;; A side request can finish after a model switch. Bill the model that ran it,
;; without advancing the conversation or replacing its context size.
(define (session-record-usage! ss res #!optional side)
  (let* ((model (if side (cadr side) (ss-model ss)))
         (usage-vec (cdr (assoc 'usage res)))
         (ok? (cdr (assoc 'ok? res)))
         (in-t (vector-ref usage-vec 0))
         (ca-t (vector-ref usage-vec 1))
         (out-t (vector-ref usage-vec 2))
         (cost (usage-cost model usage-vec)))
    (when (or ok? (> (+ in-t out-t) 0))
      (unless side
        (ss-turn-count-set! ss (+ (ss-turn-count ss) 1))
        (ss-window-set! ss (me-known-ctx (ss-model-entry ss)))
        (when (> in-t 0) (ss-context-tokens-set! ss (+ in-t out-t))))
      (ss-total-in-set! ss (+ (ss-total-in ss) in-t))
      (ss-total-cached-set! ss (+ (ss-total-cached ss) ca-t))
      (ss-total-out-set! ss (+ (ss-total-out ss) out-t))
      (ss-total-cost-set! ss (+ (ss-total-cost ss) cost))
      (session-log-event! (ss-dir ss) "request"
                          `(("provider" . ,(if side (car side) (ss-provider ss)))
                            ("model" . ,model)
                            ("thinking" . ,(or (if side (caddr side) (ss-thinking ss)) 'null))
                            ("in" . ,in-t) ("cached" . ,ca-t) ("out" . ,out-t)
                            ("cost" . ,cost)
                            ("ok" . ,(if ok? #t #f))))
      (when (or side (not ok?)) (session-write-meta! ss)))))

;; Fold any child `collar -p` costs logged into $COLLAR_SESSION/child-costs.log.
(define (session-ingest-child-costs! ss)
  (let ((cpath (make-pathname (ss-dir ss) "child-costs.log")))
    (when (file-exists? cpath)
      (let ((raw (handle-exceptions _ #f (read-file-string cpath))))
        (handle-exceptions _ #f (delete-file cpath))
        (when raw
          (let ((extra (let loop ((ls (str-split-lines raw)) (acc 0.0))
                         (if (null? ls)
                             acc
                             (let ((n (string->number (str-trim (car ls)))))
                               (loop (cdr ls)
                                     (if (and (number? n) (> n 0)) (+ acc n) acc)))))))
            (when (> extra 0.0)
              (ss-total-cost-set! ss (+ (ss-total-cost ss) extra))
              (session-write-meta! ss))))))))

;; Only the input of the last model call is cached. Do not send the new
;; assistant item or anything the command has written to the transcript.
(define-record-type prompt-cache
  (make-prompt-cache request tokens read-cost remaining since stream)
  prompt-cache?
  (request cache-request)
  (tokens cache-tokens)
  (read-cost cache-read-cost)
  (remaining cache-remaining cache-remaining-set!)
  (since cache-since cache-since-set!)
  (stream cache-stream cache-stream-set!))

(define (session-cache-arm! ss cfg res)
  (when (and (positive? (cfg-keepalive-s cfg)) (eq? (ss-proto ss) 'anthropic)
             (equal? (prov-endpoint-url 'anthropic (ss-base-url ss)) "https://api.anthropic.com/v1/messages")
             (sexp-ref res 'cache-ms))
    (let* ((req (sexp-ref res 'request))
           (usage (sexp-ref res 'usage))
           (in (vector-ref usage 0))
           (tokens (+ (vector-ref usage 1) (sexp-ref res 'written)))
           (rates (model-rates (ss-model ss) in)))
      (when (and rates (< 0 tokens (+ in 1)) (< 0 (caddr rates) (cadr rates))
                 (not (equal? (json-alist-ref (json-alist-ref req "thinking") "type") "enabled")))
        (let ((write (cadr rates)) (read (caddr rates)))
          (ss-cache-set! ss
            (make-prompt-cache
             (cons '("max_tokens" . 0) (filter (lambda (p) (not (member (car p) '("stream" "max_tokens")))) req))
             tokens (+ (* read tokens) (* write (- in tokens)))
             (* tokens (- write read)) (sexp-ref res 'cache-ms) #f)))))))

(define (session-cache-stop! ss)
  (let ((cache (ss-cache ss)))
    (when cache
      (prov-abort! (cache-stream cache))
      (ss-cache-set! ss #f))))

;; Called by both shell wait loops. A failed refresh must not stop a command.
(define (session-cache-tick! ss cfg now)
  (let ((cache (ss-cache ss)))
    (when cache
      (handle-exceptions _ (session-cache-stop! ss)
        (let ((ps (cache-stream cache)) (age (- now (cache-since cache))))
          (cond
            (ps
             (when (prov-pump! ps)
               (let* ((res (prov-stream-result ps)) (usage (sexp-ref res 'usage)))
                 (session-record-usage! ss res (list (ss-provider ss) (ss-model ss) (ss-thinking ss)))
                 (if (and (sexp-ref res 'ok?) (>= (ps-cached-tok ps) (cache-tokens cache))
                          (zero? (ps-written ps)) (zero? (ps-out-tok ps)))
                     (begin
                       (cache-remaining-set! cache (- (cache-remaining cache) (usage-cost (ss-model ss) usage)))
                       (cache-stream-set! cache #f))
                     (session-cache-stop! ss)))))
            ((>= age (* 1000 (cfg-keepalive-s cfg)))
             (session-ingest-child-costs! ss)
             (let ((cost (cache-read-cost cache)))
               (if (or (>= age 300000) (zero? (cfg-keepalive-s cfg))
                       (>= cost (cache-remaining cache))
                       (and (ss-budget ss) (> (+ (ss-total-cost ss) cost) (ss-budget ss))))
                   (session-cache-stop! ss)
                   (begin
                     (cache-since-set! cache now)
                     (cache-stream-set! cache
                       (prov-start-stream! 'anthropic (ss-base-url ss) (ss-api-key ss)
                                           (cache-request cache) (ss-dir ss)
                                           extra-headers: (ss-extra-headers ss) idle-s: 30))))))))))))

;; A name you gave with /name stays, even if a request was already pending.
(define (session-ingest-name! ss)
  (let ((path (make-pathname (ss-dir ss) "name.req")))
    (when (file-exists? path)
      (let* ((raw (and (not (ss-named? ss)) (read-request-file path *name-request-limit*)))
             (name (and raw (session-name-line raw))))
        (handle-exceptions _ #f (delete-file path))
        (when (and name (not (string=? name "")))
          (ss-name-set! ss name)
          (session-write-meta! ss))))))

;; What every command of a session sees. The directory of this binary leads PATH, so
;; `collar bg` and the other commands use this binary.
;; Strips collar's own API keys from child shells, sets non-interactive editor/pager
;; defaults (children have no controlling TTY), injects session secrets (from
;; `collar secret`), and wires SUDO_ASKPASS / SSH_ASKPASS in interactive sessions.
;; wake? is for the model's shell in the fullscreen interface: there COLLAR_WAKE=1 makes each
;; `collar bg` job wake the session when it ends. Every other shell has it unset.
(define (session-child-env ss #!optional (cfg #f) (wake? #f))
  (let* ((self (self-exe-path))
         (api-vars (if cfg
                       (cfg-api-env-names cfg)
                       '("ANTHROPIC_API_KEY" "GEMINI_API_KEY" "OPENAI_API_KEY" "OPENROUTER_API_KEY" "COLLAR_API_KEY")))
         (unsets (map (lambda (v) (cons v #f)) api-vars))
         (askpass-env (if (ss-interactive? ss)
                          (let ((ap (ensure-askpass-wrapper! (ss-dir ss))))
                            `(("SUDO_ASKPASS" . ,ap)
                              ("SSH_ASKPASS" . ,ap)
                              ("SSH_ASKPASS_REQUIRE" . "force")))
                          '()))
         (cost-path (make-pathname (ss-dir ss) "child-costs.log"))
         (memory-env (if (memory-disabled?)
                         '()
                         `(("COLLAR_MEMORY" . ,(collar-memory-path))))))
    (append
     unsets
     (secrets-read (ss-dir ss))
     askpass-env
     memory-env
     `(("EDITOR"              . "false")
       ("VISUAL"              . "false")
       ("GIT_EDITOR"          . "false")
       ("JJ_EDITOR"           . "false")
       ("PAGER"               . "cat")
       ("GIT_TERMINAL_PROMPT" . "0")
       ("COLLAR_SESSION"      . ,(ss-dir ss))
       ("COLLAR_UI"           . ,(if (ss-interactive? ss) "1" "0"))
       ("COLLAR_WAKE"         . ,(and wake? "1"))
       ("COLLAR_TRANSCRIPT"   . ,(ss-transcript-path ss))
       ("COLLAR_SHELL"        . ,(ss-shell-name ss))
       ("COLLAR_PROVIDER"     . ,(ss-provider ss))
       ("COLLAR_MODEL"        . ,(ss-model ss))
       ("COLLAR_BASE_URL"     . ,(ss-base-url ss))
       ("COLLAR_JOBS"         . ,(jobs-dir))
       ("COLLAR_COST_FILE"    . ,cost-path)
       ("COLLAR_BIN"          . ,self)
       ("PATH"                . ,(string-append (or (pathname-directory self) ".") ":"
                                                (or (get-environment-variable "PATH") "")))))))

;;; ---------------------------------------------------------------------------
;;; Headless (-p / --print) Freehand agent loop
;;; ---------------------------------------------------------------------------

;; --json: one object per line, so `collar -p ... --json | jq` works.
(define (emit-json! alist)
  (display (json->string alist))
  (newline)
  (flush-output))

(define (agent-report-child-cost! usd)
  (let ((cfile (nonempty-env "COLLAR_COST_FILE")))
    (when (and cfile (number? usd) (> usd 0.0))
      (handle-exceptions _ #f
        (let ((p (open-output-file cfile #:append)))
          (display (fmt-fixed usd 6) p)
          (newline p)
          (close-output-port p))))))

(define (agent-scrub-headless-result cfg ss text)
  (let* ((own (egress-scan-own text (cfg-own-secrets cfg)))
         (t1 (if (pair? own) (egress-redact text own) text)))
    (if (and (not (local-url? (ss-base-url ss)))
             (string=? (cfg-egress-gate cfg) "redact"))
        (let ((pats (egress-scan-patterns t1)))
          (if (pair? pats) (egress-redact t1 pats) t1))
        t1)))

(define (agent-run-headless! cfg prompt)
  (let* ((ephemeral? (and (cfg-ephemeral? cfg) (not (cfg-session-dir cfg)) (not (cfg-resume cfg))))
         (asked (cfg-thinking cfg))
         (dir (and (cfg-resume cfg) (session-find (cfg-resume cfg))))
         (ss (cond ((and dir (session-load! cfg dir #f)))
                   ((string? (cfg-resume cfg))
                    (fprintf (current-error-port) "collar: no session matches ~a\n" (cfg-resume cfg))
                    (exit 1))
                   (else (session-create! cfg #f)))))
    (define (run stop)
      (define (check-stop! #!optional sj)
        (let ((sig (sys-term-signal)))
          (when sig
            (shell-job-abort! sj)
            (when (cfg-json? cfg)
              (emit-json! `(("type" . "error") ("message" . "interrupted") ("signal" . ,sig))))
            (fprintf (current-error-port) "collar: interrupted by signal ~a\n" sig)
            (stop (+ 128 sig)))))
      (when (and asked (not (equal? asked (ss-thinking ss))))
        (fprintf (current-error-port) "collar: ~a has no thinking level ~a; it has: ~a\n"
                 (ss-model ss) asked
                 (str-join (model-thinking-levels (ss-provider ss) (ss-model ss)) " "))
        (stop 2))
      (begin
        (model-used! (ss-provider ss) (ss-model ss))
        (session-append-user! ss prompt)
        (let turn-loop ((reverted-once? #f))
          (check-stop!)
          (session-ingest-child-costs! ss)
          (session-ingest-name! ss)
          (if (session-over-budget? ss)
              (let ((msg (string-append "budget exceeded ($" (fmt-fixed (ss-total-cost ss) 4)
                                        " / $" (fmt-fixed (ss-budget ss) 2) ")")))
                (when (cfg-json? cfg)
                  (emit-json! `(("type" . "error") ("message" . ,msg))))
                (fprintf (current-error-port) "collar: ~A\n" msg)
                1)
              (let* ((sys-prompt (build-system-prompt (ss-shell-name ss)
                                                      (ss-proto ss) (session-prompt-files! ss cfg)
                                                      (cfg-no-tools? cfg)))
                     (req (prov-build-request (ss-proto ss) (ss-model ss) sys-prompt
                                              (ss-items-vec ss) (ss-shell-name ss)
                                              provider: (ss-provider ss)
                                              thinking: (ss-thinking ss)
                                              session-id: (session-id ss)
                                              default-timeout-s: (cfg-default-timeout-s cfg)
                                              no-tools?: (cfg-no-tools? cfg)))
                     (state (make-retries 0 0 0 0))
                     (res (let send ()
                            (let ((r (prov-run-sync! cfg (ss-proto ss) (ss-base-url ss)
                                                     (ss-api-key ss) req (ss-dir ss)
                                                     extra-headers: (ss-extra-headers ss))))
                              (check-stop!)
                              (session-record-usage! ss r)
                              (cond
                                ((session-retry! ss cfg state r)
                                 => (lambda (retry)
                                      (fprintf (current-error-port) "collar: ~A\n" (cdr retry))
                                      (let ((due (+ (now-ms) (car retry))))
                                        (let nap ()
                                          (check-stop!)
                                          (when (< (now-ms) due) (sleep-ms 100) (nap))))
                                      (send)))
                                (else r))))))
                (cond
                  ;; HTTP 400 after transcript edit: revert automatically & retry once (Appendix B)
                  ((and (not (cdr (assoc 'ok? res)))
                        (= (cdr (assoc 'status res)) 400)
                        (not reverted-once?)
                        (> (vector-length (ss-prev-items-vec ss)) 0))
                   (fprintf (current-error-port) "collar: ~A\n" (session-rollback-transcript! ss (cdr (assoc 'error res))))
                   (turn-loop #t))
                  ;; refused as too long: the conversation is kept as a file and starts over from a pointer to it
                  ((and (not (cdr (assoc 'ok? res)))
                        (oversize-refusal? (cdr (assoc 'status res)) (cdr (assoc 'error res)))
                        (session-start-over! ss))
                   => (lambda (record)
                        (fprintf (current-error-port)
                                 "collar: the provider refused the conversation as it stood, too long or too large; it is kept in ~A\n" record)
                        (turn-loop reverted-once?)))
                  ((and (not (cdr (assoc 'ok? res)))
                        (thinking-refusal? (cdr (assoc 'status res)) (cdr (assoc 'error res)))
                        (session-drop-thinking! ss))
                   => (lambda (note)
                        (fprintf (current-error-port) "collar: ~A\n" note)
                        (turn-loop reverted-once?)))
                  ((not (cdr (assoc 'ok? res)))
                   (when (cfg-json? cfg)
                     (emit-json! `(("type" . "error") ("message" . ,(format "~A" (cdr (assoc 'error res)))))))
                   (fprintf (current-error-port) "collar: ~A\n" (cdr (assoc 'error res)))
                   1)
                  (else
                   (let ((text (cdr (assoc 'text res)))
                         (thinking (cdr (assoc 'thinking res)))
                         (tcs (if (cfg-no-tools? cfg) '() (cdr (assoc 'tool-calls res))))
                         (tblocks (let ((p (assoc 'thinking-blocks res))) (if p (cdr p) '()))))
                     (session-append-assistant! ss text thinking tcs tblocks)
                     (when (cfg-json? cfg)
                       (when (and (string? thinking) (> (string-length thinking) 0))
                         (emit-json! `(("type" . "thinking") ("text" . ,thinking))))
                       (when (and (pair? tcs) (string? text) (> (string-length text) 0))
                         (emit-json! `(("type" . "text") ("text" . ,text)))))
                     (if (pair? tcs)
                         ;; Execute each shell tool call sequentially
                         (let* ((_ (session-cache-arm! ss cfg res))
                                (env (session-child-env ss cfg))
                                (sandbox (session-sandbox-spec cfg ss))
                                (results
                                 (map (lambda (tc)
                                        (let* ((cid (vector-ref tc 0))
                                               (args (vector-ref tc 2))
                                               (cmd (tool-call-command args))
                                               (to (tool-call-timeout args (cfg-default-timeout-s cfg))))
                                          (check-stop!)
                                          (ss-cmd-seq-set! ss (+ (ss-cmd-seq ss) 1))
                                          (let ((sj (shell-job-start! cid (ss-shell-name ss) cmd to env sandbox))
                                                (fds (make-s32vector 1 0))
                                                (evs (make-s32vector 1 POLLIN))
                                                (revs (make-s32vector 1 0)))
                                            (let wait-loop ()
                                              (check-stop! sj)
                                              (if (shell-job-pump! sj)
                                                  (let* ((r0 (shell-job-format-result sj (ss-dir ss) (ss-cmd-seq ss)))
                                                         (r (agent-scrub-headless-result cfg ss r0)))
                                                    (when (cfg-json? cfg)
                                                      (emit-json! `(("type" . "sh") ("command" . ,cmd) ("timeout_s" . ,to)
                                                                    ("exit" . ,(or (sj-exit-code sj) -1)) ("result" . ,r))))
                                                    (cons cid r))
                                                  (begin
                                                    (session-cache-tick! ss cfg (now-ms))
                                                    (if (>= (sj-fd sj) 0)
                                                        (begin
                                                          (s32vector-set! fds 0 (sj-fd sj))
                                                          (sys-poll fds evs revs 1 100))
                                                        (sys-poll fds evs revs 0 50))
                                                    (wait-loop)))))))
                                      tcs))
                                (_ (session-cache-stop! ss))
                                (edit-status (session-check-transcript-edit! ss)))
                           (session-append-tool-results! ss results (and (string? edit-status) edit-status))
                           (turn-loop #f))
                         ;; No tool call: the run is over.
                         (begin
                           (if (cfg-json? cfg)
                               (emit-json! `(("type" . "done") ("text" . ,text) ("turns" . ,(ss-turn-count ss))
                                             ("context" . ,(ss-context-tokens ss)) ("in" . ,(ss-total-in ss))
                                             ("cached" . ,(ss-total-cached ss)) ("out" . ,(ss-total-out ss))
                                             ("usd" . ,(ss-total-cost ss)) ("session" . ,(ss-dir ss))))
                               (when (> (string-length text) 0)
                                 (display text)
                                 (unless (str-suffix? "\n" text) (newline))))
                           0))))))))))
    (dynamic-wind
      sys-install-term-flag!
      (lambda () (call-with-current-continuation run))
      (lambda ()
        (session-cache-stop! ss)
        (agent-report-child-cost! (ss-total-cost ss))
        (when (and ephemeral? (directory-exists? (ss-dir ss)))
          (handle-exceptions _ #f (delete-directory (ss-dir ss) #t)))))))
