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

(define *shell-max-result-bytes* 51200)    ;; 50 KiB retained inline in tool result
(define *shell-max-mem-bytes*    2097152)  ;; 2 MiB hard memory cap while streaming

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
        (list exe "--no-config-file" "-c" command)
        (list exe "-c" command))))

(define-record-type shell-job
  (make-shell-job call-id command timeout-s pid fd start-ms deadline-ms
                  chunks total-bytes exit-code timed-out? done?)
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
  (done?          sj-done?          sj-done?-set!))

(define (shell-job-start! call-id shell-name command timeout-s env-alist #!optional (sandbox-spec #f))
  (let* ((clamped-s (max 1 (min 86400 (if (and (integer? timeout-s) (> timeout-s 0)) timeout-s 120))))
         (now (now-ms))
         (argv (shell-command-argv shell-name command))
         (proc (proc-spawn argv env-alist #t #f sandbox-spec)))
    (if (not proc)
        (make-shell-job call-id command clamped-s -1 -1 now now
                        (list (string-append "collar: failed to exec " shell-name))
                        0 127 #f #t)
        (make-shell-job call-id command clamped-s
                        (vector-ref proc 0) (vector-ref proc 1)
                        now (+ now (* clamped-s 1000))
                        '() 0 #f #f #f))))

(define (shell-job-output-string sj)
  (apply string-append (reverse (sj-chunks sj))))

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
                 (let ((new-total (+ (sj-total-bytes sj) (string-length chunk))))
                   (sj-total-bytes-set! sj new-total)
                   (sj-chunks-set! sj (cons chunk (if (<= new-total *shell-max-mem-bytes*)
                                                      (sj-chunks sj)
                                                      (take (sj-chunks sj) 8)))))
                 (loop))))))
        ;; Reap child if exited
        (let ((code (if (> (sj-pid sj) 0) (proc-wait-nb (sj-pid sj)) 127)))
          (when (and code (< (sj-fd sj) 0))
            (sj-exit-code-set! sj code)
            (sj-done?-set! sj #t))
          (when (and code (>= (sj-fd sj) 0) (sj-timed-out? sj))
            (fd-close! (sj-fd sj))
            (sj-fd-set! sj -1)
            (sj-exit-code-set! sj code)
            (sj-done?-set! sj #t))
          (sj-done? sj)))))

(define (shell-job-abort! sj)
  (when (and sj (not (sj-done? sj)))
    (when (> (sj-pid sj) 0)
      (proc-kill-group! (sj-pid sj) SIGTERM)
      (proc-kill-group! (sj-pid sj) SIGKILL)
      (proc-wait-nb (sj-pid sj)))
    (when (>= (sj-fd sj) 0)
      (fd-close! (sj-fd sj))
      (sj-fd-set! sj -1))
    (sj-exit-code-set! sj 130)
    (sj-done?-set! sj #t)))

;; Save the retained output in $COLLAR_SESSION/logs/ if it exceeds the inline limit.
;; What the model gets never holds a secret of the session: see secret.scm.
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
                     (tail (substring raw (- len *shell-max-result-bytes*))))
                (mkdir-p-mode! logs-dir #o700)
                (write-file-atomic! log-path raw #o600)
                (string-append "[output truncated to last 50KB of "
                               (number->string (sj-total-bytes sj))
                               " bytes; log: " log-path "]\n" tail))))
         (status-line
          (if (sj-timed-out? sj)
              (string-append "\n[timed out after " (number->string (sj-timeout-s sj)) "s; exit " (number->string code) "]")
              (string-append "\n[exit " (number->string code) "]"))))
    (string-append body status-line)))

;;; ---------------------------------------------------------------------------
;;; Mutable native transcript.json + resource meter (Freehand Appendix B)
;;; ---------------------------------------------------------------------------

(define-record-type session-state
  (make-session-state dir transcript-path proto model provider base-url api-key
                      extra-headers thinking
                      shell-name start-ms turn-count items-vec last-hash prev-items-vec
                      context-tokens total-in total-cached total-out total-cost
                      cmd-seq interactive? name named? created budget)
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
  (last-hash       ss-last-hash       ss-last-hash-set!)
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
  (budget          ss-budget          ss-budget-set!))

(define (session-over-budget? ss)
  (let ((b (ss-budget ss)))
    (and (number? b) (> b 0) (>= (ss-total-cost ss) b))))

(define (session-sandbox-spec cfg ss)
  (let ((mode (cond
                ((equal? (cfg-leash cfg) "vault-shield") 1)
                ((equal? (cfg-leash cfg) "workspace")    2)
                (else 0))))
    (and (> mode 0)
         (vector mode (current-directory) (ss-dir ss) (jobs-dir)))))

;; Estimate USD cost from model family (list prices per 1M tokens).
(define (estimate-cost-usd model in-tok cached-tok out-tok)
  (let* ((m (string-downcase model))
         (uncached (max 0 (- in-tok cached-tok)))
         (rates
          (cond
            ((str-contains? m "opus")   '(15.0  1.5   75.0))
            ((str-contains? m "haiku")  '(0.8   0.08  4.0))
            ((str-contains? m "sonnet") '(3.0   0.3   15.0))
            ((str-contains? m "gpt-5")  '(1.25  0.125 10.0))
            ((str-contains? m "gpt-6")  '(2.5   0.25  15.0))
            ((str-contains? m "gemini") '(1.25  0.31  10.0))
            (else                       '(3.0   0.3   15.0)))))
    (+ (* (/ uncached 1000000.0) (car rates))
       (* (/ cached-tok 1000000.0) (cadr rates))
       (* (/ out-tok 1000000.0) (caddr rates)))))

(define (proto-schema-family proto)
  (case proto
    ((anthropic claude-code)  'anthropic)
    ((openai-responses codex) 'responses)
    (else                     'chat)))

;; Extract plain (cons role text) summaries when switching wire protocol mid-session.
(define (extract-portable-messages items-vec)
  (let ((n (vector-length items-vec)))
    (let loop ((i 0) (acc '()))
      (if (= i n)
          (reverse acc)
          (let ((it (vector-ref items-vec i)))
            (if (not (json-object? it))
                (loop (+ i 1) acc)
                (let ((role (json-alist-ref it "role" #f))
                      (content (json-alist-ref it "content" #f)))
                  (cond
                    ((and (string? role) (or (string=? role "user") (string=? role "assistant")) (string? content))
                     (if (> (string-length (str-trim content)) 0)
                         (loop (+ i 1) (cons (cons role content) acc))
                         (loop (+ i 1) acc)))
                    ((and (string? role) (or (string=? role "user") (string=? role "assistant")) (vector? content))
                     (let ((txt (str-join
                                 (filter-map (lambda (b)
                                               (and (json-object? b)
                                                    (let ((t (json-alist-ref b "text" #f)))
                                                      (and (string? t) (> (string-length (str-trim t)) 0) t))))
                                             (vector->list content))
                                 "\n")))
                       (if (> (string-length txt) 0)
                           (loop (+ i 1) (cons (cons role txt) acc))
                           (loop (+ i 1) acc))))
                    (else (loop (+ i 1) acc))))))))))

(define (build-portable-items new-proto pairs)
  (list->vector
   (map (lambda (p)
          (let ((role (car p)) (txt (cdr p)))
            (case new-proto
              ((openai-responses codex)
               `(("type" . "message") ("role" . ,role)
                 ("content" . ,(vector `(("type" . ,(if (string=? role "user") "input_text" "output_text"))
                                         ("text" . ,txt))))))
              (else
               `(("role" . ,role) ("content" . ,txt))))))
        pairs)))

;; A prompt or /name can start several sessions in the same second after /clear.
(define (session-create! cfg interactive?)
  (receive (proto base-url model api-key provider extra-hdrs) (cfg-resolve-endpoint cfg)
    (let* ((root (if (and (cfg-ephemeral? cfg) (not (cfg-session-dir cfg)))
                     (or (get-environment-variable "TMPDIR") "/tmp")
                     (sessions-root)))
           (sdir (or (cfg-session-dir cfg)
                     (let ((base (make-pathname root
                                  (string-append (if (cfg-ephemeral? cfg) "collar-eph-" "s-")
                                                 (number->string (now-epoch)) "-"
                                                 (number->string (sys-getpid))))))
                       (mkdir-p-mode! root #o700)
                       (let claim ((dir base) (n 1))
                         (cond ((mkdir-new! dir) dir)
                               ((file-exists? dir) (claim (string-append base "-" (number->string n)) (+ n 1)))
                               (else (error "Cannot create the session directory" dir)))))))
           (tpath (make-pathname sdir "transcript.json")))
      (when (cfg-session-dir cfg) (mkdir-p-mode! sdir #o700))
      (make-session-state sdir tpath proto model provider base-url api-key
                          extra-hdrs (or (cfg-thinking cfg) "off")
                          (cfg-shell cfg) (now-ms) 0 (vector) #f (vector)
                          0 0 0 0 0.0
                          0 interactive? "" #f (now-epoch) (cfg-budget cfg)))))

;; Strip provider/model-bound thinking signatures when changing model or provider mid-session.
(define (strip-anthropic-thinking-blocks items-vec)
  (list->vector
   (map (lambda (it)
          (if (and (json-object? it)
                   (equal? (json-alist-ref it "role" #f) "assistant")
                   (vector? (json-alist-ref it "content" #f)))
              (let ((blocks (filter (lambda (b)
                                      (not (and (json-object? b)
                                                (member (json-alist-ref b "type" "")
                                                        '("thinking" "redacted_thinking")))))
                                    (vector->list (json-alist-ref it "content" #())))))
                (cons (cons "content" (list->vector blocks))
                      (filter (lambda (p) (not (string=? (car p) "content"))) it)))
              it))
        (vector->list items-vec))))

;; Refresh session endpoint/auth/thinking from cfg (e.g. after /models, /thinking, or Codex refresh).
(define (session-refresh-endpoint! ss cfg)
  (let ((old-proto (ss-proto ss))
        (old-model (ss-model ss)))
    (receive (proto base-url model api-key provider extra-hdrs) (cfg-resolve-endpoint cfg)
      (ss-proto-set! ss proto)
      (ss-base-url-set! ss base-url)
      (ss-model-set! ss model)
      (ss-api-key-set! ss api-key)
      (ss-provider-set! ss provider)
      (ss-extra-headers-set! ss extra-hdrs)
      (ss-thinking-set! ss (or (cfg-thinking cfg) "off"))
      (cond
        ((and (not (eq? (proto-schema-family old-proto) (proto-schema-family proto)))
              (> (vector-length (ss-items-vec ss)) 0))
         (let ((portable (extract-portable-messages (ss-items-vec ss))))
           (ss-prev-items-vec-set! ss (vector))      ; a copy in the old form is nothing to go back to
           (ss-items-vec-set! ss (build-portable-items proto portable))
           (session-write-transcript! ss)))
        ((and (eq? (proto-schema-family proto) 'anthropic)
              (or (not (eq? old-proto proto)) (not (equal? old-model model)))
              (> (vector-length (ss-items-vec ss)) 0))
         (ss-items-vec-set! ss (strip-anthropic-thinking-blocks (ss-items-vec ss)))
         (session-write-transcript! ss))))))

;; Validate native transcript items array for the active provider.
(define (transcript-items-valid? proto items)
  (and (vector? items)
       (let ((n (vector-length items)))
         (let loop ((i 0))
           (or (= i n)
               (let ((it (vector-ref items i)))
                 (and (json-object? it)
                      (case proto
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

;; Write transcript.json atomically and record its hash.
(define (session-write-transcript! ss)
  (let* ((doc `(("items" . ,(ss-items-vec ss))))
         (json-str (string-append (json->pretty-string doc) "\n")))
    (write-file-atomic! (ss-transcript-path ss) json-str #o600)
    (ss-last-hash-set! ss (fnv1a-hash json-str))
    (session-write-meta! ss)))

;;; ---------------------------------------------------------------------------
;;; Sessions are directories. transcript.json is the memory; meta.json is small
;;; and flat so that ls, jq and `collar sessions` can answer "which one was that".
;;; ---------------------------------------------------------------------------

(define (sessions-root) (make-pathname (collar-state-dir) "sessions"))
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
       `(("id" . ,(session-id ss)) ("name" . ,(ss-name ss)) ("named" . ,(ss-named? ss))
         ("cwd" . ,(current-directory))
         ("provider" . ,(or (ss-provider ss) "")) ("model" . ,(or (ss-model ss) ""))
         ("proto" . ,(symbol->string (ss-proto ss)))
         ("created" . ,(ss-created ss)) ("updated" . ,(now-epoch)) ("turns" . ,(ss-turn-count ss))
         ("context" . ,(ss-context-tokens ss)) ("in" . ,(ss-total-in ss)) ("cached" . ,(ss-total-cached ss))
         ("out" . ,(ss-total-out ss)) ("usd" . ,(ss-total-cost ss))))
      "\n")
     #o600)))

(define (session-read-meta dir)
  (let* ((raw (read-file-string (make-pathname dir "meta.json")))
         (m (and raw (json-parse-safe raw))))
    (and (json-object? m) m)))

;; -> list of (dir . meta), newest first.
(define (sessions-list)
  (let ((root (sessions-root)))
    (if (not (directory-exists? root))
        '()
        (sort (filter-map (lambda (d)
                            (let* ((dir (make-pathname root d)) (m (session-read-meta dir)))
                              (and m (cons dir m))))
                          (directory root))
              (lambda (a b) (> (meta-int (cdr a) "updated" 0) (meta-int (cdr b) "updated" 0)))))))

;; which: #t is the latest session of this directory (else the latest anywhere);
;; a string is an id, the tail of an id, a name, or an absolute --session directory.
(define (session-find which)
  (let ((all (sessions-list)) (cwd (current-directory)))
    (cond
      ((and (string? which) (absolute-pathname? which) (file-exists? (make-pathname which "meta.json"))) which)
      ((null? all) #f)
      ((string? which)
       (let ((hit (find (lambda (e)
                          (let ((id (meta-str (cdr e) "id")) (nm (meta-str (cdr e) "name")))
                            (or (string=? id which) (string=? nm which) (str-suffix? which id))))
                        all)))
         (and hit (car hit))))
      (else
       (car (or (find (lambda (e) (string=? (meta-str (cdr e) "cwd") cwd)) all) (car all)))))))

;; Open a stored session against today's configuration. If the wire format changed
;; since (another provider), the transcript is converted the way a model switch does it.
(define (session-load! cfg dir interactive?)
  (let* ((meta (session-read-meta dir))
         (tpath (make-pathname dir "transcript.json"))
         (raw (read-file-string tpath))
         (parsed (and raw (json-parse-safe raw)))
         (items (cond ((vector? parsed) parsed)
                      ((and (json-object? parsed) (vector? (json-alist-ref parsed "items" #f)))
                       (json-alist-ref parsed "items" #f))
                      (else #f))))
    (and meta items
         (receive (proto base-url model api-key provider extra-hdrs) (cfg-resolve-endpoint cfg)
           (let* ((stored (meta-str meta "proto"))
                  (old-proto (if (string=? stored "") proto (string->symbol stored)))
                  (ss (make-session-state dir tpath old-proto model provider base-url api-key
                                          extra-hdrs (or (cfg-thinking cfg) "off")
                                          (cfg-shell cfg) (now-ms) (meta-int meta "turns" 0) items #f (vector)
                                          0 0 0 0 0.0
                                          0 interactive? (meta-str meta "name") (eq? (json-alist-ref meta "named" #f) #t)
                                          (meta-int meta "created" (now-epoch)) (cfg-budget cfg))))
             (ss-context-tokens-set! ss (meta-int meta "context" 0))
             (ss-total-in-set! ss (meta-int meta "in" 0))
             (ss-total-cached-set! ss (meta-int meta "cached" 0))
             (ss-total-out-set! ss (meta-int meta "out" 0))
             (ss-total-cost-set! ss (let ((v (json-alist-ref meta "usd" 0.0))) (if (number? v) (exact->inexact v) 0.0)))
             (session-refresh-endpoint! ss cfg)
             (session-write-transcript! ss)
             ss)))))

(define (age-string secs)
  (cond ((< secs 60) (string-append (number->string (max 0 secs)) "s"))
        ((< secs 3600) (string-append (number->string (quotient secs 60)) "m"))
        ((< secs 86400) (string-append (number->string (quotient secs 3600)) "h"))
        (else (string-append (number->string (quotient secs 86400)) "d"))))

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

;; Check if the model edited transcript.json during its bash call.
;; Accepts either `{"items": [...]}` or a bare JSON array `[...]`.
;; Returns #f (unchanged), 'adopted (valid edit adopted), or error-string (reverted).
;;
;; prev-items-vec is the transcript as it was before an edit of the model's that no
;; provider has accepted yet, kept complete with what was appended since. It is empty
;; at every other time. A request that is rejected with HTTP 400 goes back to it, once;
;; a rejection with no edit pending is the provider's answer and is reported as that.
(define (session-check-transcript-edit! ss)
  (let* ((raw (read-file-string (ss-transcript-path ss)))
         (hash (and raw (fnv1a-hash raw))))
    (if (or (not raw) (equal? hash (ss-last-hash ss)))
        #f
        (let* ((parsed (json-parse-safe raw))
               (candidate (if (json-object? parsed) (json-alist-ref parsed "items" #f) parsed)))
          (if (transcript-items-valid? (ss-proto ss) candidate)
              (begin
                (when (= (vector-length (ss-prev-items-vec ss)) 0)
                  (ss-prev-items-vec-set! ss (ss-items-vec ss)))
                (ss-items-vec-set! ss candidate)
                (ss-last-hash-set! ss hash)
                'adopted)
              (begin
                (session-write-transcript! ss)
                "transcript.json edit rejected (malformed JSON or invalid native message schema); reverted to previous valid transcript."))))))

;;; When a provider refuses the conversation because it no longer fits the model's
;;; window, collar neither summarises it nor cuts it. The transcript is kept as it is, in
;;; a file beside the live one, and the conversation starts over with one message that
;;; says where that file is. What to take from the record, and when, is the model's to
;;; decide with the shell it has; the record is in the form it has been editing all along.
;;; This is the harness acting at a boundary. Below it, the context is the model's to keep.
;;; (After Alexander Yue's "context retrieval": the full record and good tools, in place
;;; of a summary that someone designed.)

;; Is this the refusal of a request because it was too long?
(define (too-long-refusal? status text)
  (and (memv status '(400 413))
       (string? text)
       (let ((t (string-downcase text)))
         (let any ((ws '("prompt is too long" "input is too long" "context length" "context_length"
                         "context window" "maximum context" "too many tokens" "input token count"
                         "exceeds the maximum number of tokens")))
           (and (pair? ws)
                (or (and (str-contains? t (car ws)) #t)
                    (any (cdr ws))))))))

;; What the new conversation opens with.
(define (start-over-text record messages)
  (string-append
   "[harness] The conversation no longer fit your context window, so this is a new one. "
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
           (ss-context-tokens-set! ss 0)
           (session-append-user! ss (start-over-text record (vector-length items)) #f)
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
;; [harness] turn <t> | context <c> tokens | total in <i> (cached <k>) out <o> | $<d>[ / $<budget>] | <m> min elapsed
(define (session-meter-line ss)
  (let ((elapsed-min (/ (max 0 (- (now-ms) (ss-start-ms ss))) 60000.0))
        (b (ss-budget ss)))
    (string-append
     "[harness] turn " (number->string (ss-turn-count ss))
     " | context " (number->string (ss-context-tokens ss)) " tokens"
     " | total in " (number->string (ss-total-in ss))
     " (cached " (number->string (ss-total-cached ss)) ")"
     " out " (number->string (ss-total-out ss))
     " | $" (fmt-fixed (ss-total-cost ss) 4)
     (if (and (number? b) (> b 0)) (string-append " / $" (fmt-fixed b 2)) "")
     " | " (fmt-fixed elapsed-min 1) " min elapsed")))

;;; Native transcript append helpers per protocol

(define (vec-append-list vec lst)
  (list->vector (append (vector->list vec) lst)))

;; A session is named after the first thing you ask. A command you ran yourself is not that.
;; images: ((media-type . base64) ...), carried in the provider's own form.
(define (session-append-user! ss text #!optional (names? #t) (images '()))
  (when (and names? (string=? (ss-name ss) ""))
    (let ((ls (str-split-lines (str-trim text))))
      (when (pair? ls) (ss-name-set! ss (truncate-to-width (car ls) 60 "")))))
  (let ((item
         (case (ss-proto ss)
           ((anthropic claude-code)
            `(("role" . "user")
              ("content" . ,(if (null? images) text (user-content-with-images (ss-proto ss) text images)))))
           ((openai-responses codex)
            `(("type" . "message") ("role" . "user")
              ("content" . ,(if (null? images)
                                (vector `(("type" . "input_text") ("text" . ,text)))
                                (user-content-with-images (ss-proto ss) text images)))))
           (else
            `(("role" . "user")
              ("content" . ,(if (null? images) text (user-content-with-images (ss-proto ss) text images))))))))
    (when (> (vector-length (ss-prev-items-vec ss)) 0)
      (ss-prev-items-vec-set! ss (vec-append-list (ss-prev-items-vec ss) (list item))))
    (ss-items-vec-set! ss (vec-append-list (ss-items-vec ss) (list item)))
    (session-write-transcript! ss)))

(define (session-append-assistant! ss text thinking tool-calls #!optional (thinking-blocks '()))
  (ss-prev-items-vec-set! ss (vector))      ; an answer came: the provider took the transcript as it is
  (let ((new-items
         (case (ss-proto ss)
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
             (if (> (string-length text) 0)
                 (list `(("type" . "message") ("role" . "assistant")
                         ("content" . ,(vector `(("type" . "output_text") ("text" . ,text))))))
                 '())
             (map (lambda (tc)
                    `(("type" . "function_call")
                      ("call_id" . ,(vector-ref tc 0))
                      ("name" . ,(vector-ref tc 1))
                      ("arguments" . ,(let ((r (vector-ref tc 3)))
                                        (if (> (string-length r) 0) r "{}")))))
                  tool-calls)))
           (else
            ;; openai-chat
            (list
             (append
              `(("role" . "assistant")
                ("content" . ,(if (> (string-length text) 0) text 'null)))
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
                  '())))))))
    (ss-items-vec-set! ss (vec-append-list (ss-items-vec ss) new-items))
    (session-write-transcript! ss)))

;; Append tool results + per-turn [harness] meter line. The line also says how many of
;; the session's background jobs run and which have ended since it last said so.
;; results: list of (cons call-id result-string)
(define (session-append-tool-results! ss results edit-note)
  (let* ((meter (string-append (session-meter-line ss) (jobs-meter-note (ss-dir ss))))
         (note (if (string? edit-note) (string-append "\n[harness warning] " edit-note) ""))
         (last-idx (- (length results) 1))
         (new-items
          (case (ss-proto ss)
            ((anthropic claude-code)
             (list
              `(("role" . "user")
                ("content"
                 . ,(list->vector
                     (let loop ((rs results) (i 0) (acc '()))
                       (if (null? rs)
                           (reverse acc)
                           (let* ((cid (caar rs))
                                  (body (cdar rs))
                                  (full (if (= i last-idx)
                                            (string-append body note "\n" meter)
                                            body)))
                             (loop (cdr rs) (+ i 1)
                                   (cons `(("type" . "tool_result")
                                           ("tool_use_id" . ,cid)
                                           ("content" . ,full))
                                         acc))))))))))
            ((openai-responses codex)
             (let loop ((rs results) (i 0) (acc '()))
               (if (null? rs)
                   (reverse acc)
                   (let* ((cid (caar rs))
                          (body (cdar rs))
                          (full (if (= i last-idx)
                                    (string-append body note "\n" meter)
                                    body)))
                     (loop (cdr rs) (+ i 1)
                           (cons `(("type" . "function_call_output")
                                   ("call_id" . ,cid)
                                   ("output" . ,full))
                                 acc))))))
            (else
             ;; openai-chat
             (let loop ((rs results) (i 0) (acc '()))
               (if (null? rs)
                   (reverse acc)
                   (let* ((cid (caar rs))
                          (body (cdar rs))
                          (full (if (= i last-idx)
                                    (string-append body note "\n" meter)
                                    body)))
                     (loop (cdr rs) (+ i 1)
                           (cons `(("role" . "tool")
                                   ("tool_call_id" . ,cid)
                                   ("content" . ,full))
                                 acc)))))))))
    ;; While an edit is pending, the copy from before it gets the results too.
    (when (> (vector-length (ss-prev-items-vec ss)) 0)
      (ss-prev-items-vec-set! ss (vec-append-list (ss-prev-items-vec ss) new-items)))
    (ss-items-vec-set! ss (vec-append-list (ss-items-vec ss) new-items))
    (session-write-transcript! ss)))

(define (session-record-usage! ss res)
  (let* ((usage-vec (cdr (assoc 'usage res)))
         (ok? (cdr (assoc 'ok? res)))
         (in-t (vector-ref usage-vec 0))
         (ca-t (vector-ref usage-vec 1))
         (out-t (vector-ref usage-vec 2))
         (cost (estimate-cost-usd (ss-model ss) in-t ca-t out-t)))
    (when (or ok? (> (+ in-t out-t) 0))
      (ss-turn-count-set! ss (+ (ss-turn-count ss) 1))
      (when (> in-t 0) (ss-context-tokens-set! ss (+ in-t out-t)))
      (ss-total-in-set! ss (+ (ss-total-in ss) in-t))
      (ss-total-cached-set! ss (+ (ss-total-cached ss) ca-t))
      (ss-total-out-set! ss (+ (ss-total-out ss) out-t))
      (ss-total-cost-set! ss (+ (ss-total-cost ss) cost))
      ;; A failed completion can cost tokens without adding a transcript item.
      (unless ok? (session-write-meta! ss)))))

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

;; What every command of a session sees. The directory of this binary leads PATH, so
;; `collar bg` and the other commands use this binary.
;; Strips collar's own API keys from child shells, injects session secrets (from
;; `collar secret`), and wires SUDO_ASKPASS / SSH_ASKPASS in interactive sessions.
(define (session-child-env ss #!optional (cfg #f))
  (let* ((self (self-exe-path))
         (api-vars (if cfg
                       (cfg-api-env-names cfg)
                       '("ANTHROPIC_API_KEY" "OPENAI_API_KEY" "OPENROUTER_API_KEY" "COLLAR_API_KEY")))
         (unsets (map (lambda (v) (cons v #f)) api-vars))
         (askpass-env (if (ss-interactive? ss)
                          (let ((ap (ensure-askpass-wrapper! (ss-dir ss))))
                            `(("SUDO_ASKPASS" . ,ap)
                              ("SSH_ASKPASS" . ,ap)
                              ("SSH_ASKPASS_REQUIRE" . "force")))
                          '()))
         (cost-path (make-pathname (ss-dir ss) "child-costs.log")))
    (append
     unsets
     (secrets-read (ss-dir ss))
     askpass-env
     `(("COLLAR_SESSION"    . ,(ss-dir ss))
       ("COLLAR_UI"         . ,(if (ss-interactive? ss) "1" "0"))
       ("COLLAR_TRANSCRIPT" . ,(ss-transcript-path ss))
       ("COLLAR_SHELL"      . ,(ss-shell-name ss))
       ("COLLAR_PROVIDER"   . ,(ss-provider ss))
       ("COLLAR_MODEL"      . ,(ss-model ss))
       ("COLLAR_BASE_URL"   . ,(ss-base-url ss))
       ("COLLAR_JOBS"       . ,(jobs-dir))
       ("COLLAR_COST_FILE"  . ,cost-path)
       ("COLLAR_BIN"        . ,self)
       ("PATH"              . ,(string-append (or (pathname-directory self) ".") ":"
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
         (ss (if (cfg-resume cfg)
                 (let ((dir (session-find (if (string? (cfg-resume cfg)) (cfg-resume cfg) #t))))
                   (or (and dir (session-load! cfg dir #f))
                       (begin (fprintf (current-error-port) "collar: no session to continue\n") (exit 1))))
                 (session-create! cfg #f))))
    (dynamic-wind
      (lambda () #f)
      (lambda ()
        (model-used! (ss-provider ss) (ss-model ss))
        (session-append-user! ss prompt)
        (let turn-loop ((reverted-once? #f))
          (session-ingest-child-costs! ss)
          (if (session-over-budget? ss)
              (let ((msg (string-append "budget exceeded ($" (fmt-fixed (ss-total-cost ss) 4)
                                        " / $" (fmt-fixed (ss-budget ss) 2) ")")))
                (when (cfg-json? cfg)
                  (emit-json! `(("type" . "error") ("message" . ,msg))))
                (fprintf (current-error-port) "collar: ~A\n" msg)
                1)
              (let* ((sys-prompt (build-system-prompt (ss-shell-name ss) (ss-transcript-path ss)
                                                      (ss-proto ss) (cfg-no-tools? cfg)))
                     (req (prov-build-request (ss-proto ss) (ss-model ss) sys-prompt
                                              (ss-items-vec ss) (ss-shell-name ss)
                                              provider: (ss-provider ss)
                                              thinking: (ss-thinking ss)
                                              session-id: (session-id ss)
                                              no-tools?: (cfg-no-tools? cfg)))
                     (res (prov-run-sync! (ss-proto ss) (ss-base-url ss)
                                          (ss-api-key ss) req (ss-dir ss)
                                          extra-headers: (ss-extra-headers ss))))
                (session-record-usage! ss res)
                (cond
                  ;; HTTP 400 after transcript edit: revert automatically & retry once (Appendix B)
                  ((and (not (cdr (assoc 'ok? res)))
                        (= (cdr (assoc 'status res)) 400)
                        (not reverted-once?)
                        (> (vector-length (ss-prev-items-vec ss)) 0))
                   (ss-items-vec-set! ss (ss-prev-items-vec ss))
                   (session-write-transcript! ss)
                   (turn-loop #t))
                  ;; refused as too long: the conversation is kept as a file and starts over from a pointer to it
                  ((and (not (cdr (assoc 'ok? res)))
                        (too-long-refusal? (cdr (assoc 'status res)) (cdr (assoc 'error res)))
                        (session-start-over! ss))
                   => (lambda (record)
                        (fprintf (current-error-port)
                                 "collar: the context was full; the conversation so far is kept in ~A\n" record)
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
                         (let* ((env (session-child-env ss cfg))
                                (sandbox (session-sandbox-spec cfg ss))
                                (results
                                 (map (lambda (tc)
                                        (let* ((cid (vector-ref tc 0))
                                               (args (vector-ref tc 2))
                                               (cmd (or (json-alist-ref args "command" #f) ""))
                                               (to (json-alist-ref args "timeout_s" (cfg-default-timeout-s cfg))))
                                          (ss-cmd-seq-set! ss (+ (ss-cmd-seq ss) 1))
                                          (let ((sj (shell-job-start! cid (ss-shell-name ss) cmd to env sandbox))
                                                (fds (make-s32vector 1 0))
                                                (evs (make-s32vector 1 POLLIN))
                                                (revs (make-s32vector 1 0)))
                                            (let wait-loop ()
                                              (if (shell-job-pump! sj)
                                                  (let* ((r0 (shell-job-format-result sj (ss-dir ss) (ss-cmd-seq ss)))
                                                         (r (agent-scrub-headless-result cfg ss r0)))
                                                    (when (cfg-json? cfg)
                                                      (emit-json! `(("type" . "sh") ("command" . ,cmd) ("timeout_s" . ,to)
                                                                    ("exit" . ,(or (sj-exit-code sj) -1)) ("result" . ,r))))
                                                    (cons cid r))
                                                  (begin
                                                    (if (>= (sj-fd sj) 0)
                                                        (begin
                                                          (s32vector-set! fds 0 (sj-fd sj))
                                                          (sys-poll fds evs revs 1 100))
                                                        (sys-poll fds evs revs 0 50))
                                                    (wait-loop)))))))
                                      tcs))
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
                           0)))))))))
      (lambda ()
        (agent-report-child-cost! (ss-total-cost ss))
        (when (and ephemeral? (directory-exists? (ss-dir ss)))
          (handle-exceptions _ #f (delete-directory (ss-dir ss) #t)))))))
