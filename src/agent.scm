;;;; agent.scm — Freehand core: singular shell tool, mutable native transcript.json,
;;;; resource meter + RLM meter.json rollup, and observe-reason-act state machine.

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
                  chunks total-bytes truncated-mem? exit-code timed-out?
                  killed-sigterm? done?)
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
  (truncated-mem? sj-truncated-mem? sj-truncated-mem?-set!)
  (exit-code      sj-exit-code      sj-exit-code-set!)
  (timed-out?     sj-timed-out?     sj-timed-out?-set!)
  (killed-sigterm? sj-killed-sigterm? sj-killed-sigterm?-set!)
  (done?          sj-done?          sj-done?-set!))

(define (shell-job-start! call-id shell-name command timeout-s env-alist)
  (let* ((clamped-s (max 1 (min 86400 (if (and (integer? timeout-s) (> timeout-s 0)) timeout-s 120))))
         (now (now-ms))
         (argv (shell-command-argv shell-name command))
         (proc (proc-spawn argv env-alist #t #f)))
    (if (not proc)
        (make-shell-job call-id command clamped-s -1 -1 now now
                        (list (string-append "collar: failed to exec " shell-name))
                        0 #f 127 #f #f #t)
        (make-shell-job call-id command clamped-s
                        (vector-ref proc 0) (vector-ref proc 1)
                        now (+ now (* clamped-s 1000))
                        '() 0 #f #f #f #f #f))))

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
            (proc-kill-group! (sj-pid sj) SIGTERM)
            (sj-killed-sigterm?-set! sj #t)))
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
                   (if (<= new-total *shell-max-mem-bytes*)
                       (sj-chunks-set! sj (cons chunk (sj-chunks sj)))
                       (begin
                         ;; Keep only tail chunks bounded in memory
                         (sj-truncated-mem?-set! sj #t)
                         (sj-chunks-set! sj (cons chunk (take (sj-chunks sj) (min 8 (length (sj-chunks sj)))))))))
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

;; Format completed shell output for the model, tail-truncating cleanly if >50KB
;; and persisting full output to $COLLAR_SESSION/logs/ when truncated.
;; What the model gets never holds a secret of the session: see secret.scm.
(define (shell-job-format-result sj session-dir cmd-seq)
  (let* ((raw (secrets-redact (shell-job-output-string sj) (secrets-read session-dir)))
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
                               " bytes; full log: " log-path "]\n" tail))))
         (status-line
          (if (sj-timed-out? sj)
              (string-append "\n[timed out after " (number->string (sj-timeout-s sj)) "s; exit " (number->string code) "]")
              (string-append "\n[exit " (number->string code) "]"))))
    (string-append body status-line)))

;;; ---------------------------------------------------------------------------
;;; Mutable native transcript.json + resource meter (Freehand Appendix B)
;;; ---------------------------------------------------------------------------

(define-record-type session-state
  (make-session-state dir transcript-path meter-path proto model provider base-url api-key
                      extra-headers thinking
                      shell-name start-ms turn-count items-vec last-hash last-mtime
                      prev-items-vec
                      context-tokens total-in total-cached total-out total-cost
                      rlm-seen-in rlm-seen-out rlm-seen-cost
                      cmd-seq interactive? name created)
  session-state?
  (dir             ss-dir)
  (transcript-path ss-transcript-path)
  (meter-path      ss-meter-path)
  (proto           ss-proto           ss-proto-set!)
  (model           ss-model           ss-model-set!)
  (provider        ss-provider        ss-provider-set!)
  (base-url        ss-base-url        ss-base-url-set!)
  (api-key         ss-api-key         ss-api-key-set!)
  (extra-headers   ss-extra-headers   ss-extra-headers-set!)
  (thinking        ss-thinking        ss-thinking-set!)
  (shell-name      ss-shell-name      ss-shell-name-set!)
  (start-ms        ss-start-ms)
  (turn-count      ss-turn-count      ss-turn-count-set!)
  (items-vec       ss-items-vec       ss-items-vec-set!)
  (last-hash       ss-last-hash       ss-last-hash-set!)
  (last-mtime      ss-last-mtime      ss-last-mtime-set!)
  (prev-items-vec  ss-prev-items-vec  ss-prev-items-vec-set!)
  (context-tokens  ss-context-tokens  ss-context-tokens-set!)
  (total-in        ss-total-in        ss-total-in-set!)
  (total-cached    ss-total-cached    ss-total-cached-set!)
  (total-out       ss-total-out       ss-total-out-set!)
  (total-cost      ss-total-cost      ss-total-cost-set!)
  (rlm-seen-in     ss-rlm-seen-in     ss-rlm-seen-in-set!)
  (rlm-seen-out    ss-rlm-seen-out    ss-rlm-seen-out-set!)
  (rlm-seen-cost   ss-rlm-seen-cost   ss-rlm-seen-cost-set!)
  (cmd-seq         ss-cmd-seq         ss-cmd-seq-set!)
  (interactive?    ss-interactive?)
  (name            ss-name            ss-name-set!)
  (created         ss-created))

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

(define (estimate-context-window model)
  (model-default-ctx-window model))

(define (proto-schema-family proto)
  (case proto
    ((anthropic claude-code)  'anthropic)
    ((openai-responses codex) 'responses)
    (else                     'chat)))

;; Extract plain (cons role text) summaries when switching wire protocol mid-session.
(define (extract-portable-messages old-proto items-vec)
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

;; Create session lazily (called only when user actually submits first prompt).
(define (session-create! cfg interactive?)
  (receive (proto base-url model api-key provider extra-hdrs) (cfg-resolve-endpoint cfg)
    (let* ((sdir (or (cfg-session-dir cfg)
                     (make-pathname
                      (list (collar-state-dir) "sessions")
                      (string-append "s-" (number->string (now-epoch)) "-" (number->string (sys-getpid))))))
           (tpath (make-pathname sdir "transcript.json"))
           (mpath (make-pathname sdir "meter.json")))
      (mkdir-p-mode! sdir #o700)
      (make-session-state sdir tpath mpath proto model provider base-url api-key
                          extra-hdrs (or (cfg-thinking cfg) "off")
                          (cfg-shell cfg) (now-ms) 0 (vector) #f #f (vector)
                          0 0 0 0 0.0
                          0 0 0.0
                          0 interactive? "" (now-epoch)))))

;; Refresh session endpoint/auth/thinking from cfg (e.g. after /models, /thinking, or Codex refresh).
(define (session-refresh-endpoint! ss cfg)
  (let ((old-proto (ss-proto ss)))
    (receive (proto base-url model api-key provider extra-hdrs) (cfg-resolve-endpoint cfg)
      (ss-proto-set! ss proto)
      (ss-base-url-set! ss base-url)
      (ss-model-set! ss model)
      (ss-api-key-set! ss api-key)
      (ss-provider-set! ss provider)
      (ss-extra-headers-set! ss extra-hdrs)
      (ss-thinking-set! ss (or (cfg-thinking cfg) "off"))
      (when (and (not (eq? (proto-schema-family old-proto) (proto-schema-family proto)))
                 (> (vector-length (ss-items-vec ss)) 0))
        (let ((portable (extract-portable-messages old-proto (ss-items-vec ss))))
          (ss-prev-items-vec-set! ss (vector))      ; a copy in the old form is nothing to go back to
          (ss-items-vec-set! ss (build-portable-items proto portable))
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

;; Write transcript.json atomically and record its hash + mtime.
(define (session-write-transcript! ss)
  (let* ((doc `(("items" . ,(ss-items-vec ss))))
         (json-str (string-append (json->pretty-string doc) "\n")))
    (write-file-atomic! (ss-transcript-path ss) json-str #o600)
    (ss-last-hash-set! ss (fnv1a-hash json-str))
    (ss-last-mtime-set! ss (file-mtime-ms (ss-transcript-path ss)))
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
       `(("id" . ,(session-id ss)) ("name" . ,(ss-name ss)) ("cwd" . ,(current-directory))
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
;; a string is an id, the tail of an id, or a name.
(define (session-find which)
  (let ((all (sessions-list)) (cwd (current-directory)))
    (cond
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
                  (ss (make-session-state dir tpath (make-pathname dir "meter.json") old-proto model provider base-url api-key
                                          extra-hdrs (or (cfg-thinking cfg) "off")
                                          (cfg-shell cfg) (now-ms) (meta-int meta "turns" 0) items #f #f (vector)
                                          0 0 0 0 0.0
                                          0 0 0.0
                                          0 interactive? (meta-str meta "name") (meta-int meta "created" (now-epoch)))))
             (session-sync-rlm-meter! ss)                       ; mark earlier child usage as seen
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
  (let* ((path (ss-transcript-path ss))
         (mtime (file-mtime-ms path)))
    (if (not mtime)
        #f
        (let ((raw (read-file-string path)))
          (if (or (not raw) (equal? (fnv1a-hash raw) (ss-last-hash ss)))
              #f
              (let ((parsed (json-parse-safe raw)))
                (let ((candidate
                       (cond
                         ((vector? parsed) parsed)
                         ((and (json-object? parsed) (vector? (json-alist-ref parsed "items" #f)))
                          (json-alist-ref parsed "items" #f))
                         (else #f))))
                  (if (and candidate (transcript-items-valid? (ss-proto ss) candidate))
                      (begin
                        (when (= (vector-length (ss-prev-items-vec ss)) 0)
                          (ss-prev-items-vec-set! ss (ss-items-vec ss)))
                        (ss-items-vec-set! ss candidate)
                        (ss-last-hash-set! ss (fnv1a-hash raw))
                        (ss-last-mtime-set! ss mtime)
                        'adopted)
                      (begin
                        ;; Malformed edit: revert file immediately and report error
                        (session-write-transcript! ss)
                        "transcript.json edit rejected (malformed JSON or invalid native message schema); reverted to previous valid transcript.")))))))))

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

;; Fold external RLM token/cost usage from $COLLAR_SESSION/meter.json into session totals.
(define (session-sync-rlm-meter! ss)
  (let ((raw (read-file-string (ss-meter-path ss))))
    (when raw
      (let ((obj (json-parse-safe raw)))
        (when (and obj (json-object? obj))
          (let* ((ri (json-alist-ref obj "in" 0))
                 (ro (json-alist-ref obj "out" 0))
                 (rc (json-alist-ref obj "cost" 0.0))
                 (di (max 0 (- (if (number? ri) ri 0) (ss-rlm-seen-in ss))))
                 (do (max 0 (- (if (number? ro) ro 0) (ss-rlm-seen-out ss))))
                 (dc (max 0.0 (- (if (number? rc) rc 0.0) (ss-rlm-seen-cost ss)))))
            (when (or (> di 0) (> do 0) (> dc 0.0))
              (ss-total-in-set! ss (+ (ss-total-in ss) di))
              (ss-total-out-set! ss (+ (ss-total-out ss) do))
              (ss-total-cost-set! ss (+ (ss-total-cost ss) dc))
              (ss-rlm-seen-in-set! ss (+ (ss-rlm-seen-in ss) di))
              (ss-rlm-seen-out-set! ss (+ (ss-rlm-seen-out ss) do))
              (ss-rlm-seen-cost-set! ss (+ (ss-rlm-seen-cost ss) dc)))))))))

(define (fmt-fixed n decimals)
  (let* ((scale (expt 10 decimals))
         (rounded (inexact->exact (round (* n scale))))
         (whole (quotient rounded scale))
         (frac (abs (remainder rounded scale)))
         (fstr (number->string frac))
         (pad (make-string (max 0 (- decimals (string-length fstr))) #\0)))
    (string-append (number->string whole) "." pad fstr)))

;; Freehand Appendix B status footer:
;; [harness] turn <t> | context <c> tokens | total in <i> (cached <k>) out <o> | $<d> | <m> min elapsed
(define (session-meter-line ss)
  (session-sync-rlm-meter! ss)
  (let ((elapsed-min (/ (max 0 (- (now-ms) (ss-start-ms ss))) 60000.0)))
    (string-append
     "[harness] turn " (number->string (ss-turn-count ss))
     " | context " (number->string (ss-context-tokens ss)) " tokens"
     " | total in " (number->string (ss-total-in ss))
     " (cached " (number->string (ss-total-cached ss)) ")"
     " out " (number->string (ss-total-out ss))
     " | $" (fmt-fixed (ss-total-cost ss) 4)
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

(define (session-append-assistant! ss text thinking tool-calls)
  (ss-prev-items-vec-set! ss (vector))      ; an answer came: the provider took the transcript as it is
  (let ((new-items
         (case (ss-proto ss)
           ((anthropic claude-code)
            (let ((blocks
                   (append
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

(define (session-record-usage! ss usage-vec)
  (let* ((in-t (vector-ref usage-vec 0))
         (ca-t (vector-ref usage-vec 1))
         (out-t (vector-ref usage-vec 2))
         (cost (estimate-cost-usd (ss-model ss) in-t ca-t out-t)))
    (ss-turn-count-set! ss (+ (ss-turn-count ss) 1))
    (when (> in-t 0) (ss-context-tokens-set! ss (+ in-t out-t)))
    (ss-total-in-set! ss (+ (ss-total-in ss) in-t))
    (ss-total-cached-set! ss (+ (ss-total-cached ss) ca-t))
    (ss-total-out-set! ss (+ (ss-total-out ss) out-t))
    (ss-total-cost-set! ss (+ (ss-total-cost ss) cost))))

;; What every command of a session sees. The directory of this binary leads PATH, so
;; `collar kb`, `collar bg` and the rest are this collar and not another one.
;; It also holds the session's secrets, each under its own name.
(define (session-child-env ss)
  (let ((self (self-exe-path)))
    (append
     (secrets-read (ss-dir ss))
     `(("COLLAR_SESSION"    . ,(ss-dir ss))
       ("COLLAR_UI"         . ,(if (ss-interactive? ss) "1" "0"))
      ("COLLAR_TRANSCRIPT" . ,(ss-transcript-path ss))
      ("COLLAR_METER"      . ,(ss-meter-path ss))
      ("COLLAR_SHELL"      . ,(ss-shell-name ss))
      ("COLLAR_PROVIDER"   . ,(ss-provider ss))
      ("COLLAR_MODEL"      . ,(ss-model ss))
      ("COLLAR_BASE_URL"   . ,(ss-base-url ss))
      ("COLLAR_JOBS"       . ,(jobs-dir))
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

(define (agent-run-headless! cfg prompt)
  (let ((ss (if (cfg-resume cfg)
                (let ((dir (session-find (if (string? (cfg-resume cfg)) (cfg-resume cfg) #t))))
                  (or (and dir (session-load! cfg dir #f))
                      (begin (fprintf (current-error-port) "collar: no session to continue\n") (exit 1))))
                (session-create! cfg #f))))
    (model-used! (ss-provider ss) (ss-model ss))
    (session-append-user! ss prompt)
    (let turn-loop ((reverted-once? #f))
      (let* ((sys-prompt (build-system-prompt (ss-shell-name ss)
                                              (ss-transcript-path ss)
                                              (ss-proto ss)
                                              #f))
             (req (prov-build-request (ss-proto ss) (ss-model ss) sys-prompt
                                      (ss-items-vec ss) (ss-shell-name ss)
                                      stream?: #t include-tool?: #t
                                      provider: (ss-provider ss)
                                      thinking: (ss-thinking ss)))
             (res (prov-run-sync! (ss-proto ss) (ss-base-url ss)
                                  (ss-api-key ss) req (ss-dir ss)
                                  extra-headers: (ss-extra-headers ss))))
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
                 (tcs (cdr (assoc 'tool-calls res)))
                 (usage (cdr (assoc 'usage res))))
             (session-record-usage! ss usage)
             (session-append-assistant! ss text thinking tcs)
             (when (cfg-json? cfg)
               (when (and (string? thinking) (> (string-length thinking) 0))
                 (emit-json! `(("type" . "thinking") ("text" . ,thinking))))
               (when (and (pair? tcs) (string? text) (> (string-length text) 0))
                 (emit-json! `(("type" . "text") ("text" . ,text)))))
             (if (pair? tcs)
                 ;; Execute each shell tool call sequentially
                 (let* ((env (session-child-env ss))
                        (results
                         (map (lambda (tc)
                                (let* ((cid (vector-ref tc 0))
                                       (args (vector-ref tc 2))
                                       (cmd (or (json-alist-ref args "command" #f) ""))
                                       (to (json-alist-ref args "timeout_s" (cfg-default-timeout-s cfg))))
                                  (ss-cmd-seq-set! ss (+ (ss-cmd-seq ss) 1))
                                  (let ((sj (shell-job-start! cid (ss-shell-name ss) cmd to env))
                                        (fds (make-s32vector 1 0))
                                        (evs (make-s32vector 1 POLLIN))
                                        (revs (make-s32vector 1 0)))
                                    (let wait-loop ()
                                      (if (shell-job-pump! sj)
                                          (let ((r (shell-job-format-result sj (ss-dir ss) (ss-cmd-seq ss))))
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
