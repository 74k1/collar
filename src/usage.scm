;;;; usage.scm -- what each provider reports about plan and credit use, for /usage.
;;;;
;;;; A reading is a list of rows: #(label percent right detail) is drawn as a bar,
;;;; a string as a line of text. claude-code: the claude CLI answers its own
;;;; /usage, a local command that costs no tokens. openrouter: GET /key.
;;;; codex: the Codex CLI, for the account it is signed in to; collar's own sign-in cannot
;;;; read the plan's limits.

(define *openrouter-key-url* "https://openrouter.ai/api/v1/key")

;; "Current session: 74% used · 2h 54m of 5h · resets ..." -> #(label 74 "74% used" detail)
(define (usage-parse-claude-line line)
  (let ((c (str-index-of line ": ")))
    (and c
         (let* ((rest (substring line (+ c 2)))
                (p (str-index-of rest "% used"))
                (n (and p (string->number (substring rest 0 p)))))
           (and n
                (let ((after (substring rest (+ p 6))))
                  (vector (substring line 0 c) n (string-append (substring rest 0 p) "% used")
                          (str-trim (if (str-prefix? " · " after) (substring after (string-length " · ")) after)))))))))

;; The claude CLI's JSON answer to /usage. Without a line with a percentage, its
;; first lines say why (signed out, an error).
(define (usage-parse-claude-code raw)
  (let* ((obj (json-parse-safe (str-trim raw)))
         (text (and (list? obj) (sexp-ref obj "result" #f))))
    (if (not (string? text))
        '("no answer from the claude CLI")
        (let* ((lines (filter (lambda (l) (> (string-length (str-trim l)) 0)) (str-split-lines text)))
               (bars (filter-map usage-parse-claude-line lines)))
          (if (pair? bars) bars (take lines (min 3 (length lines))))))))

;; GET /key: the key's spending limit as a bar, then what it spent.
(define (usage-parse-openrouter raw)
  (let* ((obj (json-parse-safe (str-trim raw)))
         (d (and (list? obj) (sexp-ref obj "data" #f)))
         (num (lambda (k) (let ((v (sexp-ref d k #f))) (and (number? v) v))))
         (usd (lambda (x) (string-append "$" (fmt-fixed x 2)))))
    (if (not (list? d))
        (let* ((e (and (list? obj) (sexp-ref obj "error" #f)))
               (m (and (list? e) (sexp-ref e "message" #f))))
          (list (if (string? m) m "no answer from openrouter")))
        (let ((limit (num "limit")) (left (num "limit_remaining")) (reset (sexp-ref d "limit_reset" #f)))
          (append
           (if (and limit (> limit 0) left)
               (list (vector "Key limit" (* 100 (/ (- limit left) limit))
                             (string-append (usd (- limit left)) " of " (usd limit))
                             (if (string? reset) (string-append "resets " reset) "")))
               '())
           (list (string-append "today " (usd (or (num "usage_daily") 0))
                                " · week " (usd (or (num "usage_weekly") 0))
                                " · month " (usd (or (num "usage_monthly") 0))
                                " · total " (usd (or (num "usage") 0)))))))))

;; What the server is told, in order. A message without an id has no reply.
(define *codex-usage-messages*
  `((("id" . 1) ("method" . "initialize")
     ("params" . (("clientInfo" . (("name" . "collar") ("title" . "collar") ("version" . ,*collar-version*))))))
    (("method" . "initialized"))
    ;; renews a token that has expired since the CLI was last used
    (("id" . 2) ("method" . "account/read") ("params" . (("refreshToken" . #t))))
    (("id" . 3) ("method" . "account/rateLimits/read"))))

;; `collar _codex-usage`: print the last reply of `codex app-server`. The server works on requests
;; side by side, so each one is sent after the reply to the one before.
(define (codex-usage-main)
  (let* ((bin (auth-find-bin "codex"))
         (proc (and bin (with-tmp-cwd (lambda () (proc-spawn (list bin "app-server") '() #f #t)))))
         (deadline (+ (now-ms) 14000))
         (out ""))
    (define (reply id)                   ; #f when the server ended or the time is up
      (or (find (lambda (o) (equal? (json-alist-ref o "id" #f) id))
                (map json-parse-safe (str-split-lines out)))
          (let ((c (and (< (now-ms) deadline) (fd-read-nb (vector-ref proc 1) 16384))))
            (and c
                 (begin
                   (if (string=? c "") (sleep-ms 20) (set! out (string-append out c)))
                   (reply id))))))
    (if (not proc)
        1
        (begin
          (sys-ignore-sigpipe!)
          (let ((last-reply
                 (let loop ((messages *codex-usage-messages*) (last #f))
                   (if (null? messages)
                       last
                       (let ((id (json-alist-ref (car messages) "id" #f)))
                         (fd-write-all! (vector-ref proc 2) (string-append (json->string (car messages)) "\n"))
                         (let ((r (if id (reply id) last)))
                           (and (or r (not id)) (loop (cdr messages) r))))))))
            (fd-close! (vector-ref proc 2))
            (fd-close! (vector-ref proc 1))
            (proc-kill-group! (vector-ref proc 0) SIGTERM)
            (proc-reap! (vector-ref proc 0))
            (when last-reply (display (json->string last-reply)))
            (if last-reply 0 1))))))

;; That reply: a bar per limit window, then the credits.
(define (usage-parse-codex raw now)
  (let* ((answer (json-parse-safe (str-trim raw)))
         (result (json-alist-ref answer "result" #f))
         (by-id (json-alist-ref (json-alist-ref result "rateLimitsByLimitId" #f) "codex" #f))
         (limits (if (json-object? by-id) by-id (json-alist-ref result "rateLimits" #f)))
         (num (lambda (o k) (let ((v (json-alist-ref o k #f))) (and (number? v) (inexact->exact (round v))))))
         (bars (filter-map
                (lambda (key)
                  (let* ((w (json-alist-ref limits key #f))
                         (used (num w "usedPercent"))
                         (mins (num w "windowDurationMins"))
                         (resets (num w "resetsAt")))
                    (and used
                         (vector (if mins (string-append (fmt-duration (* 60 mins)) " limit") "Limit")
                                 used
                                 (string-append (number->string used) "% used")
                                 (if resets       ; to the minute
                                     (string-append "resets in "
                                                    (fmt-duration (* 60 (quotient (max 0 (- resets now)) 60))))
                                     "")))))
                '("primary" "secondary")))
         (credits (json-alist-ref limits "credits" #f))
         (balance (and (eq? #t (json-alist-ref credits "hasCredits" #f)) (json-alist-ref credits "balance" #f)))
         (message (json-alist-ref (json-alist-ref answer "error" #f) "message" #f)))
    (cond
      ((pair? bars) (append bars (if (string? balance) (list (string-append "credits " balance)) '())))
      ((not answer) '("no answer from the codex CLI"))
      ((not (string? message)) '("the codex CLI reports no limits"))
      ((str-contains? message "401") '("the codex CLI needs a new sign-in: codex login"))
      (else (list (car (str-split-lines message)))))))

(define (usage-spawn-codex)
  (let ((proc (and (auth-find-bin "codex") (proc-spawn (list (self-exe-path) "_codex-usage") '() #f #f))))
    (and proc
         (make-catalog-job "codex" 'usage-codex (vector-ref proc 0) (vector-ref proc 1)
                           #f '() (+ (now-ms) 15000) #f))))

(define (usage-spawn-claude-code)
  (let ((cbin (auth-find-bin "claude")))
    (and cbin
         (let ((proc (with-tmp-cwd
                      (lambda ()
                        (proc-spawn (list cbin "-p" "/usage" "--output-format" "json"
                                          "--setting-sources" ""
                                          "--settings" "{\"disableAllHooks\":true}"
                                          "--strict-mcp-config"
                                          "--no-session-persistence")
                                    (claude-subscription-env-unset)
                                    #f #f)))))
           (and proc
                (make-catalog-job "claude-code" 'usage-claude-code (vector-ref proc 0) (vector-ref proc 1)
                                  #f '() (+ (now-ms) 15000) #f))))))

;; One entry per provider that can say something: #(provider job rows), rows #f
;; until the job has answered.
(define (usage-start cfg)
  (cfg-ensure-secrets! cfg)
  (let* ((cred (auth-get "openrouter"))
         (or-key (or (and cred (sexp-ref cred 'key #f))
                     (cfg-secret-or-env cfg "OPENROUTER_API_KEY")))
         (cc (usage-spawn-claude-code))
         (or-job (and (string? or-key) (> (string-length or-key) 0)
                      (catalog-spawn-curl "openrouter" 'usage-openrouter *openrouter-key-url*
                                          `(("Authorization" . ,(string-append "Bearer " or-key))
                                            ("Accept" . "application/json"))))))
    (append (if cc (list (vector "claude-code" cc #f)) '())
            (if (member "codex" (auth-logged-in-providers))
                (let ((job (usage-spawn-codex)))
                  (list (vector "codex" job
                                (if job #f '("the codex CLI is not on PATH to ask · chatgpt.com/settings/usage")))))
                '())
            (if or-job (list (vector "openrouter" or-job #f)) '()))))

;; Read what the jobs printed. Returns #t when a reading arrived.
(define (usage-pump! entries)
  (let loop ((es entries) (changed? #f))
    (if (null? es)
        changed?
        (let* ((e (car es)) (j (vector-ref e 1))
               (raw (and j (not (vector-ref e 2)) (cj-pump-output! j))))
          (when raw
            (vector-set! e 2 (case (cj-kind j)
                               ((usage-claude-code) (usage-parse-claude-code raw))
                               ((usage-codex)       (usage-parse-codex raw (now-epoch)))
                               (else                (usage-parse-openrouter raw)))))
          (loop (cdr es) (or changed? (and raw #t)))))))

(define (usage-pending? entries)
  (any (lambda (e) (not (vector-ref e 2))) entries))

(define (usage-abort! entries)
  (for-each (lambda (e) (when (vector-ref e 1) (catalog-job-abort! (vector-ref e 1)))) entries))
