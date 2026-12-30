;;;; claude-code.scm — Claude CLI process, history, stream events and tool inventory.

(define *claude-usage-credits-error*
  "Claude Code billing: the plan limit is used up and the request drew from usage credits. Collar aborted it and does not spend usage credits.")

(define (make-claude-state tools overage-path)
  (let ((name (and (> (vector-length tools) 0) (json-alist-ref (vector-ref tools 0) "name" #f))))
    (vector (and name (string-append *claude-tool-prefix* name)) overage-path #f #f #f)))
(define (cs-expected-tool cs)    (vector-ref cs 0))
(define (cs-overage-path cs)     (vector-ref cs 1))
(define (cs-completed? cs)       (vector-ref cs 2))
(define (cs-completed?-set! cs v) (vector-set! cs 2 v))
(define (cs-rejected-limit cs)   (vector-ref cs 3))
(define (cs-rejected-limit-set! cs v) (vector-set! cs 3 v))
(define (cs-error cs)            (vector-ref cs 4))
(define (cs-error-set! cs v)     (vector-set! cs 4 v))

(define (ps-check-claude-overage! ps)
  (let ((cs (ps-claude-state ps)))
    (when (and cs (string? (cs-overage-path cs)) (file-exists? (cs-overage-path cs)))
      (cs-error-set! cs *claude-usage-credits-error*)
      (ps-http-status-set! ps 402))))

(define *claude-tool-prefix* "mcp__collar__")

(define (strip-claude-tool-prefix name)
  (if (str-prefix? *claude-tool-prefix* name)
      (substring name (string-length *claude-tool-prefix*))
      name))

;; A version-4 UUID derived from collar's session ID: every turn of a collar session is in one
;; Claude Code session, and has one prompt cache key.
(define (session-uuid sid)
  (let* ((hex (sha256-hex sid))
         (v (modulo (or (string->number (substring hex 16 17) 16) 0) 4))
         (vhex (number->string (+ 8 v) 16)))
    (string-append (substring hex 0 8) "-"
                   (substring hex 8 12) "-4"
                   (substring hex 13 16) "-"
                   vhex (substring hex 17 20) "-"
                   (substring hex 20 32))))

;; Sessions can contain tool call IDs from other providers with characters
;; Anthropic rejects. Valid IDs match ^[\w-]{1,64}$; others are SHA-256 hashed.
(define (claude-tool-id id)
  (define (valid-char? c)
    (or (and (char>=? c #\a) (char<=? c #\z))
        (and (char>=? c #\A) (char<=? c #\Z))
        (and (char>=? c #\0) (char<=? c #\9))
        (char=? c #\_)
        (char=? c #\-)))
  (if (and (string? id)
           (>= (string-length id) 1)
           (<= (string-length id) 64)
           (let loop ((i 0))
             (or (= i (string-length id))
                 (and (valid-char? (string-ref id i)) (loop (+ i 1))))))
      id
      (sha256-hex (if (string? id) id ""))))

(define (claude-sanitize-content-blocks content)
  (cond
    ((string? content)
     (if (> (string-length (str-trim content)) 0)
         (list `(("type" . "text") ("text" . ,content)))
         '()))
    ((vector? content)
     (filter-map
      (lambda (b)
        (and (json-object? b)
             (let ((bt (json-alist-ref b "type" "")))
               (cond
                 ((string=? bt "text")
                  (let ((txt (json-alist-ref b "text" "")))
                    (and (string? txt) (> (string-length (str-trim txt)) 0)
                         `(("type" . "text") ("text" . ,txt)))))
                 ((string=? bt "image") b)
                 ((string=? bt "document") b)
                 (else #f)))))
      (vector->list content)))
    (else '())))

(define (claude-sanitize-tool-result-content content)
  (cond
    ((string? content) content)
    ((vector? content) (list->vector (claude-sanitize-content-blocks content)))
    (else "")))

;; Sanitize collar's transcript into strictly valid Anthropic Messages for the
;; Claude Code relay: merge consecutive same-role messages, drop empty text and
;; unsigned thinking blocks, sanitize tool IDs, answer interrupted tool calls,
;; drop orphaned tool results, prefix tool_use names, and end on a user turn.
(define (claude-prepare-history items-vec)
  (let ((messages '())
        (unanswered '()))
    (define (add! role blocks)
      (when (pair? blocks)
        (if (and (pair? messages) (string=? (caar messages) role))
            (set-cdr! (car messages) (append (cdar messages) blocks))
            (set! messages (cons (cons role blocks) messages)))))
    (define (answer-calls!)
      (when (pair? unanswered)
        (add! "user"
              (map (lambda (id)
                     `(("type" . "tool_result")
                       ("tool_use_id" . ,id)
                       ("is_error" . #t)
                       ("content" . "No result provided")))
                   unanswered))
        (set! unanswered '())))
    (for-each
     (lambda (msg)
       (when (json-object? msg)
         (let ((role (json-alist-ref msg "role" ""))
               (content (json-alist-ref msg "content" "")))
           (cond
             ((string=? role "user")
              (cond
                ((string? content)
                 (answer-calls!)
                 (add! "user" (claude-sanitize-content-blocks content)))
                ((vector? content)
                 (for-each
                  (lambda (b)
                    (when (json-object? b)
                      (let ((bt (json-alist-ref b "type" "")))
                        (if (string=? bt "tool_result")
                            (let ((id (claude-tool-id (json-alist-ref b "tool_use_id" ""))))
                              (when (member id unanswered)
                                (set! unanswered
                                      (filter (lambda (u) (not (string=? u id))) unanswered))
                                (let* ((has-err? (assoc "is_error" b))
                                       (err-val (and has-err? (eq? (cdr has-err?) #t)))
                                       (res-content (claude-sanitize-tool-result-content
                                                     (json-alist-ref b "content" ""))))
                                  (add! "user"
                                        (list (append
                                               `(("type" . "tool_result")
                                                 ("tool_use_id" . ,id))
                                               (if has-err? `(("is_error" . ,err-val)) '())
                                               `(("content" . ,res-content))))))))
                            (let ((clean (claude-sanitize-content-blocks (vector b))))
                              (when (pair? clean)
                                (answer-calls!)
                                (add! "user" clean)))))))
                  (vector->list content)))))
             ((string=? role "assistant")
              (answer-calls!)
              (let ((blocks
                     (cond
                       ((string? content)
                        (if (> (string-length (str-trim content)) 0)
                            (list `(("type" . "text") ("text" . ,content)))
                            '()))
                       ((vector? content)
                        (filter-map
                         (lambda (b)
                           (and (json-object? b)
                                (let ((bt (json-alist-ref b "type" "")))
                                  (cond
                                    ((string=? bt "tool_use")
                                     (let* ((id (claude-tool-id (json-alist-ref b "id" "")))
                                            (nm (json-alist-ref b "name" ""))
                                            (prefixed (if (str-prefix? *claude-tool-prefix* nm)
                                                          nm
                                                          (string-append *claude-tool-prefix* nm)))
                                            (inp (let ((v (json-alist-ref b "input" '())))
                                                   (if (json-object? v) v '()))))
                                       `(("type" . "tool_use")
                                         ("id" . ,id)
                                         ("name" . ,prefixed)
                                         ("input" . ,inp))))
                                    ((string=? bt "text")
                                     (let ((txt (json-alist-ref b "text" "")))
                                       (and (string? txt) (> (string-length (str-trim txt)) 0)
                                            `(("type" . "text") ("text" . ,txt)))))
                                    ((string=? bt "thinking")
                                     (let ((sig (json-alist-ref b "signature" #f))
                                           (th (json-alist-ref b "thinking" "")))
                                       (and (string? sig) (> (string-length sig) 0)
                                            `(("type" . "thinking")
                                              ("thinking" . ,(if (string? th) th ""))
                                              ("signature" . ,sig)))))
                                    ((string=? bt "redacted_thinking")
                                     (let ((data (json-alist-ref b "data" #f)))
                                       (and (string? data) (> (string-length data) 0)
                                            `(("type" . "redacted_thinking")
                                              ("data" . ,data)))))
                                    (else #f)))))
                         (vector->list content)))
                       (else '()))))
                (when (pair? blocks)
                  (set! unanswered
                        (append unanswered
                                (filter-map (lambda (b)
                                              (and (equal? (json-alist-ref b "type" "") "tool_use")
                                                   (json-alist-ref b "id" #f)))
                                            blocks)))
                  (add! "assistant" blocks))))))))
     (vector->list items-vec))
    (answer-calls!)
    (unless (and (pair? messages) (string=? (caar messages) "user"))
      (add! "user" (list `(("type" . "text") ("text" . "Continue.")))))
    (list->vector
     (map (lambda (m)
            `(("role" . ,(car m))
              ("content" . ,(list->vector (cdr m)))))
          (reverse messages)))))

;; Compute Claude Code CLI thinking/effort parameters for model + requested level.
;; Returns (values use-effort? effort-str-or-#f max-thinking-tokens-str-or-#f).
(define (claude-resolve-thinking-params model thinking)
  (let* ((entry (model-lookup-entry "claude-code" model))
         (th (if (string? thinking) thinking "default"))
         (off? (string=? th "off"))
         (budget? (and (string->number th) #t))
         ;; a model that takes a budget takes no effort, and "off" runs at the lowest one
         (use-effort? (not (or (eq? (me-thinking-mode entry) 'budget)
                               (string=? th "default")
                               budget?))))
    (values use-effort?
            (and use-effort? (if off? "low" th))
            (cond (off? "0") (budget? th) (else #f)))))

;; Spawn Claude Code CLI stream with loopback history relay + inert tool server.
(define (prov-start-claude-code! req-obj work-dir on-text on-thinking #!optional (base-url #f))
  (let ((cbin (auth-find-bin "claude")))
    (unless cbin
      (error "claude-code: `claude` CLI not found on PATH (run `/login claude-code`)"))
    (verify-claude-subscription-auth!)
    (let* ((seq (prov-next-seq!))
           (tag (string-append (number->string (sys-getpid)) "-" (number->string seq)))
           (sys-path (make-pathname work-dir (string-append "cc-sys-" tag ".md")))
           (tools-path (make-pathname work-dir (string-append "cc-tools-" tag ".json")))
           (hist-path (make-pathname work-dir (string-append "cc-hist-" tag ".json")))
           (overage-path (make-pathname work-dir (string-append "cc-overage-" tag ".flag")))
           (model (cdr (assoc 'model req-obj)))
           (sys-str (cdr (assoc 'system req-obj)))
           (items-vec (cdr (assoc 'messages req-obj)))
           (tools-vec (cdr (assoc 'tools req-obj)))
           (thinking (cdr (assoc 'thinking req-obj)))
           (sid-raw (let ((p (assoc 'session-id req-obj)))
                      (if (and p (string? (cdr p)) (> (string-length (cdr p)) 0))
                          (cdr p)
                          (pathname-strip-directory work-dir))))
           (cc-sid (and (string? sid-raw) (> (string-length sid-raw) 0)
                        (session-uuid sid-raw)))
           (hist-vec (claude-prepare-history items-vec))
           (self-bin (self-exe-path))
           (origin (cond
                     ((and (string? base-url)
                           (or (str-prefix? "http://" base-url) (str-prefix? "https://" base-url)))
                      base-url)
                     ((get-environment-variable "COLLAR_CLAUDE_ORIGIN") =>
                      (lambda (v) (and (> (string-length v) 0) v)))
                     (else #f))))
      (write-file-atomic! sys-path sys-str #o600)
      (write-file-atomic! tools-path (json->string tools-vec) #o600)
      (write-file-atomic! hist-path (json->string hist-vec) #o600)
      (when (file-exists? overage-path) (handle-exceptions _ #f (delete-file overage-path)))
      ;; Closing stdin also stops the relay if the parent dies.
      (let ((rproc (proc-spawn (append (list self-bin "_claude-relay" hist-path overage-path)
                                       (if origin (list origin) '()))
                               '() #f #t)))
        (unless rproc
          (error "claude-code: failed to start loopback relay"))
        (let* ((rpid (vector-ref rproc 0))
               (rfd (vector-ref rproc 1))
               (rwfd (vector-ref rproc 2))
               (relay-url (relay-read-url rfd)))
          (fd-close! rfd)
          (unless relay-url
            (when (>= rwfd 0) (fd-close! rwfd))
            (proc-kill-group! rpid SIGKILL)
            (proc-reap! rpid)
            (error "claude-code: relay failed to bind loopback port"))
          (receive (use-effort? eff max-th-tok) (claude-resolve-thinking-params model thinking)
            (let* ((mcp-cfg (json->string
                             `(("mcpServers" . (("collar" . (("command" . ,self-bin)
                                                            ("args" . ,(vector "_inert-tool" tools-path)))))))))
                   (env (append
                         (claude-subscription-env-unset)
                         `(("ANTHROPIC_BASE_URL" . ,relay-url)
                           ("ENABLE_TOOL_SEARCH" . "false")
                           ("CLAUDE_CODE_DISABLE_AUTO_MEMORY" . "1")
                           ("CLAUDE_CODE_DISABLE_CLAUDE_MDS" . "1")
                           ("CLAUDE_CODE_DISABLE_ATTACHMENTS" . "1")
                           ("CLAUDE_CODE_DISABLE_GIT_INSTRUCTIONS" . "1")
                           ("CLAUDE_CODE_DISABLE_NONESSENTIAL_TRAFFIC" . "1")
                           ("DISABLE_AUTO_COMPACT" . "1")
                           ("CLAUDE_CODE_MAX_RETRIES" . "0")
                           ("CLAUDE_CODE_EFFORT_LEVEL" . ,(if (and use-effort? eff) eff #f))
                           ("MAX_THINKING_TOKENS" . ,max-th-tok))))
                   (argv (append
                          (list cbin "-p" "--model" model)
                          (if cc-sid (list "--session-id" cc-sid) '())
                          (if (and use-effort? eff) (list "--effort" eff) '())
                          (list "--system-prompt-file" sys-path
                                "--input-format" "stream-json"
                                "--output-format" "stream-json"
                                "--verbose"
                                "--include-partial-messages"
                                "--tools" ""
                                "--permission-mode" "dontAsk"
                                "--strict-mcp-config")
                          (if (> (vector-length tools-vec) 0)
                              (list "--mcp-config" mcp-cfg)
                              '())
                          (list "--setting-sources" ""
                                "--settings" "{\"disableAllHooks\":true}"
                                "--disable-slash-commands"
                                "--max-turns" "1"
                                "--no-session-persistence")))
                   (cproc (proc-spawn argv env #t #t)))
              (if (not cproc)
                  (begin
                    (when (>= rwfd 0) (fd-close! rwfd))
                    (proc-kill-group! rpid SIGTERM)
                    (proc-reap! rpid)
                    (error "claude-code: failed to spawn claude CLI"))
                  (let* ((cpid (vector-ref cproc 0))
                         (cfd (vector-ref cproc 1))
                         (cwfd (vector-ref cproc 2))
                         (first-user
                          (let loop ((i 0))
                            (if (>= i (vector-length hist-vec))
                                `(("role" . "user")
                                  ("content" . ,(vector `(("type" . "text") ("text" . "Continue.")))))
                                (let ((m (vector-ref hist-vec i)))
                                  (if (equal? (json-alist-ref m "role" "") "user")
                                      m
                                      (loop (+ i 1)))))))
                         (in-line (string-append
                                   (json->string `(("type" . "user") ("message" . ,first-user)))
                                   "\n")))
                    (sys-ignore-sigpipe!)
                    (fd-write-all! cwfd in-line)
                    (fd-close! cwfd)
                    (make-prov-stream 'claude-code cpid cfd #f #f rpid
                                      (list sys-path tools-path hist-path overage-path)
                                      "" '() '() '() '() 0 #f
                                      0 0 0
                                      on-text on-thinking #f
                                      rwfd '() (make-claude-state tools-vec overage-path)))))))))))

(define (ps-fail-claude! ps msg #!optional (status 500))
  (let ((cs (ps-claude-state ps)))
    (when cs
      (unless (cs-error cs) (cs-error-set! cs msg)))
    (ps-http-status-set! ps status)
    (unless cs
      (ps-raw-acc-set! ps (cons msg (ps-raw-acc ps))))
    (prov-abort! ps)))

(define (claude-has-word-429? s)
  (define (alnum? c)
    (or (and (char>=? c #\a) (char<=? c #\z))
        (and (char>=? c #\A) (char<=? c #\Z))
        (and (char>=? c #\0) (char<=? c #\9))))
  (let ((len (string-length s)))
    (let loop ((pos 0))
      (let ((idx (str-index-of s "429" pos)))
        (if (not idx)
            #f
            (let ((before-ok (or (= idx 0) (not (alnum? (string-ref s (- idx 1))))))
                  (after-ok (or (>= (+ idx 3) len) (not (alnum? (string-ref s (+ idx 3)))))))
              (if (and before-ok after-ok) #t (loop (+ idx 3)))))))))

(define (claude-retryable-limit-text? text)
  (let ((lo (string-downcase text)))
    (or (str-contains? lo "rate limit")
        (str-contains? lo "rate-limit")
        (str-contains? lo "rate_limit")
        (str-contains? lo "ratelimit")
        (str-contains? lo "too many requests")
        (claude-has-word-429? lo))))

(define (claude-transient-capacity-text? text)
  (let ((lo (string-downcase text)))
    (or (str-contains? lo "overloaded")
        (str-contains? lo "capacity")
        (str-contains? lo "try again"))))

(define (claude-too-long-text? text)
  (and (string? text)
       (let ((lo (string-downcase text)))
         (any (lambda (w) (str-contains? lo w))
              '("prompt is too long" "input is too long" "context length" "context_length"
                "context window" "maximum context" "too many tokens" "input token count"
                "exceeds the maximum number of tokens")))))

(define (claude-format-quota-error detail limit)
  (let ((txt (if (string? detail) (str-trim detail) "")))
    (if (> (string-length txt) 0)
        (string-append "Claude Code quota exceeded: " txt)
        (let ((scope (and (json-object? limit) (json-alist-ref limit "rateLimitType" #f))))
          (if (and (string? scope) (> (string-length scope) 0))
              (string-append "Claude Code quota exceeded (" scope ")")
              "Claude Code quota exceeded")))))

(define (claude-format-assistant-error err-code detail rejected-limit)
  (let ((txt (if (string? detail) (str-trim detail) "")))
    (cond
      (rejected-limit
       (claude-format-quota-error txt rejected-limit))
      ((string=? err-code "rate_limit")
       (cond
         ((= (string-length txt) 0) "Claude Code rate limit")
         ((claude-retryable-limit-text? txt) txt)
         ((claude-transient-capacity-text? txt) (string-append "Claude Code rate limit: " txt))
         (else (string-append "Claude Code usage limit: " txt))))
      ((string=? err-code "billing_error")
       (if (> (string-length txt) 0)
           (string-append "Claude Code billing error: " txt)
           "Claude Code billing error"))
      ((string=? err-code "authentication_failed")
       (if (> (string-length txt) 0)
           txt
           "Claude subscription login required. Run `claude auth login`."))
      (else
       (if (> (string-length txt) 0) txt err-code)))))

(define (ps-handle-claude-code-line! ps line)
  (let ((obj (json-parse-safe line))
        (cs (ps-claude-state ps)))
    (if (not (and obj (json-object? obj)))
        (when (> (string-length line) 0)
          (ps-raw-acc-set! ps (cons line (ps-raw-acc ps))))
        (let* ((t (json-alist-ref obj "type" ""))
               (code (json-alist-ref obj "api_error_status" #f))
               (api-status (and (integer? code) (<= 400 code 599) code)))
          (cond
            ((and (string=? t "system")
                  (equal? (json-alist-ref obj "subtype" #f) "init"))
             (when cs
               (let ((expected (cs-expected-tool cs)))
                 (unless (equal? (json-alist-ref obj "tools" #f) (if expected (vector expected) #()))
                   (ps-fail-claude! ps "Claude Code did not load exactly the collar tool inventory.")))))
            ((string=? t "rate_limit_event")
             (let ((info (json-alist-ref obj "rate_limit_info" #f)))
               (when (and cs (json-object? info)
                          (equal? (json-alist-ref info "status" #f) "rejected"))
                 (cs-rejected-limit-set! cs info))))
            ((string=? t "stream_event")
             (let ((ev (json-alist-ref obj "event" #f)))
               (when (and ev (json-object? ev))
                 (ps-handle-anthropic-json! ps ev)
                 (when (and (not (ps-done? ps))
                            (string=? (json-alist-ref ev "type" "") "message_stop"))
                   (when cs (cs-completed?-set! cs #t))
                   (ps-http-status-set! ps 200)
                   (prov-abort! ps)))))
            ((and (string=? t "assistant") (json-alist-ref obj "error" #f))
             (let* ((err-raw (json-alist-ref obj "error" "claude-code error"))
                    (err-code (if (string? err-raw) err-raw (json->string err-raw)))
                    (msg-obj (json-alist-ref obj "message" #f))
                    (cvec (and (json-object? msg-obj) (json-alist-ref msg-obj "content" #f)))
                    (detail (and (vector? cvec)
                                 (let ((tb (find (lambda (b)
                                                   (and (json-object? b)
                                                        (equal? (json-alist-ref b "type" "") "text")
                                                        (string? (json-alist-ref b "text" #f))))
                                                 (vector->list cvec))))
                                   (and tb (json-alist-ref tb "text" #f)))))
                    (rej (and cs (cs-rejected-limit cs)))
                    (formatted (claude-format-assistant-error err-code detail rej))
                    (status (cond
                              ((string=? err-code "authentication_failed") 401)
                              ((or rej (string=? err-code "rate_limit")) 429)
                              (api-status)
                              ((claude-too-long-text? formatted) 400)
                              (else 500))))
               (when (string=? err-code "authentication_failed")
                 (invalidate-claude-subscription-auth!))
               (ps-fail-claude! ps formatted status)))
            ((string=? t "result")
             (let* ((res-txt (let ((r (json-alist-ref obj "result" #f)))
                               (and (string? r) (> (string-length (str-trim r)) 0) r)))
                    (errs (json-alist-ref obj "errors" #f))
                    (errs-txt (and (vector? errs)
                                   (let ((ss (filter string? (vector->list errs))))
                                     (and (pair? ss) (str-join ss "; ")))))
                    (detail (or res-txt errs-txt ""))
                    (rej (and cs (cs-rejected-limit cs))))
               (if rej
                   (ps-fail-claude! ps (claude-format-quota-error detail rej) 429)
                   (let ((msg (if (> (string-length (str-trim detail)) 0)
                                  detail
                                  "Claude Code ended before completing the response.")))
                     (ps-fail-claude! ps msg (or api-status (if (claude-too-long-text? msg) 400 500))))))))))))

;; _inert-tool reports the shell tool to Claude Code but denies execution.
(define (claude-inert-tool-main args)
  (if (null? args)
      2
      (let* ((raw (or (read-file-string (car args)) "[]"))
             (tools (or (json-parse-safe raw) #())))
        (let loop ()
          (let ((line (read-line (current-input-port))))
            (unless (eof-object? line)
              (let ((req (json-parse-safe (str-trim line))))
                (when (and req (json-object? req))
                  (let* ((method (json-alist-ref req "method" ""))
                         (id (json-alist-ref req "id" #f))
                         (result
                          (cond
                            ((string=? method "initialize")
                             `(("protocolVersion" . "2024-11-05")
                               ("capabilities" . (("tools" . ())))
                               ("serverInfo" . (("name" . "collar-inert-tool") ("version" . "1")))))
                            ((string=? method "tools/list")
                             `(("tools" . ,tools)))
                            ((string=? method "tools/call")
                             `(("isError" . #t)
                               ("content" . ,(vector `(("type" . "text")
                                                       ("text" . "Denied: collar executes tools directly."))))))
                            (else '()))))
                    (when (and id (not (eq? id 'null)))
                      (display (json->string `(("jsonrpc" . "2.0") ("id" . ,id) ("result" . ,result))))
                      (newline)
                      (flush-output)))))
              (loop))))
        0)))
