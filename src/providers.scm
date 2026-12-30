;;;; providers.scm — Streaming HTTP/SSE and WebSocket clients, and the Claude Code CLI relay.
;;;;
;;;; Protocols supported:
;;;;   - 'gemini           (/v1beta/models/...:streamGenerateContent)
;;;;   - 'anthropic        (/v1/messages)
;;;;   - 'openai-chat      (/chat/completions — OpenAI, OpenRouter, local vLLM)
;;;;   - 'openai-responses (/responses)
;;;;   - 'codex            (/v1/responses with a Sign in with ChatGPT token)
;;;;   - 'claude-code      (Claude subscription via `claude` CLI + loopback relay)
;;;;
;;;; Secrets hygiene: API keys and request bodies are written to 0600 temp files
;;;; (curl -K) inside the 0700 session directory and unlinked immediately after
;;;; completion or cancellation. Keys never appear in process argv.

(import (chicken base)
        (chicken file)
        (chicken io)
        (chicken pathname)
        (chicken port)
        (chicken process-context)
        (chicken string)
        (srfi 4))

(define *prov-req-seq* 0)

(define (prov-next-seq!)
  (set! *prov-req-seq* (+ *prov-req-seq* 1))
  *prov-req-seq*)

;;; Endpoint URL construction
(define (prov-endpoint-url proto base-url #!optional model)
  (let ((b (if (str-suffix? "/" base-url)
               (substring base-url 0 (- (string-length base-url) 1))
               base-url)))
    (case proto
      ((gemini)
       (string-append b "/models/" (url-encode model) ":streamGenerateContent?alt=sse"))
      ((anthropic)
       (if (str-suffix? "/v1/messages" b) b
           (if (str-suffix? "/v1" b)
               (string-append b "/messages")
               (string-append b "/v1/messages"))))
      ((codex)
       (if (str-suffix? "/responses" b) b
           (string-append b "/responses")))
      ((openai-responses)
       (if (str-suffix? "/responses" b) b
           (if (str-suffix? "/v1" b)
               (string-append b "/responses")
               (string-append b "/v1/responses"))))
      (else
       (if (str-suffix? "/chat/completions" b) b
           (if (str-suffix? "/v1" b)
               (string-append b "/chat/completions")
               (string-append b "/v1/chat/completions")))))))

;; The namespace the shell tool sits in for codex; the calls name it back.
(define *codex-tool-namespace* "shell")

;;; Strictly 1 tool definition (the singular shell tool)
(define (prov-tool-schema proto shell-name #!optional (default-timeout-s 120))
  (let ((desc (string-append "Execute a command via " shell-name " in the working directory."))
        (schema `(("type" . "object")
                  ("properties"
                   . (("command"   . (("type" . "string")
                                      ("description" . "Shell command to execute")))
                      ("timeout_s" . (("type" . "integer")
                                      ("minimum" . 1)
                                      ("maximum" . 86400)
                                      ("description" . ,(string-append "Optional timeout in seconds (default "
                                                                       (number->string default-timeout-s) ")"))))))
                  ("required" . #("command")))))
    (case proto
      ((anthropic)
       `(("name" . ,shell-name)
         ("description" . ,desc)
         ("input_schema" . ,schema)))
      ((gemini)
       `(("functionDeclarations" . ,(vector `(("name" . ,shell-name) ("description" . ,desc)
                                             ("parametersJsonSchema" . ,schema))))))
      ((claude-code)
       `(("name" . ,shell-name)
         ("description" . ,desc)
         ("inputSchema" . ,schema)))
      ((openai-responses)
       `(("type" . "function")
         ("name" . ,shell-name)
         ("description" . ,desc)
         ("parameters" . ,schema)))
      ;; ChatGPT plan use takes function tools only inside a namespace
      ((codex)
       `(("type" . "namespace")
         ("name" . ,*codex-tool-namespace*)
         ("description" . "The shell of this session.")
         ("tools" . ,(vector `(("type" . "function")
                               ("name" . ,shell-name)
                               ("description" . ,desc)
                               ("parameters" . ,schema))))))
      (else
       `(("type" . "function")
         ("function" . (("name" . ,shell-name)
                        ("description" . ,desc)
                        ("parameters" . ,schema))))))))

;; The word a thinking level is sent as in an effort field: the level itself. "off" is
;; that field's "none", and for "default" there is nothing to send.
(define (thinking-effort level)
  (cond
    ((string=? level "default") #f)
    ((string=? level "off")     "none")
    (else                       level)))

;; The system prompt is the first message of a Responses input. From GPT-6.2 on, "instructions"
;; come after the input, where nothing is cached.
(define (responses-input system-prompt items-vec)
  (list->vector
   (cons `(("type" . "message") ("role" . "developer")
           ("content" . ,(vector `(("type" . "input_text") ("text" . ,system-prompt)))))
         (vector->list items-vec))))

;; The OpenAI models that reason when no level is sent.
(define (openai-reasoning-model? model)
  (and (any (lambda (p) (str-prefix? p model)) '("gpt-5" "gpt-6" "o1" "o3" "o4"))
       (not (str-contains? model "-chat"))))

;;; Build JSON request payload for the active provider protocol.
;;; items-vec: vector of provider-native message/input objects.
(define (prov-build-request proto model system-prompt items-vec shell-name
                            #!key (provider #f) (thinking "default") (session-id #f) (no-tools? #f)
                                 (default-timeout-s 120))
  (let ((th (if (string? thinking) thinking "default"))
        (tools (if no-tools? #() (vector (prov-tool-schema proto shell-name default-timeout-s))))
        ;; Calls with the same key go to the server that has the last one in its cache
        (cache-key (if session-id `(("prompt_cache_key" . ,(session-uuid session-id))) '()))
        ;; Anthropic caches only what it is told to
        (cache-mark '(("cache_control" . (("type" . "ephemeral"))))))
    (case proto
      ((gemini)
       `(("model" . ,model)
         ("systemInstruction" . (("parts" . ,(vector `(("text" . ,system-prompt))))))
         ("contents" . ,items-vec)
         ,@(if no-tools? '() `(("tools" . ,tools)))))
      ((claude-code)
       `((model      . ,model)
         (system     . ,system-prompt)
         (messages   . ,items-vec)
         (tools      . ,tools)
         (thinking   . ,th)
         (session-id . ,session-id)))
      ((anthropic)
       ;; A level is an effort; a number is the budget of a model from before efforts
       (let* ((budget (string->number th))
              ;; This API wants a limit: the longest reply of the model, or one that every model accepts
              (longest (or (price-max-output model) 16384))
              (mtok (if budget (max longest (+ budget 4096)) longest)))
         (append
          `(("model" . ,model)
            ("max_tokens" . ,mtok)
            ("system" . ,system-prompt)
            ("messages" . ,items-vec)
            ("stream" . #t))
          cache-mark
          (if no-tools? '() `(("tools" . ,tools)))
          ;; With an effort the thoughts are asked for as well: left alone, the models
          ;; that think by themselves send them back empty.
          (cond
            (budget `(("thinking" . (("type" . "enabled") ("budget_tokens" . ,budget)))))
            ((string=? th "default") '())
            ((string=? th "off") `(("thinking" . (("type" . "disabled")))))
            ((string=? th "between_tools") `(("thinking" . (("type" . "between_tools")))))
            (else `(("thinking" . (("type" . "adaptive") ("display" . "summarized")))
                    ("output_config" . (("effort" . ,th)))))))))
      ((codex)
       (let ((eff (thinking-effort th)))
         (append
          `(("model" . ,model)
            ("input" . ,(responses-input system-prompt items-vec))
            ("store" . #f)
            ("include" . #("reasoning.encrypted_content"))
            ("stream" . #t))
          cache-key
          (if no-tools? '() `(("tools" . ,tools)))
          (if eff
              `(("reasoning" . (("effort" . ,eff) ("summary" . "auto"))))
              '()))))
      ((openai-responses)
       (let ((eff (thinking-effort th)))
         (append
          `(("model" . ,model)
            ("input" . ,(responses-input system-prompt items-vec))
            ;; The transcript is the record: without this OpenAI keeps one as well
            ("store" . #f)
            ("stream" . #t))
          cache-key
          (if no-tools? '() `(("tools" . ,tools)))
          (if eff `(("reasoning" . (("effort" . ,eff) ("summary" . "auto")))) '())
          ;; A model that does not reason refuses the include, and has no level to send
          (if (or eff (openai-reasoning-model? model))
              '(("include" . #("reasoning.encrypted_content")))
              '()))))
      (else
       ;; openai-chat / openrouter
       (let* ((msgs (list->vector
                     (cons `(("role" . "system") ("content" . ,system-prompt))
                           (vector->list items-vec))))
              (eff (thinking-effort th))
              (reason-fields
               (cond
                 ((not eff) '())
                 ((equal? provider "openrouter")
                  `(("reasoning" . (("effort" . ,eff)))))
                 (else `(("reasoning_effort" . ,eff))))))
         (append
          `(("model" . ,model)
            ("messages" . ,msgs)
            ("stream" . #t)
            ("stream_options" . (("include_usage" . #t))))
          (cond
            ((equal? provider "openrouter")
             (append (if session-id `(("session_id" . ,(session-uuid session-id))) '())
                     (if (str-contains? model "anthropic/") cache-mark '())))
            ((equal? provider "openai") cache-key)
            (else '()))
          (if no-tools? '() `(("tools" . ,tools)))
          reason-fields))))))

;;; Streaming request handle
(define-record-type prov-stream
  (%make-prov-stream proto pid fd req-path cfg-path relay-pid extra-files
                     line-buf raw-acc text-acc thinking-acc
                     tool-blocks http-status stop-reason
                     in-tok cached-tok out-tok
                     on-text on-thinking done?
                     relay-wfd thinking-blocks claude-state error cost retry-after
                     last-data idle-ms interrupted? written request cache-ms ws)
  prov-stream?
  (proto           ps-proto)
  (pid             ps-pid)
  (fd              ps-fd              ps-fd-set!)
  (req-path        ps-req-path)
  (cfg-path        ps-cfg-path)
  (relay-pid       ps-relay-pid       ps-relay-pid-set!)
  (extra-files     ps-extra-files     ps-extra-files-set!)
  (line-buf        ps-line-buf        ps-line-buf-set!)
  (raw-acc         ps-raw-acc         ps-raw-acc-set!)
  (text-acc        ps-text-acc        ps-text-acc-set!)
  (thinking-acc    ps-thinking-acc    ps-thinking-acc-set!)
  ;; alist of (index . (vector id name args-acc-list))
  (tool-blocks     ps-tool-blocks     ps-tool-blocks-set!)
  (http-status     ps-http-status     ps-http-status-set!)
  (stop-reason     ps-stop-reason     ps-stop-reason-set!)
  (in-tok          ps-in-tok          ps-in-tok-set!)
  (cached-tok      ps-cached-tok      ps-cached-tok-set!)
  (out-tok         ps-out-tok         ps-out-tok-set!)
  (on-text         ps-on-text)
  (on-thinking     ps-on-thinking)
  (done?           ps-done?           ps-done?-set!)
  (relay-wfd       ps-relay-wfd       ps-relay-wfd-set!)
  ;; What goes back beside text and commands, an alist of key to #(kind ...):
  ;;   Anthropic  index to #(thinking text-chunks sig-chunks) or #(redacted data)
  ;;   Responses  index to #(item output-item)
  ;;   Chat       field name to #(field text-chunks) or #(details alist), see detail-merge
  (thinking-blocks ps-thinking-blocks ps-thinking-blocks-set!)
  ;; #f or (vector expected-tool overage-path completed? rejected-limit claude-error)
  (claude-state    ps-claude-state    ps-claude-state-set!)
  ;; #f or the message of an error the provider sent inside the stream
  (error           ps-error           ps-error-set!)
  (cost            ps-cost            ps-cost-set!)
  ;; #f or the seconds the provider asks to be left alone
  (retry-after     ps-retry-after     ps-retry-after-set!)
  (last-data       ps-last-data       ps-last-data-set!)
  (idle-ms         ps-idle-ms         ps-idle-ms-set!)
  (interrupted?    ps-interrupted?    ps-interrupted?-set!)
  (written         ps-written         ps-written-set!)
  (request         ps-request         ps-request-set!)
  (cache-ms        ps-cache-ms        ps-cache-ms-set!)
  (ws              ps-ws              ps-ws-set!))

(define (make-prov-stream proto pid fd req-path cfg-path relay-pid extra-files
                          line-buf raw-acc text-acc thinking-acc
                          tool-blocks http-status stop-reason
                          in-tok cached-tok out-tok
                          on-text on-thinking done?
                          #!optional (relay-wfd -1) (thinking-blocks '()) (claude-state #f))
  (%make-prov-stream proto pid fd req-path cfg-path relay-pid extra-files
                     line-buf raw-acc text-acc thinking-acc
                     tool-blocks http-status stop-reason
                     in-tok cached-tok out-tok
                     on-text on-thinking done?
                     relay-wfd thinking-blocks claude-state #f #f #f (now-ms) #f #f 0 #f #f #f))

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

(define (curl-escape-cfg-val s)
  (str-replace-all (str-replace-all s "\\" "\\\\") "\"" "\\\""))

(define (prov-cleanup-files! ps)
  (ps-check-claude-overage! ps)
  (when (and (ps-relay-wfd ps) (>= (ps-relay-wfd ps) 0))
    (fd-close! (ps-relay-wfd ps))
    (ps-relay-wfd-set! ps -1))
  (when (and (ps-relay-pid ps) (> (ps-relay-pid ps) 0))
    (proc-stop-group! (ps-relay-pid ps))
    (ps-relay-pid-set! ps -1))
  (when (and (ps-req-path ps) (file-exists? (ps-req-path ps)))
    (handle-exceptions _ #f (delete-file (ps-req-path ps))))
  (when (and (ps-cfg-path ps) (file-exists? (ps-cfg-path ps)))
    (handle-exceptions _ #f (delete-file (ps-cfg-path ps))))
  (for-each (lambda (p)
              (when (and (string? p) (file-exists? p))
                (handle-exceptions _ #f (delete-file p))))
            (ps-extra-files ps))
  (ps-extra-files-set! ps '()))

;; Once a stream is done its process has been reaped, and its number may be another's.
(define (prov-abort! ps)
  (when (and ps (not (ps-done? ps)))
    (when (>= (ps-fd ps) 0)
      (fd-close! (ps-fd ps))
      (ps-fd-set! ps -1))
    (when (> (ps-pid ps) 0)
      (proc-stop-group! (ps-pid ps)))
    (prov-cleanup-files! ps)
    (ps-done?-set! ps #t)))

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

(define (claude-random-uuid)
  (let* ((hex (bytes->hex (sys-random-bytes 16)))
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
           (token (claude-random-uuid))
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
      ;; Start loopback relay (`collar _claude-relay <token> <hist-path> <overage-path> [origin]`)
      ;; Keep want-stdin?=#t so closing relay-wfd (or parent crash) terminates the relay & its curl.
      (let ((rproc (proc-spawn (append (list self-bin "_claude-relay" token hist-path overage-path)
                                       (if origin (list origin) '()))
                               '() #f #t)))
        (unless rproc
          (error "claude-code: failed to start loopback relay"))
        (let* ((rpid (vector-ref rproc 0))
               (rfd (vector-ref rproc 1))
               (rwfd (vector-ref rproc 2))
               (port-str
                (let ((fds (make-s32vector 1 rfd))
                      (evs (make-s32vector 1 POLLIN))
                      (revs (make-s32vector 1 0))
                      (deadline (+ (now-ms) 3000)))
                  (let rloop ((acc ""))
                    (cond
                      ((str-index-of acc "\n")
                       (str-trim (substring acc 0 (str-index-of acc "\n"))))
                      ((>= (now-ms) deadline) "")
                      (else
                       (let ((c (fd-read-nb rfd 256)))
                         (cond
                           ((not c) (str-trim acc))
                           ((string=? c "") (sys-poll fds evs revs 1 25) (rloop acc))
                           (else (rloop (string-append acc c))))))))))
               (rport (string->number port-str)))
          (fd-close! rfd)
          (unless (and rport (> rport 0))
            (when (>= rwfd 0) (fd-close! rwfd))
            (proc-kill-group! rpid SIGKILL)
            (proc-reap! rpid)
            (error "claude-code: relay failed to bind loopback port"))
          (receive (use-effort? eff max-th-tok) (claude-resolve-thinking-params model thinking)
            (let* ((relay-url (string-append "http://127.0.0.1:" (number->string rport) "/" token))
                   (mcp-cfg (json->string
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

;;; The items of the transcript are kept encoded (bytes.h), as transcript.json holds them.
;;; Items are immutable. Reuse the common prefix on disk and on the wire.
(define *encoded-items* (vector))
(define *encoded-ends* (vector))         ; where each of them ends

(define (items-encode! items)
  (let* ((n (vector-length items))
         (known (min n (vector-length *encoded-items*)))
         (keep (let loop ((i 0))
                 (if (and (< i known) (eq? (vector-ref items i) (vector-ref *encoded-items* i)))
                     (loop (+ i 1))
                     i)))
         (base (if (= keep 0) 0 (vector-ref *encoded-ends* (- keep 1))))
         (ends (make-vector n 0))
         (start (out-length)))
    (do ((i 0 (+ i 1))) ((= i keep))
      (vector-set! ends i (vector-ref *encoded-ends* i)))
    (do ((i keep (+ i 1))) ((= i n))
      (json-add-element! (vector-ref items i) i #t 2)
      (vector-set! ends i (+ base (- (out-length) start))))
    (items-replace-tail! base start)
    (set! *encoded-items* items)
    (set! *encoded-ends* ends)))

;; Write the message array last so the file and the request share the encoded items.
(define (prov-write-request! path proto req)
  (let* ((key (case proto ((codex openai-responses) "input") ((gemini) "contents") (else "messages")))
         (field (assoc key req))
         (messages (cdr field))
         (system? (not (memq proto '(anthropic gemini))))
         (items (if system? (subvector messages 1 (vector-length messages)) messages))
         (start (out-length)))
    (items-encode! items)
    (out-add! "{")
    (json-add-fields! (filter (lambda (p) (not (or (eq? p field) (and (eq? proto 'gemini) (equal? (car p) "model"))))) req) #f 1)
    (out-add! ",")
    (out-add-json-string! key)
    (out-add! ":[")
    (when system?
      (json-add! (vector-ref messages 0) #f 2)
      (unless (zero? (vector-length items)) (out-add! ",")))
    (write-items-atomic! path (out-take! start) "]}" #o600)))

;; Chat endpoints that explicitly refused stream_options in this process.
(define *no-stream-options* '())

;; One correction at a time. The queue head belongs to the caller until the
;; next response.created confirms that the server continued the response.
;; State: ready, pending, the accepted steer ID, or refused.
(define-record-type ws-call
  (make-ws-call id state continue)
  ws-call?
  (id ws-id ws-id-set!)
  (state ws-state ws-state-set!)
  (continue ws-continue))

(define *ws-disabled?* #f)

(define (ws-model? model)
  (and (str-prefix? "gpt-" model)
       (let loop ((i 4))
         (cond ((and (< i (string-length model)) (char-numeric? (string-ref model i)))
                (loop (+ i 1)))
               (else (and (> i 4) (or (= i (string-length model))
                                      (memv (string-ref model i) '(#\. #\-)))
                          (>= (string->number (substring model 4 i)) 6)))))))

;; Only the interactive Responses client supplies a continuation.
(define (prov-start-stream! proto base-url api-key req-obj work-dir
                            #!key (on-text #f) (on-thinking #f) (extra-headers '()) (idle-s 300)
                                  (on-continue #f))
  (prices-refresh!)
  (mkdir-p-mode! work-dir #o700)
  (if (eq? proto 'claude-code)
      (prov-start-claude-code! req-obj work-dir on-text on-thinking base-url)
      (let* ((seq (prov-next-seq!))
             (pid (sys-getpid))
             (tag (string-append (number->string pid) "-" (number->string seq)))
             (req-path (make-pathname work-dir (string-append "req-" tag ".json")))
             (cfg-path (make-pathname work-dir (string-append "hdr-" tag ".cfg")))
             (url (prov-endpoint-url proto base-url (json-alist-ref req-obj "model")))
             (ws-bin (and on-continue (not *ws-disabled?*) (memq proto '(openai-responses codex))
                          (equal? url "https://api.openai.com/v1/responses")
                          (null? extra-headers) (not (get-environment-variable "COLLAR_CURL"))
                          (ws-model? (json-alist-ref req-obj "model" ""))
                          ;; collar-ws receives the key. Never locate it via argv or PATH.
                          (cond-expand ((or linux macosx) #t) (else #f))
                          (let* ((exe (executable-pathname))
                                 (bin (and exe (make-pathname (pathname-directory exe) "collar-ws"))))
                            (and bin (file-exists? bin) (file-executable? bin) bin))))
             (req-obj (if (and (eq? proto 'openai-chat) (member url *no-stream-options*))
                          (filter (lambda (p) (not (equal? (car p) "stream_options"))) req-obj)
                          req-obj))
             (headers
              (append
               (cond ((eq? proto 'gemini) (list (cons "x-goog-api-key" api-key)))
                     ((eq? proto 'anthropic)
                      (list (cons "x-api-key" api-key) (cons "anthropic-version" "2023-06-01")))
                     ((positive? (string-length api-key))
                      (list (cons "Authorization" (string-append "Bearer " api-key))))
                     (else '()))
               (if (eq? proto 'codex)
                   (list (cons "session-id" (json-alist-ref req-obj "prompt_cache_key" ""))) '())
               extra-headers))
             (lines (map (lambda (kv)
                           (let ((line (string-append (car kv) ": " (cdr kv))))
                             (when (or (str-contains? line "\r") (str-contains? line "\n")
                                       (str-contains? line "\x00"))
                               (error "Invalid provider header"))
                             line)) headers))
             (cfg-text
              (if ws-bin
                  (if (null? lines) "" (string-append (str-join lines "\n") "\n"))
                  (string-append
                   "url = \"" (curl-escape-cfg-val url) "\"\n"
                   "header = \"Content-Type: application/json\"\n"
                   "header = \"Accept: text/event-stream, application/json\"\n"
                   (string-concat (map (lambda (line)
                                         (string-append "header = \"" (curl-escape-cfg-val line) "\"\n")) lines))
                   "write-out = \"\\n__COLLAR_HTTP_STATUS__:%{http_code} %header{retry-after}\\n\"\n")))
             (curl-bin (or (get-environment-variable "COLLAR_CURL") (sys-default-curl))))
        (prov-write-request! req-path proto
          (if ws-bin
              (cons '("type" . "response.create")
                    (filter (lambda (p) (not (equal? (car p) "stream"))) req-obj))
              req-obj))
        (write-file-atomic! cfg-path cfg-text #o600)
        (let ((proc (if ws-bin
                        (proc-spawn (list ws-bin cfg-path req-path) '() #f #t)
                        (proc-spawn
                         (list curl-bin "-sS" "-N" "--no-buffer"
                               "--connect-timeout" "30"
                               "-X" "POST"
                               "-K" cfg-path
                               "--data-binary" (string-append "@" req-path))
                         '() #t #f))))
          (if (not proc)
              (begin
                (when (file-exists? req-path) (delete-file req-path))
                (when (file-exists? cfg-path) (delete-file cfg-path))
                (error "Could not start provider transport."))
              (let ((ps (make-prov-stream proto (vector-ref proc 0) (vector-ref proc 1)
                                          req-path cfg-path -1 '()
                                          "" '() '() '() '() 0 #f
                                          0 0 0 on-text on-thinking #f)))
                (ps-idle-ms-set! ps (* idle-s 1000))
                (when ws-bin
                  (ps-ws-set! ps (make-ws-call #f 'ready on-continue))
                  (ps-relay-wfd-set! ps (vector-ref proc 2)))
                (ps-request-set! ps req-obj)
                ps))))))

;;; Tool-block helper inside stream state
(define (ps-ensure-tool-block! ps key id name)
  (let ((existing (assoc key (ps-tool-blocks ps))))
    (if existing
        (let ((v (cdr existing)))
          (when (and id (> (string-length id) 0) (string=? (vector-ref v 0) ""))
            (vector-set! v 0 id))
          (when (and name (> (string-length name) 0) (string=? (vector-ref v 1) ""))
            (vector-set! v 1 name))
          v)
        (let ((v (vector (or id "") (or name "") '())))
          (ps-tool-blocks-set! ps (append (ps-tool-blocks ps) (list (cons key v))))
          v))))

(define (ps-append-tool-args! ps key delta)
  (when (and (string? delta) (> (string-length delta) 0))
    (let ((v (ps-ensure-tool-block! ps key "" "")))
      (vector-set! v 2 (cons delta (vector-ref v 2))))))

(define (ps-emit-text! ps s)
  (when (and (string? s) (> (string-length s) 0))
    (ps-text-acc-set! ps (cons s (ps-text-acc ps)))
    (when (ps-on-text ps) ((ps-on-text ps) s))))

(define (ps-emit-thinking! ps s)
  (when (and (string? s) (> (string-length s) 0))
    (ps-thinking-acc-set! ps (cons s (ps-thinking-acc ps)))
    (when (ps-on-thinking ps) ((ps-on-thinking ps) s))))

;;; Protocol-specific SSE JSON event handlers

(include "gemini.scm")

(define (ps-ensure-thinking-block! ps key #!optional (new (vector 'thinking '() '())))
  (let ((existing (assoc key (ps-thinking-blocks ps))))
    (if existing
        (cdr existing)
        (begin
          (ps-thinking-blocks-set! ps (append (ps-thinking-blocks ps) (list (cons key new))))
          new))))

(define (ps-add-redacted-thinking! ps idx data)
  (when (and (string? data) (> (string-length data) 0))
    (unless (assoc idx (ps-thinking-blocks ps))
      (ps-thinking-blocks-set! ps (append (ps-thinking-blocks ps)
                                          (list (cons idx (vector 'redacted data))))))))

(define (ps-append-thinking-text! ps idx txt)
  (when (and (string? txt) (> (string-length txt) 0))
    (let ((v (ps-ensure-thinking-block! ps idx)))
      (when (eq? (vector-ref v 0) 'thinking)
        (vector-set! v 1 (cons txt (vector-ref v 1)))))))

(define (ps-append-thinking-sig! ps idx sig)
  (when (and (string? sig) (> (string-length sig) 0))
    (let ((v (ps-ensure-thinking-block! ps idx)))
      (when (eq? (vector-ref v 0) 'thinking)
        (vector-set! v 2 (cons sig (vector-ref v 2)))))))

(define (ps-apply-anthropic-usage! ps u)
  (when (and u (json-object? u))
    (let ((in-t (json-alist-ref u "input_tokens" #f))
          (cr (json-alist-ref u "cache_read_input_tokens" #f))
          (cw (json-alist-ref u "cache_creation_input_tokens" #f))
          (out-t (json-alist-ref u "output_tokens" #f)))
      (when (or (number? in-t) (number? cr) (number? cw))
        (let ((i (if (number? in-t) in-t 0))
              (r (if (number? cr) cr 0))
              (w (if (number? cw) cw 0)))
          (when (> (+ i r w) 0)
            (ps-in-tok-set! ps (+ i r w)))))
      (when (number? cw) (ps-written-set! ps cw))
      (when (number? cr) (ps-cached-tok-set! ps cr))
      (when (number? out-t) (ps-out-tok-set! ps out-t)))))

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

(define (ps-handle-anthropic-json! ps obj)
  (let ((t (json-alist-ref obj "type" ""))
        (cc? (eq? (ps-proto ps) 'claude-code))
        (cs (ps-claude-state ps)))
    (ps-apply-anthropic-usage! ps
                               (or (json-alist-ref obj "usage" #f)
                                   (let ((m (json-alist-ref obj "message" #f)))
                                     (and (json-object? m) (json-alist-ref m "usage" #f)))))
    (cond
      ((string=? t "message_start") (ps-cache-ms-set! ps (now-ms)))
      ((and (not cc?) (string=? t "message_stop") (not (ps-stop-reason ps)))
       (ps-stop-reason-set! ps "message_stop"))
      ((string=? t "content_block_start")
       (let* ((idx (json-alist-ref obj "index" 0))
              (cb (json-alist-ref obj "content_block" '()))
              (ct (json-alist-ref cb "type" "")))
         (cond
           ((string=? ct "tool_use")
            (let ((raw-name (json-alist-ref cb "name" "")))
              (if (and cc? cs (not (and (string? raw-name) (equal? raw-name (cs-expected-tool cs)))))
                  (ps-fail-claude! ps "Unexpected Claude Code content: tool call")
                  (ps-ensure-tool-block! ps idx
                                         (json-alist-ref cb "id" "")
                                         (strip-claude-tool-prefix raw-name)))))
           ((string=? ct "text")
            (ps-emit-text! ps (json-alist-ref cb "text" "")))
           ((string=? ct "thinking")
            (let ((init-th (json-alist-ref cb "thinking" "")))
              (ps-ensure-thinking-block! ps idx)
              (ps-append-thinking-text! ps idx init-th)
              (ps-emit-thinking! ps init-th)))
           ((string=? ct "redacted_thinking")
            (ps-add-redacted-thinking! ps idx (json-alist-ref cb "data" "")))
           (cc?
            (ps-fail-claude! ps (string-append "Unexpected Claude Code content: "
                                               (or (json-alist-ref cb "name" #f) ct)))))))
      ((string=? t "content_block_delta")
       (let* ((idx (json-alist-ref obj "index" 0))
              (d (json-alist-ref obj "delta" '()))
              (dt (json-alist-ref d "type" "")))
         (cond
           ((string=? dt "text_delta")
            (ps-emit-text! ps (json-alist-ref d "text" "")))
           ((string=? dt "thinking_delta")
            (let ((th (json-alist-ref d "thinking" "")))
              (ps-append-thinking-text! ps idx th)
              (ps-emit-thinking! ps th)))
           ((string=? dt "signature_delta")
            (ps-append-thinking-sig! ps idx (json-alist-ref d "signature" "")))
           ((string=? dt "input_json_delta")
            (ps-append-tool-args! ps idx (json-alist-ref d "partial_json" ""))))))
      ((string=? t "message_delta")
       (let ((reason (json-alist-ref (json-alist-ref obj "delta" '()) "stop_reason" #f)))
         (when (string? reason)
           (if (and cc?
                    (not (member reason '("tool_use" "end_turn" "stop_sequence" "refusal"
                                          "max_tokens" "model_context_window_exceeded"))))
               (ps-fail-claude! ps (string-append "Unexpected Claude stop reason: " reason))
               (ps-stop-reason-set! ps reason))))))))

;; OpenRouter's reasoning_details. The pieces of one detail have its type and index, and continue
;; these texts of it, which are lists of chunks until the end.
(define *detail-texts* '("text" "summary" "data" "signature"))

(define (detail-merge detail piece)
  (let loop ((fields piece) (acc detail))
    (if (null? fields)
        acc
        (let* ((key (caar fields)) (val (cdar fields))
               (text? (member key *detail-texts*))
               (old (assoc key acc)))
          (loop (cdr fields)
                (cond
                  ((if text? (not (string? val)) (eq? val 'null)) acc)
                  (old (map (lambda (p) (if (eq? p old) (cons key (if text? (cons val (cdr p)) val)) p)) acc))
                  (else (append acc (list (cons key (if text? (list val) val)))))))))))

(define (detail-join detail)
  (map (lambda (p) (if (member (car p) *detail-texts*) (cons (car p) (string-concat-rev (cdr p))) p))
       detail))

(define (ps-append-details! ps details)
  (let ((v (ps-ensure-thinking-block! ps "reasoning_details" (vector 'details '()))))
    (for-each
     (lambda (piece)
       (let* ((key (cons (json-alist-ref piece "type" #f) (json-alist-ref piece "index" #f)))
              (old (assoc key (vector-ref v 1))))
         (if old
             (set-cdr! old (detail-merge (cdr old) piece))
             (vector-set! v 1 (append (vector-ref v 1) (list (cons key (detail-merge '() piece))))))))
     (filter json-object? (vector->list details)))))

(define (ps-handle-openai-chat-json! ps obj)
  (let ((u (json-alist-ref obj "usage" #f)))
    (when (and u (json-object? u))
      (let* ((pt (json-alist-ref u "prompt_tokens" 0))
             (ct (json-alist-ref u "completion_tokens" 0))
             (details (json-alist-ref u "prompt_tokens_details" '()))
             (cached (if (json-object? details) (json-alist-ref details "cached_tokens" 0) 0)))
        (when (number? pt) (ps-in-tok-set! ps pt))
        (when (number? cached) (ps-cached-tok-set! ps cached))
        (when (number? ct) (ps-out-tok-set! ps ct))
        (let ((cost (json-alist-ref u "cost" #f)))       ; OpenRouter says what it charged
          (when (number? cost) (ps-cost-set! ps cost))))))
  (let ((choices (json-alist-ref obj "choices" #f)))
    (when (and (vector? choices) (> (vector-length choices) 0))
      (let* ((c0 (vector-ref choices 0))
             (reason (json-alist-ref c0 "finish_reason" #f))
             (delta (or (json-alist-ref c0 "delta" #f)
                        (json-alist-ref c0 "message" #f))))
        (when (string? reason) (ps-stop-reason-set! ps reason))
        (when (and delta (json-object? delta))
          (let* ((txt (json-alist-ref delta "content" #f))
                 (field (if (string? (json-alist-ref delta "reasoning_content" #f)) "reasoning_content" "reasoning"))
                 (rsn (json-alist-ref delta field #f))
                 (details (json-alist-ref delta "reasoning_details" #f))
                 (tcs (json-alist-ref delta "tool_calls" #f)))
            (cond
              ((and (vector? details) (> (vector-length details) 0))   ; they have the plain field in them
               (ps-append-details! ps details))
              ((and (string? rsn) (> (string-length rsn) 0))
               (let ((v (ps-ensure-thinking-block! ps field (vector 'field '()))))
                 (vector-set! v 1 (cons rsn (vector-ref v 1))))))
            (when (string? rsn) (ps-emit-thinking! ps rsn))
            (when (string? txt) (ps-emit-text! ps txt))
            (when (vector? tcs)
              (do ((i 0 (+ i 1)))
                  ((= i (vector-length tcs)))
                (let* ((tc (vector-ref tcs i))
                       (idx (or (json-alist-ref tc "index" #f) i))
                       (id (json-alist-ref tc "id" ""))
                       (fn (json-alist-ref tc "function" '()))
                       (name (if (json-object? fn) (json-alist-ref fn "name" "") ""))
                       (args (if (json-object? fn) (json-alist-ref fn "arguments" "") "")))
                  (ps-ensure-tool-block! ps idx id name)
                  (ps-append-tool-args! ps idx args))))))))))

;; A Responses stream puts the same status and usage in its final event as a plain JSON response.
(define (ps-finish-responses! ps resp status)
  (let ((u (json-alist-ref resp "usage" #f)))
    (cond
      ((equal? status "response.completed") (ps-stop-reason-set! ps status))
      ((member status '("response.failed" "failed"))
       (ps-stop-reason-set! ps "response.failed")
       (let ((msg (json-alist-ref (json-alist-ref resp "error" #f) "message" #f)))
         (when (string? msg) (ps-error-set! ps msg))))
      ((member status '("response.incomplete" "incomplete"))
       (let ((reason (json-alist-ref (json-alist-ref resp "incomplete_details" #f) "reason" #f)))
         (ps-stop-reason-set! ps (if (member reason '("max_output_tokens" "content_filter"))
                                     reason "response.incomplete")))))
    (when (json-object? u)
      (let ((it (json-alist-ref u "input_tokens" 0))
            (ot (json-alist-ref u "output_tokens" 0))
            (cached (json-alist-ref (json-alist-ref u "input_tokens_details" #f) "cached_tokens" 0)))
        (when (number? it) (ps-in-tok-set! ps it))
        (when (number? cached) (ps-cached-tok-set! ps cached))
        (when (number? ot) (ps-out-tok-set! ps ot))))))

(define (responses-text-parts item type)
  (let ((content (json-alist-ref item "content" #f)))
    (if (vector? content)
        (filter-map (lambda (part)
                      (let ((text (json-alist-ref part "text" #f)))
                        (and (equal? (json-alist-ref part "type" #f) type)
                             (string? text) (> (string-length text) 0) text)))
                    (vector->list content))
        '())))

(define (ps-handle-openai-responses-json! ps obj)
  (let ((t (json-alist-ref obj "type" "")))
    (cond
      ((string=? t "response.output_text.delta")
       (ps-emit-text! ps (json-alist-ref obj "delta" "")))
      ((or (string=? t "response.reasoning_summary_text.delta")
           (string=? t "response.reasoning_text.delta")
           (string=? t "response.reasoning.delta"))
       (ps-emit-thinking! ps (json-alist-ref obj "delta" "")))
      ((string=? t "response.output_item.added")
       (let ((item (json-alist-ref obj "item" '()))
             (idx (json-alist-ref obj "output_index" 0)))
         (when (and (json-object? item) (string=? (json-alist-ref item "type" "") "function_call"))
           (ps-ensure-tool-block! ps idx
                                  (or (json-alist-ref item "call_id" #f) (json-alist-ref item "id" ""))
                                  (json-alist-ref item "name" ""))
           (let ((args (json-alist-ref item "arguments" "")))
             (when (and (string? args) (> (string-length args) 0))
               (ps-append-tool-args! ps idx args))))))
      ;; Kept without the id: an item with one is refused when an edit removes the item after it
      ((string=? t "response.output_item.done")
       (let* ((item (json-alist-ref obj "item" #f))
              (type (json-alist-ref item "type" #f)))
         (when (or (equal? type "message")
                   (and (equal? type "reasoning")
                        (or (string? (json-alist-ref item "encrypted_content" #f))
                            (pair? (responses-text-parts item "reasoning_text")))))
           (ps-thinking-blocks-set! ps
             (append (ps-thinking-blocks ps)
                     (list (cons (json-alist-ref obj "output_index" 0)
                                 (vector 'item (filter (lambda (p) (not (string=? (car p) "id"))) item)))))))))
      ((string=? t "response.function_call_arguments.delta")
       (let ((idx (json-alist-ref obj "output_index" 0)))
         (ps-append-tool-args! ps idx (json-alist-ref obj "delta" ""))))
      ((member t '("response.completed" "response.incomplete" "response.failed"))
       (ps-finish-responses! ps (json-alist-ref obj "response" #f) t)))))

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

;; An error the provider sent in place of an answer: an object with a message or, from
;; some servers, the message itself.
(define (ps-note-error! ps obj)
  (let ((e (json-alist-ref obj "error" #f)))
    (when (or (equal? (json-alist-ref obj "type" #f) "error")
              (pair? e)
              (and (string? e) (> (string-length e) 0)))
      (ps-stop-reason-set! ps "error")
      (let ((msg (if (string? e)
                     e
                     (or (json-alist-ref e "message" #f) (json-alist-ref obj "message" #f)))))
        (when (string? msg) (ps-error-set! ps msg))))))

(define (ps-process-sse-line! ps raw-line)
  (let ((line (str-trim-right raw-line)))
    (if (eq? (ps-proto ps) 'claude-code)
        (when (> (string-length line) 0)
          (ps-handle-claude-code-line! ps line))
        (cond
          ((str-prefix? "__COLLAR_HTTP_STATUS__:" line)
           ;; "503 20", or "200 " without the header; a curl older than 7.84 prints the header's name
           (let* ((words (string-split (substring line (string-length "__COLLAR_HTTP_STATUS__:")) " "))
                  (code (and (pair? words) (string->number (car words))))
                  (after (and (pair? words) (pair? (cdr words)) (string->number (cadr words)))))
             (when code (ps-http-status-set! ps code))
             (when (and (exact-integer? after) (>= after 0)) (ps-retry-after-set! ps after))))
          ((or (str-prefix? "event:" line) (str-prefix? ":" line)) #f)
          ((str-prefix? "data:" line)
           (let ((payload (str-trim (substring line 5))))
             (when (and (string=? payload "[DONE]") (eq? (ps-proto ps) 'openai-chat)
                        (not (ps-stop-reason ps)))
               (ps-stop-reason-set! ps "[DONE]"))
             (unless (or (string=? payload "") (string=? payload "[DONE]"))
               (let ((obj (json-parse-safe payload)))
                 (when (and (eq? (ps-proto ps) 'gemini) (not (json-object? obj)))
                   (ps-note-error! ps '(("error" . "Invalid Gemini stream event."))))
                 (when (and obj (json-object? obj))
                   (unless (member (json-alist-ref obj "type" #f) '("ping" "keepalive"))
                     (ps-last-data-set! ps (now-ms)))
                   (case (ps-proto ps)
                     ((gemini)                 (ps-handle-gemini-json! ps obj))
                     ((anthropic)              (ps-handle-anthropic-json! ps obj))
                     ((openai-responses codex) (ps-handle-openai-responses-json! ps obj))
                     (else                     (ps-handle-openai-chat-json! ps obj)))
                   (ps-note-error! ps obj))))))
          (else
           ;; Retain raw non-SSE lines for non-streaming JSON or HTTP error diagnosis
           (when (> (string-length line) 0)
             (ps-raw-acc-set! ps (cons line (ps-raw-acc ps)))))))))

;; Handle non-streaming full JSON response if server ignored stream or returned error.
(define (ps-finalize-non-sse! ps)
  (when (and (null? (ps-text-acc ps))
             (null? (ps-tool-blocks ps))
             (pair? (ps-raw-acc ps))
             (>= (ps-http-status ps) 200)
             (< (ps-http-status ps) 300))
    (let ((obj (json-parse-safe (str-join (reverse (ps-raw-acc ps)) "\n"))))
      (when (and obj (json-object? obj))
        (case (ps-proto ps)
          ((gemini) (ps-handle-gemini-json! ps obj))
          ((anthropic)
           (ps-stop-reason-set! ps (json-alist-ref obj "stop_reason" #f))
           (let ((content (json-alist-ref obj "content" #()))
                 (u (json-alist-ref obj "usage" '())))
             (when (vector? content)
               (do ((i 0 (+ i 1))) ((= i (vector-length content)))
                 (let* ((b (vector-ref content i))
                        (bt (json-alist-ref b "type" "")))
                   (cond
                     ((string=? bt "text") (ps-emit-text! ps (json-alist-ref b "text" "")))
                     ((string=? bt "thinking") (ps-emit-thinking! ps (json-alist-ref b "thinking" "")))
                     ((string=? bt "tool_use")
                      (ps-ensure-tool-block! ps i (json-alist-ref b "id" "") (json-alist-ref b "name" ""))
                      (ps-append-tool-args! ps i (json->string (json-alist-ref b "input" '()))))))))
             (ps-apply-anthropic-usage! ps u)))
          ((openai-responses codex)
           (ps-finish-responses! ps obj (json-alist-ref obj "status" #f))
           (let ((output (json-alist-ref obj "output" #())))
             (when (vector? output)
               (do ((i 0 (+ i 1))) ((= i (vector-length output)))
                 (let* ((it (vector-ref output i))
                        (tp (json-alist-ref it "type" "")))
                   (ps-handle-openai-responses-json! ps `(("type" . "response.output_item.done")
                                                          ("output_index" . ,i) ("item" . ,it)))
                   (cond
                     ((string=? tp "message")
                      (for-each (lambda (s) (ps-emit-text! ps s)) (responses-text-parts it "output_text")))
                     ((string=? tp "reasoning")
                      (for-each (lambda (s) (ps-emit-thinking! ps s)) (responses-text-parts it "reasoning_text")))
                     ((string=? tp "function_call")
                      (ps-ensure-tool-block! ps i (json-alist-ref it "call_id" "") (json-alist-ref it "name" ""))
                      (ps-append-tool-args! ps i (json-alist-ref it "arguments" "{}")))))))))
          (else
           (ps-handle-openai-chat-json! ps obj)))
        (unless (ps-stop-reason ps) (ps-stop-reason-set! ps "json"))
        (ps-note-error! ps obj)))))

(define (ps-interrupt! ps message)
  (ps-interrupted?-set! ps #t)
  (ps-error-set! ps message))

(define (ws-in-flight? ps)
  (and ps (ps-ws ps)
       (let ((state (ws-state (ps-ws ps))))
         (or (eq? state 'pending) (string? state)))))

;; One nonblocking, atomic pipe write. Longer pastes stay in the ordinary queue.
(define (ws-steer! ps text)
  (let* ((ws (ps-ws ps))
         (line (string-append
                (json->string `(("type" . "response.steer") ("previous_response_id" . ,(ws-id ws))
                                ("input" . ,text))) "\n")))
    (ws-state-set! ws
      (if (and (<= (string-length line) (foreign-value "PIPE_BUF" int))
               (= (fd-write-nb (ps-relay-wfd ps) line 0) (string-length line)))
          'pending 'refused))))

;; The first record is the upgrade status. Only an upgrade failure is safe to
;; replay over HTTP without going through the interrupted-stream retry budget.
(define (ps-ws-message! ps payload)
  (let ((ws (ps-ws ps)))
    (define (invalid)
      (ps-interrupt! ps "Invalid Responses WebSocket event.")
      (prov-abort! ps))
    (if (zero? (ps-http-status ps))
        (let ((code (string->number payload)))
          (cond ((eqv? code 101) (ps-http-status-set! ps 200))
                ((and (exact-integer? code) (<= 400 code 599))
                 (ps-http-status-set! ps code)
                 (prov-abort! ps))
                (else (invalid))))
        (let* ((obj (json-parse-safe payload))
               (kind (json-alist-ref obj "type" #f))
               (resp (json-alist-ref obj "response" #f))
               (id (json-alist-ref resp "id" #f))
               (ignore? (member kind '("ping" "keepalive" "codex.response.metadata"))))
          (unless ignore? (ps-last-data-set! ps (now-ms)))
          (cond
            ((not (string? kind)) (invalid))
            (ignore? #f)
            ((equal? kind "response.created")
             (cond
               ((or (not (string? id)) (equal? id "") (equal? id (ws-id ws))) (invalid))
               ((not (ws-id ws)) (ws-id-set! ws id))
               ((and (string? (ws-state ws)) (ps-stop-reason ps))
                ((ws-continue ws) ps)
                (ps-text-acc-set! ps '())
                (ps-thinking-acc-set! ps '())
                (ps-thinking-blocks-set! ps '())
                (ps-stop-reason-set! ps #f)
                (ps-in-tok-set! ps 0)
                (ps-cached-tok-set! ps 0)
                (ps-out-tok-set! ps 0)
                (ws-state-set! ws 'ready)
                (ws-id-set! ws id))
               (else (invalid))))
            ((member kind '("response.steer.accepted" "response.steer.failed"))
             (let* ((steer (json-alist-ref obj "steer"))
                    (sid (json-alist-ref steer "id"))
                    (accepted? (equal? kind "response.steer.accepted")))
               (if (and (ws-id ws) (equal? (json-alist-ref steer "previous_response_id") (ws-id ws))
                        (string? sid) (not (equal? sid ""))
                        (or (eq? (ws-state ws) 'pending)
                            (and (not accepted?) (equal? (ws-state ws) sid))))
                   (ws-state-set! ws (if accepted? sid 'refused))
                   (invalid))))
            ((equal? kind "error") (ps-note-error! ps obj))
            ((or (ps-stop-reason ps) (and id (not (equal? id (ws-id ws))))
                 (and (member kind '("response.completed" "response.incomplete")) (not id))
                 (and (not (ws-id ws)) (not (equal? kind "response.failed")))) (invalid))
            (else
             (ps-handle-openai-responses-json! ps obj)
             (when (and (equal? kind "response.incomplete") (ws-in-flight? ps)
                        (null? (ps-tool-blocks ps))
                        (equal? (json-alist-ref (json-alist-ref resp "incomplete_details") "reason") "steered"))
               (ps-stop-reason-set! ps "steered"))
             (ps-note-error! ps obj)))
          ;; A tool call ends the chain. Leave the correction in the queue so
          ;; the normal steering path skips any unexecuted commands.
          (when (and (ps-stop-reason ps)
                     (or (not (ws-in-flight? ps)) (pair? (ps-tool-blocks ps))
                         (not (member (ps-stop-reason ps) '("response.completed" "steered")))))
            (prov-abort! ps))))))

;; Drain complete SSE lines or NUL-delimited WebSocket messages.
(define (prov-pump! ps)
  (let loop ()
    (cond
      ((or (ps-done? ps) (sys-term-signal)) (ps-done? ps))
      ((and (ps-idle-ms ps) (>= (- (now-ms) (ps-last-data ps)) (ps-idle-ms ps)))
       (unless (and (ps-ws ps) (ps-stop-reason ps))
         (ps-interrupt! ps "Provider stream timed out waiting for data."))
       (prov-abort! ps)
       #t)
      (else
       (let ((chunk (fd-read-nb (ps-fd ps) 16384)))
          (cond
            ((not chunk)
             ;; EOF
             (when (and (not (ps-ws ps)) (> (string-length (ps-line-buf ps)) 0))
               (ps-process-sse-line! ps (ps-line-buf ps))
               (ps-line-buf-set! ps ""))
             (fd-close! (ps-fd ps))
             (ps-fd-set! ps -1)
             (proc-reap! (ps-pid ps))
             (prov-cleanup-files! ps)
             (ps-finalize-non-sse! ps)
             ;; Never run a command assembled from a truncated response.
             (when (and (ps-idle-ms ps) (not (ps-stop-reason ps))
                        (or (<= 200 (ps-http-status ps) 299) (pair? (ps-tool-blocks ps))
                            (pair? (ps-text-acc ps))))
               (ps-interrupt! ps "Provider stream ended before the response was complete."))
             (ps-done?-set! ps #t)
             #t)
            ((string=? chunk "")
             #f)
            (else
             (let* ((before (ps-line-buf ps))
                    (combined (string-append before chunk)))
               (let next ((start 0) (from (string-length before)))
                 (let ((nl (and (not (ps-done? ps)) (str-index-of combined (if (ps-ws ps) "\x00" "\n") from))))
                   (cond
                     (nl
                      ((if (ps-ws ps) ps-ws-message! ps-process-sse-line!) ps (substring combined start nl))
                      (next (+ nl 1) (+ nl 1)))
                     (else
                      (ps-line-buf-set! ps (if (ps-done? ps) "" (substring combined start))))))))
             (loop))))))))

;; Extract finalized result from completed prov-stream.
;; Returns alist:
;;   ok?: bool, http-status: int, error: string|#f,
;;   text: string, thinking: string,
;;   tool-calls: list of (vector id name args-alist raw-args-str),
;;   usage: (vector in-tok cached-tok out-tok)
(define (prov-stream-result ps)
  (ps-check-claude-overage! ps)
  (let* ((status (ps-http-status ps))
         (reason (ps-stop-reason ps))
         (cs (ps-claude-state ps))
         (text (string-concat-rev (ps-text-acc ps)))
         (raw (str-join (reverse (ps-raw-acc ps)) "\n"))
         (err (cond
                ((ps-interrupted? ps) (ps-error ps))
                ((and cs (cs-error cs))
                 (cs-error cs))
                ((and (eq? (ps-proto ps) 'claude-code) cs
                      (or (not (cs-completed? cs)) (not reason)))
                 (cond
                   ((cs-rejected-limit cs)
                    (claude-format-quota-error raw (cs-rejected-limit cs)))
                   ((> (string-length (str-trim raw)) 0)
                    (str-trim raw))
                   (else
                    "Claude Code exited before completing the response.")))
                ((not (<= 200 status 299))
                 (if (> (string-length raw) 0)
                     (string-append "HTTP " (number->string status) ": " raw)
                     (string-append "HTTP " (number->string status) " (request failed)")))
                ((and (eq? (ps-proto ps) 'anthropic) (eqv? 0 (json-alist-ref (ps-request ps) "max_tokens"))
                      (equal? reason "max_tokens") (zero? (ps-out-tok ps)) (null? (ps-tool-blocks ps))) #f)
                ((member reason '("length" "max_tokens" "max_output_tokens" "model_context_window_exceeded"))
                 (string-append "Model reached its output limit"
                                (if (> (ps-out-tok ps) 0) (string-append " (" (number->string (ps-out-tok ps)) " tokens)") "")
                                ". Try a smaller task or lower the thinking level."))
                ((member reason '("content_filter" "error" "response.incomplete" "response.failed"))
                 (or (ps-error ps) (string-append "Provider stopped the response: " reason ".")))
                ((and (eq? (ps-proto ps) 'gemini) (not (equal? reason "STOP")))
                 "Gemini response ended before the finish reason.")
                ;; A disconnect between responses leaves the correction in the queue.
                ((and (ps-ws ps) (equal? reason "steered")) #f)
                ((and (null? (ps-tool-blocks ps)) (string=? (str-trim text) ""))
                 "Model returned no answer or command.")
                (else #f)))
         (tblocks (filter-map
                   (lambda (entry)
                     (let ((v (cdr entry)))
                       (cond
                         ((eq? (vector-ref v 0) 'item) (vector-ref v 1))
                         ((eq? (vector-ref v 0) 'field)
                          (cons (car entry) (string-concat-rev (vector-ref v 1))))
                         ((eq? (vector-ref v 0) 'details)
                          (cons (car entry)
                                (list->vector (map (lambda (d) (detail-join (cdr d))) (vector-ref v 1)))))
                         ((eq? (vector-ref v 0) 'redacted)
                          (let ((data (vector-ref v 1)))
                            (and (string? data) (> (string-length data) 0)
                                 `(("type" . "redacted_thinking") ("data" . ,data)))))
                         ((eq? (vector-ref v 0) 'thinking)
                          (let ((txt (string-concat-rev (vector-ref v 1)))
                                (sig (string-concat-rev (vector-ref v 2))))
                            (and (> (string-length sig) 0)
                                 `(("type" . "thinking")
                                   ("thinking" . ,txt)
                                   ("signature" . ,sig)))))
                         (else #f))))
                   (if (eq? (ps-proto ps) 'gemini) (reverse (ps-thinking-blocks ps)) (ps-thinking-blocks ps))))
         (tcs (map (lambda (entry)
                     (let* ((v (cdr entry))
                            (id (let ((s (vector-ref v 0)))
                                  (if (> (string-length s) 0)
                                      s
                                      (string-append "call_" (number->string (car entry))))))
                            (name (vector-ref v 1))
                            (raw (string-concat-rev (vector-ref v 2)))
                            (parsed (let ((p (json-parse-safe raw)))
                                      (if (and p (json-object? p)) p '()))))
                       (vector id name parsed raw)))
                   (ps-tool-blocks ps))))
    `((ok?             . ,(not err))
      (status          . ,status)
      (error           . ,err)
      (retry-after     . ,(ps-retry-after ps))
      (interrupted?    . ,(ps-interrupted? ps))
      (written         . ,(ps-written ps))
      (cache-ms        . ,(ps-cache-ms ps))
      (request         . ,(ps-request ps))
      (text            . ,text)
      (thinking        . ,(string-concat-rev (ps-thinking-acc ps)))
      (thinking-blocks . ,tblocks)
      (tool-calls      . ,tcs)
      (usage           . ,(vector (ps-in-tok ps) (ps-cached-tok ps) (ps-out-tok ps) (ps-cost ps))))))

;; HTTP errors and broken streams have independent counts but share one wait budget.
(define-record-type retries
  (make-retries requests streams connections waited)
  retries?
  (requests retry-requests retry-requests-set!)
  (streams retry-streams retry-streams-set!)
  (connections retry-connections retry-connections-set!)
  (waited retry-waited retry-waited-set!))

(define (prov-retry! cfg state res)
  (let* ((status (cdr (assoc 'status res)))
         (err (cdr (assoc 'error res)))
         (text (if (string? err) (string-downcase err) ""))
         (asked (sexp-ref res 'retry-after))
         (says? (lambda (words) (any (lambda (w) (str-contains? text w)) words)))
         (stream? (or (sexp-ref res 'interrupted?)
                      (and (<= 200 status 299) (says? '("overloaded")))))
         (connection? (and (= status 0) (not stream?)
                           (says? '("curl: (6)" "curl: (7)" "curl: (16)" "curl: (28)" "curl: (35)"
                                    "curl: (52)" "curl: (55)" "curl: (56)" "curl: (92)"))))
         (unlimited? (and connection? (cfg-unbounded? cfg)))
         (limit (cond (unlimited? #f) (stream? (cfg-stream-retries cfg)) (else (cfg-request-retries cfg))))
         (n (cond (unlimited? (retry-connections state)) (stream? (retry-streams state))
                  (else (retry-requests state))))
         (seconds (if asked (max 1 asked) (expt 2 (+ 1 (min 4 n)))))
         (total (+ (retry-waited state) seconds)))
    (and err (or stream? connection? (memv status '(408 429 500 502 503 504 529)))
         (not (says? '("quota" "usage limit" "billing" "credit")))
         (or (not limit) (< n limit)) (<= seconds 60)
         (or (not (cfg-retry-budget-s cfg)) (<= total (cfg-retry-budget-s cfg)))
         (begin
           (retry-waited-set! state total)
           (cond (unlimited? (retry-connections-set! state (+ n 1)))
                 (stream? (retry-streams-set! state (+ n 1)))
                 (else (retry-requests-set! state (+ n 1))))
           (cons (* 1000 seconds)
                 (string-append "trying again in " (number->string seconds) " s ("
                                (if unlimited? "connection " (if stream? "stream " ""))
                                (number->string (+ n 1))
                                (if limit (string-append " of " (number->string limit)) "") ")"))))))

;; Wait for one complete response in headless mode.
(define (prov-run-sync! cfg proto base-url api-key req-obj work-dir #!key (extra-headers '()))
  (handle-exceptions exn
    `((ok?             . #f)
      (status          . 0)
      (error           . ,(condition->message exn))
      (text            . "")
      (thinking        . "")
      (thinking-blocks . ())
      (tool-calls      . ())
      (usage           . #(0 0 0 #f)))
    (let ((ps (prov-start-stream! proto base-url api-key req-obj work-dir extra-headers: extra-headers idle-s: (cfg-idle-s cfg)))
          (fds (make-s32vector 1 0))
          (evs (make-s32vector 1 POLLIN))
          (revs (make-s32vector 1 0)))
      (let loop ()
        (cond ((prov-pump! ps) (prov-stream-result ps))
              ((sys-term-signal) (prov-abort! ps) #f)
              (else
               (s32vector-set! fds 0 (ps-fd ps))
               (sys-poll fds evs revs 1 100)
               (loop)))))))

;;; ---------------------------------------------------------------------------
;;; Hidden internal helpers for `claude-code` subscription transport:
;;;   `collar _inert-tool <tools.json>` — advertises strictly 1 tool, denies calls
;;;   `collar _claude-relay <token> <history.json> [overage-flag] [origin]`
;;;     — loopback Anthropic history + prompt-cache relay with overage abort
;;; ---------------------------------------------------------------------------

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

(define (claude-strip-cache-control block)
  (if (json-object? block)
      (filter (lambda (p) (not (string=? (car p) "cache_control"))) block)
      block))

(define (claude-block-list val)
  (if (vector? val) (vector->list val) '()))

;; Collar's history replaces Claude Code's. Claude Code gets only the first user
;; message and puts its own context in front of it (environment, model, account
;; email, date). That copy replaces Collar's first user message so the context
;; stays in the cached prefix. A cache breakpoint goes at the end of the last
;; two user messages (within the API's four-breakpoint limit).
(define (claude-with-history native history-vec)
  (let* ((native-msgs (claude-block-list (json-alist-ref native "messages" #())))
         (cache
          (let loop ((ms native-msgs) (found #f))
            (if (null? ms)
                (or found '(("type" . "ephemeral")))
                (let* ((m (car ms))
                       (bs (if (json-object? m) (claude-block-list (json-alist-ref m "content" #())) '()))
                       (next (let bloop ((xs bs) (f found))
                               (if (null? xs)
                                   f
                                   (let* ((b (car xs))
                                          (cc (and (json-object? b) (json-alist-ref b "cache_control" #f))))
                                     (bloop (cdr xs) (if (and cc (json-object? cc)) cc f)))))))
                  (loop (cdr ms) next)))))
         (existing-cc
          (length
           (filter (lambda (b) (and (json-object? b) (assoc "cache_control" b)))
                   (append (claude-block-list (json-alist-ref native "system" #()))
                           (claude-block-list (json-alist-ref native "tools" #()))))))
         (spare0 (max 0 (min 2 (- 4 existing-cc))))
         (hist-list (vector->list history-vec))
         (opening (let loop ((xs hist-list) (i 0))
                    (cond ((null? xs) #f)
                          ((and (json-object? (car xs))
                                (equal? (json-alist-ref (car xs) "role" #f) "user"))
                           i)
                          (else (loop (cdr xs) (+ i 1))))))
         (rendered (if (and (pair? native-msgs) (json-object? (car native-msgs)))
                       (map claude-strip-cache-control
                            (claude-block-list (json-alist-ref (car native-msgs) "content" #())))
                       '()))
         (replaced
          (let loop ((xs hist-list) (i 0) (acc '()))
            (if (null? xs)
                (reverse acc)
                (let* ((m (car xs))
                       (m2 (if (and opening (= i opening) (pair? rendered))
                               (cons (cons "content" (list->vector rendered))
                                     (filter (lambda (p) (not (string=? (car p) "content"))) m))
                               m)))
                  (loop (cdr xs) (+ i 1) (cons m2 acc))))))
         (marked
          (let loop ((xs (reverse replaced)) (spare spare0) (acc '()))
            (if (null? xs)
                acc
                (let ((m (car xs)))
                  (if (and (> spare 0)
                           (json-object? m)
                           (equal? (json-alist-ref m "role" #f) "user")
                           (vector? (json-alist-ref m "content" #f))
                           (> (vector-length (json-alist-ref m "content" #())) 0))
                      (let* ((cvec (json-alist-ref m "content" #()))
                             (n (vector-length cvec))
                             (last-b (vector-ref cvec (- n 1)))
                             (marked-b (if (json-object? last-b)
                                           (append (claude-strip-cache-control last-b)
                                                   (list (cons "cache_control" cache)))
                                           last-b))
                             (new-cvec (vector-copy cvec)))
                        (vector-set! new-cvec (- n 1) marked-b)
                        (let ((m2 (cons (cons "content" new-cvec)
                                        (filter (lambda (p) (not (string=? (car p) "content"))) m))))
                          (loop (cdr xs) (- spare 1) (cons m2 acc))))
                      (loop (cdr xs) spare (cons m acc))))))))
    (cons (cons "messages" (list->vector marked))
          (filter (lambda (p) (not (string=? (car p) "messages"))) native))))

(define (decode-chunked-body raw)
  (let ((len (string-length raw)))
    (let loop ((i 0) (acc '()))
      (let ((eol (str-index-of raw "\r\n" i)))
        (if (not eol)
            #f
            (let* ((sz-str (let* ((s (str-trim (substring raw i eol)))
                                  (sc (str-index-of s ";")))
                             (if sc (substring s 0 sc) s)))
                   (sz (string->number sz-str 16)))
              (cond
                ((not sz) #f)
                ((= sz 0) (string-concat-rev acc))
                ((> (+ eol 2 sz 2) len) #f)
                (else (loop (+ eol 2 sz 2)
                            (cons (substring raw (+ eol 2) (+ eol 2 sz)) acc))))))))))

(define (relay-read-http-request cfd)
  (let ((fds (make-s32vector 1 cfd))
        (evs (make-s32vector 1 POLLIN))
        (revs (make-s32vector 1 0))
        (deadline (+ (now-ms) 15000))
        (max-hdr-bytes 262144)
        (max-body-bytes 67108864))
    (define (read-chunk)
      (let loop ()
        (if (>= (now-ms) deadline)
            #f
            (let ((c (fd-read-nb cfd 32768)))
              (cond
                ((not c) 'eof)
                ((string=? c "") (sys-poll fds evs revs 1 25) (loop))
                (else c))))))
    (let hdr-loop ((acc ""))
      (let* ((sep-rn (str-index-of acc "\r\n\r\n"))
             (sep-n  (str-index-of acc "\n\n"))
             (sep    (cond ((and sep-rn sep-n) (min sep-rn sep-n))
                           (sep-rn sep-rn)
                           (else sep-n)))
             (sep-len (if (and sep sep-rn (= sep sep-rn)) 4 2)))
        (if (not sep)
            (if (> (string-length acc) max-hdr-bytes)
                #f
                (let ((ch (read-chunk)))
                  (if (or (not ch) (eq? ch 'eof)) #f (hdr-loop (string-append acc ch)))))
            (let* ((hdr-str (substring acc 0 sep))
                   (body0 (substring acc (+ sep sep-len)))
                   (lines (str-split-lines hdr-str))
                   (req-line (if (pair? lines) (car lines) ""))
                   (parts (string-split req-line " "))
                   (method (if (>= (length parts) 1) (car parts) "GET"))
                   (path (if (>= (length parts) 2) (cadr parts) "/"))
                   (hdrs (filter-map
                          (lambda (l)
                            (let ((col (str-index-of l ":")))
                              (and col (cons (string-downcase (str-trim (substring l 0 col)))
                                             (str-trim (substring l (+ col 1)))))))
                          (if (pair? lines) (cdr lines) '())))
                   (te-p (assoc "transfer-encoding" hdrs))
                   (chunked? (and te-p (str-contains? (string-downcase (cdr te-p)) "chunked")))
                   (cl-p (assoc "content-length" hdrs))
                   (clen (if cl-p (or (string->number (cdr cl-p)) 0) 0)))
              (cond
                ((> clen max-body-bytes) #f)
                (chunked?
                 (let cloop ((chunks (if (> (string-length body0) 0) (list body0) '()))
                             (tot (string-length body0)))
                   (let* ((joined (string-concat-rev chunks))
                          (dec (decode-chunked-body joined)))
                     (cond
                       (dec (vector method path hdrs dec))
                       ((> tot max-body-bytes) #f)
                       (else
                        (let ((ch (read-chunk)))
                          (if (or (not ch) (eq? ch 'eof))
                              (vector method path hdrs joined)
                              (cloop (cons ch chunks) (+ tot (string-length ch))))))))))
                (else
                 (let body-loop ((chunks (if (> (string-length body0) 0) (list body0) '()))
                                 (tot (string-length body0)))
                   (if (>= tot clen)
                       (let ((full (string-concat-rev chunks)))
                         (vector method path hdrs (substring full 0 clen)))
                       (let ((ch (read-chunk)))
                         (if (or (not ch) (eq? ch 'eof))
                             (vector method path hdrs (string-concat-rev chunks))
                             (body-loop (cons ch chunks) (+ tot (string-length ch)))))))))))))))

;; Parse HTTP/1.1 response status + headers from curl -i output, skipping any 1xx interim headers.
;; Returns (vector status-line code hdrs-alist remaining-body) or #f if headers are incomplete.
(define (relay-extract-response-head raw)
  (let loop ((s raw))
    (let* ((sep-rn (str-index-of s "\r\n\r\n"))
           (sep-n  (str-index-of s "\n\n"))
           (sep    (cond ((and sep-rn sep-n) (min sep-rn sep-n))
                         (sep-rn sep-rn)
                         (else sep-n)))
           (slen   (if (and sep sep-rn (= sep sep-rn)) 4 2)))
      (if (not sep)
          #f
          (let* ((hdr-str (substring s 0 sep))
                 (rest (substring s (+ sep slen)))
                 (lines (str-split-lines hdr-str))
                 (status-line (if (pair? lines) (str-trim-right (car lines)) "HTTP/1.1 502 Bad Gateway"))
                 (parts (string-split status-line " "))
                 (code (if (>= (length parts) 2) (or (string->number (cadr parts)) 502) 502)))
            (if (and (>= code 100) (< code 200) (not (= code 101)))
                (loop rest)
                (let ((hdrs (filter-map
                             (lambda (l)
                               (let ((col (str-index-of l ":")))
                                 (and col (cons (string-downcase (str-trim (substring l 0 col)))
                                                (str-trim (substring l (+ col 1)))))))
                             (if (pair? lines) (cdr lines) '()))))
                  (vector status-line code hdrs rest))))))))

(define (relay-write-chunk! cfd data)
  (if (= (string-length data) 0)
      #t
      (fd-write-all! cfd (string-append (number->string (string-length data) 16) "\r\n" data "\r\n"))))

(define (relay-close-stream! st kill-curl?)
  (let ((cfd (vector-ref st 0))
        (cpid (vector-ref st 1))
        (rfd (vector-ref st 2))
        (cfg-p (vector-ref st 7))
        (req-p (vector-ref st 8)))
    (when (> cpid 0)
      (when kill-curl? (proc-kill-group! cpid SIGKILL))
      (let wait ((i 0))
        (unless (or (proc-wait-nb cpid) (>= i 5))
          (sleep-ms 5)
          (wait (+ i 1))))
      (vector-set! st 1 -1))
    (when (>= rfd 0) (fd-close! rfd) (vector-set! st 2 -1))
    (when (>= cfd 0) (fd-close! cfd) (vector-set! st 0 -1))
    (when (and (string? cfg-p) (file-exists? cfg-p)) (handle-exceptions _ #f (delete-file cfg-p)))
    (when (and (string? req-p) (file-exists? req-p)) (handle-exceptions _ #f (delete-file req-p)))))

;; Pump one active relay stream. Returns #t if still open, #f when completed/aborted.
(define (relay-pump-stream! st overage-path)
  (let ((cfd (vector-ref st 0))
        (rfd (vector-ref st 2))
        (is-gen? (vector-ref st 5)))
    (define (forward-head! parsed)
      (let* ((status-line (vector-ref parsed 0))
             (code (vector-ref parsed 1))
             (hdrs (vector-ref parsed 2))
             (body0 (vector-ref parsed 3))
             (rl-st (let ((p (assoc "anthropic-ratelimit-unified-status" hdrs)))
                      (and p (string-downcase (cdr p)))))
             (rl-ov (let ((p (assoc "anthropic-ratelimit-unified-overage-status" hdrs)))
                      (and p (string-downcase (cdr p))))))
        (if (and is-gen?
                 (equal? rl-st "rejected")
                 (and (string? rl-ov) (str-prefix? "allowed" rl-ov)))
            (begin
              (when (and (string? overage-path) (> (string-length overage-path) 0))
                (handle-exceptions _ #f (write-file-atomic! overage-path "overage\n" #o600)))
              (relay-close-stream! st #t)
              'closed)
            (let* ((no-body? (or (vector-ref st 6) (= code 204) (= code 304) (< code 200)))
                   (fwd-hdrs (filter (lambda (p)
                                       (not (member (car p)
                                                    '("transfer-encoding" "content-encoding"
                                                      "content-length" "connection" "keep-alive"))))
                                     hdrs))
                   (head-str (string-append
                              status-line "\r\n"
                              (string-concat
                               (map (lambda (kv) (string-append (car kv) ": " (cdr kv) "\r\n"))
                                    fwd-hdrs))
                              (if no-body? "" "transfer-encoding: chunked\r\n")
                              "connection: close\r\n\r\n")))
              (vector-set! st 6 no-body?)
              (vector-set! st 3 #t)
              (vector-set! st 4 "")
              (cond
                ((not (fd-write-all! cfd head-str))
                 (relay-close-stream! st #t)
                 'closed)
                (no-body?
                 (relay-close-stream! st #f)
                 'closed)
                ((and (> (string-length body0) 0) (not (relay-write-chunk! cfd body0)))
                 (relay-close-stream! st #t)
                 'closed)
                (else 'open))))))
    (let loop ()
      (let ((ch (fd-read-nb rfd 16384)))
        (cond
          ((not ch)
           ;; EOF from curl
           (when (not (vector-ref st 3))
             (let ((parsed (relay-extract-response-head (vector-ref st 4))))
               (when parsed (forward-head! parsed))))
           (when (and (>= (vector-ref st 0) 0) (vector-ref st 3) (not (vector-ref st 6)))
             (fd-write-all! (vector-ref st 0) "0\r\n\r\n"))
           (relay-close-stream! st #f)
           #f)
          ((string=? ch "")
           #t)
          ((vector-ref st 3)
           (if (relay-write-chunk! cfd ch)
               (loop)
               (begin (relay-close-stream! st #t) #f)))
          (else
           (let ((next-buf (string-append (vector-ref st 4) ch)))
             (if (> (string-length next-buf) 262144)
                 (begin (relay-close-stream! st #t) #f)
                 (begin
                   (vector-set! st 4 next-buf)
                   (let ((parsed (relay-extract-response-head next-buf)))
                     (if parsed
                         (if (eq? (forward-head! parsed) 'closed) #f (loop))
                         (loop))))))))))))

(define *relay-idle-ms* 900000)          ; how long no byte may move, like curl's --speed-time

(define (claude-relay-main args)
  (if (< (length args) 2)
      2
      (begin
        (sys-ignore-sigpipe!)
        (sys-install-term-flag!)
        (let* ((token (car args))
               (hist-path (cadr args))
               (overage-path (and (>= (length args) 3)
                                  (> (string-length (caddr args)) 0)
                                  (caddr args)))
               (raw-origin (if (and (>= (length args) 4) (> (string-length (list-ref args 3)) 0))
                               (list-ref args 3)
                               "https://api.anthropic.com"))
               (origin (if (str-suffix? "/" raw-origin)
                           (substring raw-origin 0 (- (string-length raw-origin) 1))
                           raw-origin))
               (prefix (string-append "/" token "/"))
               (hist-vec (or (json-parse-safe (or (read-file-string hist-path) "[]")) #()))
               (watch-stdin? (stdin-is-fifo?))
               (bound (tcp-listen-loopback 0)))
          (when watch-stdin? (fd-set-nonblock! 0))
          (if (not bound)
              1
              (let ((lfd (car bound))
                    (port (cdr bound))
                    (forwarded? #f)
                    (curl-bin (or (get-environment-variable "COLLAR_CURL") (sys-default-curl)))
                    (dir (or (pathname-directory hist-path) "/tmp"))
                    (streams '())
                    (seq 0)
                    (deadline (+ (now-ms) *relay-idle-ms*)))
                (display port) (newline) (flush-output)
                (define (accept-one!)
                  (let ((cfd (tcp-accept-nb lfd)))
                    (when (and cfd (not (eq? cfd 'error)))
                      (let ((req (relay-read-http-request cfd)))
                        (if (not req)
                            (fd-close! cfd)
                            (let* ((method (vector-ref req 0))
                                   (path (vector-ref req 1))
                                   (hdrs (vector-ref req 2))
                                   (body (vector-ref req 3)))
                              (if (not (str-prefix? prefix path))
                                  (begin
                                    (fd-write-all! cfd "HTTP/1.1 404 Not Found\r\nContent-Length: 0\r\nConnection: close\r\n\r\n")
                                    (fd-close! cfd))
                                  (let* ((up-path (substring path (+ (string-length token) 1)))
                                         (qpos (str-index-of up-path "?"))
                                         (clean-path (if qpos (substring up-path 0 qpos) up-path))
                                         (is-gen? (and (string=? method "POST") (string=? clean-path "/v1/messages"))))
                                    (if (and is-gen? forwarded?)
                                        (begin
                                          (fd-write-all! cfd "HTTP/1.1 409 Conflict\r\nContent-Length: 0\r\nConnection: close\r\n\r\n")
                                          (fd-close! cfd))
                                        (let* ((rewritten
                                                (if is-gen?
                                                    (let ((obj (json-parse-safe body)))
                                                      (if (and obj (json-object? obj))
                                                          (begin
                                                            (set! forwarded? #t)
                                                            (json->string (claude-with-history obj hist-vec)))
                                                          #f))
                                                    body)))
                                          (if (not rewritten)
                                              (fd-close! cfd)
                                              (let* ((s seq)
                                                     (_ (set! seq (+ seq 1)))
                                                     (tag (string-append "rl-" (number->string (sys-getpid)) "-" (number->string s)))
                                                     (cfg-p (make-pathname dir (string-append tag ".cfg")))
                                                     (req-p (make-pathname dir (string-append tag ".body")))
                                                     (fwd-hdrs (filter (lambda (p)
                                                                         (not (member (car p)
                                                                                      '("host" "connection" "content-length"
                                                                                        "accept-encoding" "transfer-encoding" "expect"))))
                                                                       hdrs))
                                                     (cfg-str (string-append
                                                               "url = \"" (curl-escape-cfg-val (string-append origin up-path)) "\"\n"
                                                               "header = \"Expect:\"\n"
                                                               (string-concat
                                                                (map (lambda (kv)
                                                                       (string-append "header = \""
                                                                                      (curl-escape-cfg-val (car kv)) ": "
                                                                                      (curl-escape-cfg-val (cdr kv)) "\"\n"))
                                                                     fwd-hdrs)))))
                                                (write-file-atomic! cfg-p cfg-str #o600)
                                                (when (> (string-length rewritten) 0)
                                                  (write-file-atomic! req-p rewritten #o600))
                                                (let* ((argv (append (list curl-bin "--http1.1" "-sS" "-N" "--no-buffer" "-i"
                                                                           "--connect-timeout" "30"
                                                                           "--speed-limit" "1" "--speed-time" "900"
                                                                           "-X" method "-K" cfg-p)
                                                                     (if (> (string-length rewritten) 0)
                                                                         (list "--data-binary" (string-append "@" req-p))
                                                                         '())))
                                                       (cp (proc-spawn argv '() #f #f)))
                                                  (if (not cp)
                                                      (begin
                                                        (fd-close! cfd)
                                                        (when (file-exists? cfg-p) (handle-exceptions _ #f (delete-file cfg-p)))
                                                        (when (file-exists? req-p) (handle-exceptions _ #f (delete-file req-p))))
                                                      (set! streams
                                                            (cons (vector cfd (vector-ref cp 0) (vector-ref cp 1)
                                                                          #f "" is-gen? (string=? method "HEAD") cfg-p req-p)
                                                                  streams))))))))))))))))
                (let loop ()
                  (when (and (< (now-ms) deadline) (not (sys-term-signal)))
                    (let* ((n-fixed (if watch-stdin? 2 1))
                           (n-st (length streams))
                           (nfds (+ n-fixed n-st))
                           (fds (make-s32vector nfds 0))
                           (evs (make-s32vector nfds POLLIN))
                           (revs (make-s32vector nfds 0)))
                      (s32vector-set! fds 0 lfd)
                      (when watch-stdin? (s32vector-set! fds 1 0))
                      (let fill ((xs streams) (i n-fixed))
                        (when (pair? xs)
                          (s32vector-set! fds i (vector-ref (car xs) 2))
                          (fill (cdr xs) (+ i 1))))
                      (let ((r (sys-poll fds evs revs nfds 100)))
                        (when (> r 0) (set! deadline (+ (now-ms) *relay-idle-ms*)))
                        (when (and (not (sys-term-signal)) (>= r 0))
                          (let ((parent-gone?
                                 (and watch-stdin?
                                      (let ((rv (s32vector-ref revs 1)))
                                        (or (not (= 0 (bitwise-and rv (bitwise-ior POLLHUP POLLERR))))
                                            (and (not (= 0 (bitwise-and rv POLLIN)))
                                                 (not (fd-read-nb 0 64))))))))
                            (unless parent-gone?
                              (when (not (= 0 (bitwise-and (s32vector-ref revs 0) POLLIN)))
                                (accept-one!))
                              (set! streams
                                    (filter (lambda (st) (relay-pump-stream! st overage-path))
                                            streams))
                              (loop))))))))
                (for-each (lambda (st) (relay-close-stream! st #t)) streams)
                (fd-close! lfd)
                0))))))
