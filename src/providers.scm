;;;; providers.scm — Streaming HTTP/SSE client over lazy non-blocking curl,
;;;; plus Claude Code CLI relay transport.
;;;;
;;;; Protocols supported:
;;;;   - 'anthropic        (/v1/messages)
;;;;   - 'openai-chat      (/chat/completions — OpenAI, OpenRouter, local vLLM)
;;;;   - 'openai-responses (/responses)
;;;;   - 'codex            (ChatGPT backend-api/codex/responses)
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
(define (prov-endpoint-url proto base-url)
  (let ((b (if (str-suffix? "/" base-url)
               (substring base-url 0 (- (string-length base-url) 1))
               base-url)))
    (case proto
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

;;; Strictly 1 tool definition (the singular shell tool)
(define (prov-tool-schema proto shell-name)
  (let ((desc (string-append "Execute a command via " shell-name " in the working directory."))
        (schema `(("type" . "object")
                  ("properties"
                   . (("command"   . (("type" . "string")
                                      ("description" . "Shell command to execute")))
                      ("timeout_s" . (("type" . "integer")
                                      ("minimum" . 1)
                                      ("maximum" . 86400)
                                      ("description" . "Optional timeout in seconds (default 120)")))))
                  ("required" . #("command")))))
    (case proto
      ((anthropic)
       `(("name" . ,shell-name)
         ("description" . ,desc)
         ("input_schema" . ,schema)))
      ((claude-code)
       `(("name" . ,shell-name)
         ("description" . ,desc)
         ("inputSchema" . ,schema)))
      ((openai-responses codex)
       `(("type" . "function")
         ("name" . ,shell-name)
         ("description" . ,desc)
         ("parameters" . ,schema)))
      (else
       `(("type" . "function")
         ("function" . (("name" . ,shell-name)
                        ("description" . ,desc)
                        ("parameters" . ,schema))))))))

(define (anthropic-thinking-budget level)
  (cond
    ((not (string? level))      #f)
    ((string=? level "minimal") 1024)
    ((string=? level "low")     2048)
    ((string=? level "medium")  8192)
    ((string=? level "high")    16384)
    ((string=? level "xhigh")   24576)
    ((string=? level "max")     32768)
    (else                       #f)))

(define (responses-reasoning-effort level)
  (cond
    ((not (string? level))      #f)
    ((string=? level "off")     #f)
    ((string=? level "minimal") "low")
    ((string=? level "low")     "low")
    ((string=? level "medium")  "medium")
    ((string=? level "high")    "high")
    ((string=? level "xhigh")   "xhigh")
    ((string=? level "max")     "xhigh")
    (else                       #f)))

(define (deepseek-chat-template-model? model)
  (or (string=? model "DeepSeek-V4.1-Flash-TF")
      (string=? model "DeepSeek-V4.1-Flash-TF-Ablit")))

;;; Build JSON request payload for the active provider protocol.
;;; items-vec: vector of provider-native message/input objects.
(define (prov-build-request proto model system-prompt items-vec shell-name
                            #!key (provider #f) (thinking "off"))
  (let ((th (if (string? thinking) thinking "off"))
        (max-tokens 16384)
        (tools (vector (prov-tool-schema proto shell-name))))
    (case proto
      ((claude-code)
       `((model    . ,model)
         (system   . ,system-prompt)
         (messages . ,items-vec)
         (tools    . ,tools)
         (thinking . ,th)))
      ((anthropic)
       (let* ((budget (anthropic-thinking-budget th))
              (mtok (if budget (max max-tokens (+ budget 4096)) max-tokens)))
         (append
          `(("model" . ,model)
            ("max_tokens" . ,mtok)
            ("system" . ,system-prompt)
            ("messages" . ,items-vec)
            ("stream" . #t)
            ("tools" . ,tools))
          (if budget
              `(("thinking" . (("type" . "enabled") ("budget_tokens" . ,budget))))
              '()))))
      ((codex)
       (let ((eff (responses-reasoning-effort th)))
         (append
          `(("model" . ,model)
            ("instructions" . ,system-prompt)
            ("input" . ,items-vec)
            ("store" . #f)
            ("stream" . #t)
            ("tools" . ,tools))
          (if eff
              `(("reasoning" . (("effort" . ,eff) ("summary" . "auto"))))
              '()))))
      ((openai-responses)
       (let ((eff (responses-reasoning-effort th)))
         (append
          `(("model" . ,model)
            ("instructions" . ,system-prompt)
            ("input" . ,items-vec)
            ("max_output_tokens" . ,max-tokens)
            ("stream" . #t)
            ("tools" . ,tools))
          (if eff
              `(("reasoning" . (("effort" . ,eff) ("summary" . "auto"))))
              '()))))
      (else
       ;; openai-chat / openrouter
       (let* ((msgs (list->vector
                     (cons `(("role" . "system") ("content" . ,system-prompt))
                           (vector->list items-vec))))
              (reason-fields
               (cond
                 ((deepseek-chat-template-model? model)
                  (if (string=? th "off")
                      `(("chat_template_kwargs" . (("enable_thinking" . #f))))
                      (let ((eff (cond
                                   ((or (string=? th "minimal") (string=? th "low")) "low")
                                   ((or (string=? th "medium") (string=? th "high")) "high")
                                   (else "max"))))
                        `(("chat_template_kwargs" . (("enable_thinking" . #t)
                                                     ("reasoning_effort" . ,eff)))))))
                 ((equal? provider "openrouter")
                  (if (string=? th "off")
                      '()
                      `(("reasoning" . (("effort" . ,th))))))
                 ((not (string=? th "off"))
                  (let ((eff (cond
                               ((or (string=? th "minimal") (string=? th "low")) "low")
                               ((string=? th "medium") "medium")
                               (else "high"))))
                    `(("reasoning_effort" . ,eff))))
                 (else '()))))
         (append
          `(("model" . ,model)
            ("messages" . ,msgs)
            ("max_tokens" . ,max-tokens)
            ("stream" . #t)
            ("stream_options" . (("include_usage" . #t)))
            ("tools" . ,tools))
          reason-fields))))))

;;; Streaming request handle
(define-record-type prov-stream
  (make-prov-stream proto pid fd req-path cfg-path relay-pid extra-files
                    line-buf raw-acc text-acc thinking-acc
                    tool-blocks http-status stop-reason
                    in-tok cached-tok out-tok
                    on-text on-thinking done?)
  prov-stream?
  (proto        ps-proto)
  (pid          ps-pid)
  (fd           ps-fd           ps-fd-set!)
  (req-path     ps-req-path)
  (cfg-path     ps-cfg-path)
  (relay-pid    ps-relay-pid    ps-relay-pid-set!)
  (extra-files  ps-extra-files  ps-extra-files-set!)
  (line-buf     ps-line-buf     ps-line-buf-set!)
  (raw-acc      ps-raw-acc      ps-raw-acc-set!)
  (text-acc     ps-text-acc     ps-text-acc-set!)
  (thinking-acc ps-thinking-acc ps-thinking-acc-set!)
  ;; alist of (index . (vector id name args-acc-list))
  (tool-blocks  ps-tool-blocks  ps-tool-blocks-set!)
  (http-status  ps-http-status  ps-http-status-set!)
  (stop-reason  ps-stop-reason  ps-stop-reason-set!)
  (in-tok       ps-in-tok       ps-in-tok-set!)
  (cached-tok   ps-cached-tok   ps-cached-tok-set!)
  (out-tok      ps-out-tok      ps-out-tok-set!)
  (on-text      ps-on-text)
  (on-thinking  ps-on-thinking)
  (done?        ps-done?        ps-done?-set!))

(define (curl-escape-cfg-val s)
  (str-replace-all (str-replace-all s "\\" "\\\\") "\"" "\\\""))

(define (prov-cleanup-files! ps)
  (when (and (ps-relay-pid ps) (> (ps-relay-pid ps) 0))
    (proc-kill-group! (ps-relay-pid ps) SIGTERM)
    (proc-wait-nb (ps-relay-pid ps))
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

(define (prov-abort! ps)
  (when ps
    (when (>= (ps-fd ps) 0)
      (fd-close! (ps-fd ps))
      (ps-fd-set! ps -1))
    (when (> (ps-pid ps) 0)
      (proc-kill-group! (ps-pid ps) SIGTERM)
      (proc-wait-nb (ps-pid ps)))
    (prov-cleanup-files! ps)
    (ps-done?-set! ps #t)))

(define *claude-tool-prefix* "mcp__collar__")

(define (strip-claude-tool-prefix name)
  (if (str-prefix? *claude-tool-prefix* name)
      (substring name (string-length *claude-tool-prefix*))
      name))

;; Prefix historical tool_use names with mcp__collar__ for Claude Code relay.
(define (claude-prepare-history items-vec)
  (let* ((lst (vector->list items-vec))
         (mapped
          (map (lambda (msg)
                 (let ((role (json-alist-ref msg "role" ""))
                       (content (json-alist-ref msg "content" "")))
                   (cond
                     ((string? content)
                      `(("role" . ,role)
                        ("content" . ,(vector `(("type" . "text")
                                                ("text" . ,(if (> (string-length (str-trim content)) 0)
                                                               content ".")))))))
                     ((vector? content)
                      (let ((blocks
                             (map (lambda (b)
                                    (if (and (json-object? b)
                                             (equal? (json-alist-ref b "type" "") "tool_use"))
                                        (let ((nm (json-alist-ref b "name" "")))
                                          `(("type" . "tool_use")
                                            ("id" . ,(json-alist-ref b "id" ""))
                                            ("name" . ,(if (str-prefix? *claude-tool-prefix* nm)
                                                           nm
                                                           (string-append *claude-tool-prefix* nm)))
                                            ("input" . ,(json-alist-ref b "input" '()))))
                                        b))
                                  (vector->list content))))
                        `(("role" . ,role) ("content" . ,(list->vector blocks)))))
                     (else msg))))
               lst)))
    (list->vector mapped)))

;; Spawn Claude Code CLI stream with loopback history relay + inert tool server.
(define (prov-start-claude-code! req-obj work-dir on-text on-thinking)
  (let ((cbin (auth-find-bin "claude")))
    (unless cbin
      (error "claude-code: `claude` CLI not found on PATH (run `/login claude-code`)"))
    (let* ((seq (prov-next-seq!))
           (tag (string-append (number->string (sys-getpid)) "-" (number->string seq)))
           (sys-path (make-pathname work-dir (string-append "cc-sys-" tag ".md")))
           (tools-path (make-pathname work-dir (string-append "cc-tools-" tag ".json")))
           (hist-path (make-pathname work-dir (string-append "cc-hist-" tag ".json")))
           (model (cdr (assoc 'model req-obj)))
           (sys-str (cdr (assoc 'system req-obj)))
           (items-vec (cdr (assoc 'messages req-obj)))
           (tools-vec (cdr (assoc 'tools req-obj)))
           (thinking (cdr (assoc 'thinking req-obj)))
           (hist-vec (claude-prepare-history items-vec))
           (token (bytes->hex (sys-random-bytes 12)))
           (self-bin (self-exe-path)))
      (write-file-atomic! sys-path sys-str #o600)
      (write-file-atomic! tools-path (json->string tools-vec) #o600)
      (write-file-atomic! hist-path (json->string hist-vec) #o600)
      ;; Start tiny loopback relay (`collar _claude-relay <token> <hist-path>`)
      (let ((rproc (proc-spawn (list self-bin "_claude-relay" token hist-path) '() #f #f)))
        (unless rproc
          (error "claude-code: failed to start loopback relay"))
        (let* ((rpid (vector-ref rproc 0))
               (rfd (vector-ref rproc 1))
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
            (proc-kill-group! rpid SIGKILL)
            (proc-wait-nb rpid)
            (error "claude-code: relay failed to bind loopback port"))
          (let* ((relay-url (string-append "http://127.0.0.1:" (number->string rport) "/" token))
                 (mcp-cfg (json->string
                           `(("mcpServers" . (("collar" . (("command" . ,self-bin)
                                                          ("args" . ,(vector "_inert-tool" tools-path)))))))))
                 (eff (cond
                        ((string=? thinking "off") #f)
                        ((string=? thinking "minimal") "low")
                        ((string=? thinking "xhigh") "high")
                        (else thinking)))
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
                         ("CLAUDE_CODE_MAX_RETRIES" . "0"))
                       (if eff
                           `(("CLAUDE_CODE_EFFORT_LEVEL" . ,eff)
                             ("MAX_THINKING_TOKENS" . #f))
                           `(("CLAUDE_CODE_EFFORT_LEVEL" . #f)
                             ("MAX_THINKING_TOKENS" . "0")))))
                 (argv (append
                        (list cbin "-p" "--model" model)
                        (if eff (list "--effort" eff) '())
                        (list "--system-prompt-file" sys-path
                              "--input-format" "stream-json"
                              "--output-format" "stream-json"
                              "--verbose"
                              "--include-partial-messages"
                              "--tools" ""
                              "--permission-mode" "dontAsk"
                              "--strict-mcp-config"
                              "--mcp-config" mcp-cfg
                              "--setting-sources" ""
                              "--settings" "{\"disableAllHooks\":true}"
                              "--disable-slash-commands"
                              "--max-turns" "1"
                              "--no-session-persistence")))
                 (cproc (proc-spawn argv env #t #t)))
            (if (not cproc)
                (begin
                  (proc-kill-group! rpid SIGTERM)
                  (proc-wait-nb rpid)
                  (error "claude-code: failed to spawn claude CLI"))
                (let* ((cpid (vector-ref cproc 0))
                       (cfd (vector-ref cproc 1))
                       (cwfd (vector-ref cproc 2))
                       (first-user
                        (let loop ((i 0))
                          (if (>= i (vector-length hist-vec))
                              `(("role" . "user") ("content" . "Continue."))
                              (let ((m (vector-ref hist-vec i)))
                                (if (equal? (json-alist-ref m "role" "") "user")
                                    m
                                    (loop (+ i 1)))))))
                       (in-line (string-append
                                 (json->string `(("type" . "user") ("message" . ,first-user)))
                                 "\n")))
                  (fd-write-all! cwfd in-line)
                  (fd-close! cwfd)
                  (make-prov-stream 'claude-code cpid cfd #f #f rpid
                                    (list sys-path tools-path hist-path)
                                    "" '() '() '() '() 0 #f
                                    0 0 0
                                    on-text on-thinking #f)))))))))

;; Spawn non-blocking streaming request (curl SSE or Claude Code CLI).
(define (prov-start-stream! proto base-url api-key req-obj work-dir
                            #!key (on-text #f) (on-thinking #f) (extra-headers '()))
  (mkdir-p-mode! work-dir #o700)
  (if (eq? proto 'claude-code)
      (prov-start-claude-code! req-obj work-dir on-text on-thinking)
      (let* ((seq (prov-next-seq!))
             (pid (sys-getpid))
             (tag (string-append (number->string pid) "-" (number->string seq)))
             (req-path (make-pathname work-dir (string-append "req-" tag ".json")))
             (cfg-path (make-pathname work-dir (string-append "hdr-" tag ".cfg")))
             (url (prov-endpoint-url proto base-url))
             (auth-hdr
              (case proto
                ((anthropic)
                 (string-append
                  "header = \"x-api-key: " (curl-escape-cfg-val api-key) "\"\n"
                  "header = \"anthropic-version: 2023-06-01\"\n"))
                (else
                 (if (> (string-length api-key) 0)
                     (string-append "header = \"Authorization: Bearer " (curl-escape-cfg-val api-key) "\"\n")
                     ""))))
             (extra-hdr-str
              (apply string-append
                     (map (lambda (kv)
                            (string-append "header = \""
                                           (curl-escape-cfg-val (car kv)) ": "
                                           (curl-escape-cfg-val (cdr kv)) "\"\n"))
                          extra-headers)))
             (cfg-text
              (string-append
               "url = \"" (curl-escape-cfg-val url) "\"\n"
               "header = \"Content-Type: application/json\"\n"
               "header = \"Accept: text/event-stream, application/json\"\n"
               auth-hdr
               extra-hdr-str
               "write-out = \"\\n__COLLAR_HTTP_STATUS__:%{http_code}\\n\"\n"))
             (body-json (json->string req-obj))
             (curl-bin (or (get-environment-variable "COLLAR_CURL") (sys-default-curl))))
        (write-file-atomic! req-path body-json #o600)
        (write-file-atomic! cfg-path cfg-text #o600)
        (let ((proc (proc-spawn
                     (list curl-bin "-sS" "-N" "--no-buffer"
                           "--connect-timeout" "30"
                           "--max-time" "900"
                           "-X" "POST"
                           "-K" cfg-path
                           "--data-binary" (string-append "@" req-path))
                     '() #t #f)))
          (if (not proc)
              (begin
                (when (file-exists? req-path) (delete-file req-path))
                (when (file-exists? cfg-path) (delete-file cfg-path))
                (error "prov-start-stream!: failed to spawn curl"))
              (make-prov-stream proto (vector-ref proc 0) (vector-ref proc 1)
                                req-path cfg-path -1 '()
                                "" '() '() '() '() 0 #f
                                0 0 0
                                on-text on-thinking #f))))))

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

(define (ps-handle-anthropic-json! ps obj)
  (let ((t (json-alist-ref obj "type" "")))
    (cond
      ((string=? t "message_start")
       (let* ((msg (json-alist-ref obj "message" '()))
              (u (json-alist-ref msg "usage" '())))
         (when (json-object? u)
           (let ((in-t (json-alist-ref u "input_tokens" 0))
                 (cr (json-alist-ref u "cache_read_input_tokens" 0))
                 (cw (json-alist-ref u "cache_creation_input_tokens" 0))
                 (out-t (json-alist-ref u "output_tokens" 0)))
             (when (number? in-t) (ps-in-tok-set! ps (+ in-t (if (number? cr) cr 0) (if (number? cw) cw 0))))
             (when (number? cr) (ps-cached-tok-set! ps cr))
             (when (number? out-t) (ps-out-tok-set! ps out-t))))))
      ((string=? t "content_block_start")
       (let* ((idx (json-alist-ref obj "index" 0))
              (cb (json-alist-ref obj "content_block" '()))
              (ct (json-alist-ref cb "type" "")))
         (cond
           ((string=? ct "tool_use")
            (ps-ensure-tool-block! ps idx
                                   (json-alist-ref cb "id" "")
                                   (strip-claude-tool-prefix (json-alist-ref cb "name" ""))))
           ((string=? ct "text")
            (ps-emit-text! ps (json-alist-ref cb "text" "")))
           ((string=? ct "thinking")
            (ps-emit-thinking! ps (json-alist-ref cb "thinking" ""))))))
      ((string=? t "content_block_delta")
       (let* ((idx (json-alist-ref obj "index" 0))
              (d (json-alist-ref obj "delta" '()))
              (dt (json-alist-ref d "type" "")))
         (cond
           ((string=? dt "text_delta")
            (ps-emit-text! ps (json-alist-ref d "text" "")))
           ((string=? dt "thinking_delta")
            (ps-emit-thinking! ps (json-alist-ref d "thinking" "")))
           ((string=? dt "input_json_delta")
            (ps-append-tool-args! ps idx (json-alist-ref d "partial_json" ""))))))
      ((string=? t "message_delta")
       (let ((u (json-alist-ref obj "usage" '()))
             (reason (json-alist-ref (json-alist-ref obj "delta" '()) "stop_reason" #f)))
         (when (string? reason) (ps-stop-reason-set! ps reason))
         (when (json-object? u)
           (let ((out-t (json-alist-ref u "output_tokens" #f)))
             (when (number? out-t) (ps-out-tok-set! ps out-t)))))))))

(define (ps-handle-openai-chat-json! ps obj)
  (let ((u (json-alist-ref obj "usage" #f)))
    (when (and u (json-object? u))
      (let* ((pt (json-alist-ref u "prompt_tokens" 0))
             (ct (json-alist-ref u "completion_tokens" 0))
             (details (json-alist-ref u "prompt_tokens_details" '()))
             (cached (if (json-object? details) (json-alist-ref details "cached_tokens" 0) 0)))
        (when (number? pt) (ps-in-tok-set! ps pt))
        (when (number? cached) (ps-cached-tok-set! ps cached))
        (when (number? ct) (ps-out-tok-set! ps ct)))))
  (let ((choices (json-alist-ref obj "choices" #f)))
    (when (and (vector? choices) (> (vector-length choices) 0))
      (let* ((c0 (vector-ref choices 0))
             (reason (json-alist-ref c0 "finish_reason" #f))
             (delta (or (json-alist-ref c0 "delta" #f)
                        (json-alist-ref c0 "message" #f))))
        (when (string? reason) (ps-stop-reason-set! ps reason))
        (when (and delta (json-object? delta))
          (let ((txt (json-alist-ref delta "content" #f))
                (rsn (or (json-alist-ref delta "reasoning_content" #f)
                         (json-alist-ref delta "reasoning" #f)))
                (tcs (json-alist-ref delta "tool_calls" #f)))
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
      ((member status '("response.failed" "failed")) (ps-stop-reason-set! ps "response.failed"))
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

(define (ps-handle-openai-responses-json! ps obj)
  (let ((t (json-alist-ref obj "type" "")))
    (cond
      ((string=? t "response.output_text.delta")
       (ps-emit-text! ps (json-alist-ref obj "delta" "")))
      ((or (string=? t "response.reasoning_summary_text.delta")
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
      ((string=? t "response.function_call_arguments.delta")
       (let ((idx (json-alist-ref obj "output_index" 0)))
         (ps-append-tool-args! ps idx (json-alist-ref obj "delta" ""))))
      ((member t '("response.completed" "response.incomplete" "response.failed"))
       (ps-finish-responses! ps (json-alist-ref obj "response" #f) t)))))

(define (ps-handle-claude-code-line! ps line)
  (let ((obj (json-parse-safe line)))
    (if (not (and obj (json-object? obj)))
        (when (> (string-length line) 0)
          (ps-raw-acc-set! ps (cons line (ps-raw-acc ps))))
        (let ((t (json-alist-ref obj "type" "")))
          (cond
            ((string=? t "stream_event")
             (let ((ev (json-alist-ref obj "event" #f)))
               (when (and ev (json-object? ev))
                 (ps-handle-anthropic-json! ps ev)
                 (when (string=? (json-alist-ref ev "type" "") "message_stop")
                   (ps-http-status-set! ps 200)
                   (prov-abort! ps)))))
            ((and (string=? t "assistant") (json-alist-ref obj "error" #f))
             (let ((err (json-alist-ref obj "error" "claude-code error")))
               (ps-http-status-set! ps 401)
               (ps-raw-acc-set! ps (cons (if (string? err) err (json->string err)) (ps-raw-acc ps)))))
            ((string=? t "result")
             (let ((is-err? (eq? (json-alist-ref obj "is_error" #f) #t))
                   (res-txt (json-alist-ref obj "result" "")))
               (if is-err?
                   (begin
                     (ps-http-status-set! ps 500)
                     (ps-raw-acc-set! ps (cons (if (string? res-txt) res-txt "claude-code error") (ps-raw-acc ps))))
                   (when (= (ps-http-status ps) 0)
                     (ps-http-status-set! ps 200))))))))))

(define (ps-process-sse-line! ps raw-line)
  (let ((line (str-trim-right raw-line)))
    (if (eq? (ps-proto ps) 'claude-code)
        (when (> (string-length line) 0)
          (ps-handle-claude-code-line! ps line))
        (cond
          ((str-prefix? "__COLLAR_HTTP_STATUS__:" line)
           (let ((code (string->number (substring line (string-length "__COLLAR_HTTP_STATUS__:")))))
             (when code (ps-http-status-set! ps code))))
          ((str-prefix? "event:" line) #f)
          ((str-prefix? "data:" line)
           (let ((payload (str-trim (substring line 5))))
             (unless (or (string=? payload "") (string=? payload "[DONE]"))
               (let ((obj (json-parse-safe payload)))
                 (when (and obj (json-object? obj))
                   (case (ps-proto ps)
                     ((anthropic)              (ps-handle-anthropic-json! ps obj))
                     ((openai-responses codex) (ps-handle-openai-responses-json! ps obj))
                     (else                     (ps-handle-openai-chat-json! ps obj)))
                   (when (or (equal? (json-alist-ref obj "type" #f) "error")
                             (pair? (json-alist-ref obj "error" #f)))
                     (ps-stop-reason-set! ps "error")))))))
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
             (when (json-object? u)
               (ps-in-tok-set! ps (json-alist-ref u "input_tokens" 0))
               (ps-cached-tok-set! ps (json-alist-ref u "cache_read_input_tokens" 0))
               (ps-out-tok-set! ps (json-alist-ref u "output_tokens" 0)))))
          ((openai-responses codex)
           (ps-finish-responses! ps obj (json-alist-ref obj "status" #f))
           (let ((output (json-alist-ref obj "output" #())))
             (when (vector? output)
               (do ((i 0 (+ i 1))) ((= i (vector-length output)))
                 (let* ((it (vector-ref output i))
                        (tp (json-alist-ref it "type" "")))
                   (cond
                     ((string=? tp "message")
                      (let ((cs (json-alist-ref it "content" #())))
                        (when (vector? cs)
                          (do ((j 0 (+ j 1))) ((= j (vector-length cs)))
                            (let ((c (vector-ref cs j)))
                              (when (string=? (json-alist-ref c "type" "") "output_text")
                                (ps-emit-text! ps (json-alist-ref c "text" ""))))))))
                     ((string=? tp "function_call")
                      (ps-ensure-tool-block! ps i (json-alist-ref it "call_id" "") (json-alist-ref it "name" ""))
                      (ps-append-tool-args! ps i (json-alist-ref it "arguments" "{}")))))))))
          (else
           (ps-handle-openai-chat-json! ps obj)))))))

;; Drain available bytes from curl/claude pipe. Returns #t when stream finished (EOF).
(define (prov-pump! ps)
  (if (ps-done? ps)
      #t
      (let loop ()
        (if (ps-done? ps)
            #t
            (let ((chunk (fd-read-nb (ps-fd ps) 16384)))
          (cond
            ((not chunk)
             ;; EOF
             (when (> (string-length (ps-line-buf ps)) 0)
               (ps-process-sse-line! ps (ps-line-buf ps))
               (ps-line-buf-set! ps ""))
             (fd-close! (ps-fd ps))
             (ps-fd-set! ps -1)
             (proc-wait-nb (ps-pid ps))
             (prov-cleanup-files! ps)
             (ps-finalize-non-sse! ps)
             (ps-done?-set! ps #t)
             #t)
            ((string=? chunk "")
             #f)
            (else
             (let* ((combined (string-append (ps-line-buf ps) chunk))
                    (len (string-length combined)))
               (let scan ((start 0) (i 0))
                 (cond
                   ((>= i len)
                    (ps-line-buf-set! ps (substring combined start len)))
                   ((char=? (string-ref combined i) #\newline)
                    (ps-process-sse-line! ps (substring combined start i))
                    (scan (+ i 1) (+ i 1)))
                   (else (scan start (+ i 1))))))
             (loop))))))))

;; Extract finalized result from completed prov-stream.
;; Returns alist:
;;   ok?: bool, http-status: int, error: string|#f,
;;   text: string, thinking: string,
;;   tool-calls: list of (vector id name args-alist raw-args-str),
;;   usage: (vector in-tok cached-tok out-tok)
(define (prov-stream-result ps)
  (let* ((status (ps-http-status ps))
         (reason (ps-stop-reason ps))
         (text (apply string-append (reverse (ps-text-acc ps))))
         (err (cond
                ((not (<= 200 status 299))
                 (let ((raw (str-join (reverse (ps-raw-acc ps)) "\n")))
                   (if (> (string-length raw) 0)
                       (string-append "HTTP " (number->string status) ": " raw)
                       (string-append "HTTP " (number->string status) " (request failed)"))))
                ((member reason '("length" "max_tokens" "max_output_tokens"))
                 (string-append "Model reached its output limit"
                                (if (> (ps-out-tok ps) 0) (string-append " (" (number->string (ps-out-tok ps)) " tokens)") "")
                                ". Try a smaller task or lower the thinking level."))
                ((member reason '("content_filter" "error" "response.incomplete" "response.failed"))
                 (string-append "Provider stopped the response: " reason "."))
                ((and (null? (ps-tool-blocks ps)) (string=? (str-trim text) ""))
                 "Model returned no answer or command.")
                (else #f)))
         (tcs (map (lambda (entry)
                     (let* ((v (cdr entry))
                            (id (let ((s (vector-ref v 0)))
                                  (if (> (string-length s) 0)
                                      s
                                      (string-append "call_" (number->string (car entry))))))
                            (name (vector-ref v 1))
                            (raw (apply string-append (reverse (vector-ref v 2))))
                            (parsed (let ((p (json-parse-safe raw)))
                                      (if (and p (json-object? p)) p '()))))
                       (vector id name parsed raw)))
                   (ps-tool-blocks ps))))
    `((ok?        . ,(not err))
      (status     . ,status)
      (error      . ,err)
      (text       . ,text)
      (thinking   . ,(apply string-append (reverse (ps-thinking-acc ps))))
      (tool-calls . ,tcs)
      (usage      . ,(vector (ps-in-tok ps) (ps-cached-tok ps) (ps-out-tok ps))))))

;; Wait for one complete response in headless mode.
(define (prov-run-sync! proto base-url api-key req-obj work-dir #!key (extra-headers '()))
  (let ((ps (prov-start-stream! proto base-url api-key req-obj work-dir extra-headers: extra-headers))
        (fds (make-s32vector 1 0))
        (evs (make-s32vector 1 POLLIN))
        (revs (make-s32vector 1 0)))
    (let loop ()
      (if (prov-pump! ps)
          (prov-stream-result ps)
          (begin
            (s32vector-set! fds 0 (ps-fd ps))
            (sys-poll fds evs revs 1 250)
            (loop))))))

;;; ---------------------------------------------------------------------------
;;; Hidden internal helpers for `claude-code` subscription transport:
;;;   `collar _inert-tool <tools.json>` — advertises strictly 1 tool, denies calls
;;;   `collar _claude-relay <token> <history.json>` — loopback Anthropic history relay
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
                    (when id
                      (display (json->string `(("jsonrpc" . "2.0") ("id" . ,id) ("result" . ,result))))
                      (newline)
                      (flush-output)))))
              (loop))))
        0)))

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
                ((= sz 0) (apply string-append (reverse acc)))
                ((> (+ eol 2 sz 2) len) #f)
                (else (loop (+ eol 2 sz 2)
                            (cons (substring raw (+ eol 2) (+ eol 2 sz)) acc))))))))))

(define (relay-read-http-request cfd)
  (let ((fds (make-s32vector 1 cfd))
        (evs (make-s32vector 1 POLLIN))
        (revs (make-s32vector 1 0))
        (deadline (+ (now-ms) 15000)))
    (define (read-more acc)
      (if (>= (now-ms) deadline)
          #f
          (let ((c (fd-read-nb cfd 32768)))
            (cond
              ((not c) acc)
              ((string=? c "") (sys-poll fds evs revs 1 25) (read-more acc))
              (else (string-append acc c))))))
    (let hdr-loop ((acc ""))
      (let ((sep (or (str-index-of acc "\r\n\r\n") (str-index-of acc "\n\n"))))
        (if (not sep)
            (let ((next (read-more acc)))
              (if (or (not next) (string=? next acc)) #f (hdr-loop next)))
            (let* ((sep-len (if (str-index-of acc "\r\n\r\n") 4 2))
                   (hdr-str (substring acc 0 sep))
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
              (if chunked?
                  (let cloop ((b body0))
                    (let ((dec (decode-chunked-body b)))
                      (if dec
                          (vector method path hdrs dec)
                          (let ((next (read-more b)))
                            (if (or (not next) (string=? next b))
                                (vector method path hdrs b)
                                (cloop next))))))
                  (let body-loop ((b body0))
                    (if (>= (string-length b) clen)
                        (vector method path hdrs (substring b 0 clen))
                        (let ((next (read-more b)))
                          (if (or (not next) (string=? next b))
                              (vector method path hdrs b)
                              (body-loop next))))))))))))

(define (claude-relay-main args)
  (if (< (length args) 2)
      2
      (let* ((token (car args))
             (hist-path (cadr args))
             (prefix (string-append "/" token "/"))
             (hist-vec (or (json-parse-safe (or (read-file-string hist-path) "[]")) #()))
             (bound (tcp-listen-loopback 0)))
        (if (not bound)
            1
            (let ((lfd (car bound))
                  (port (cdr bound))
                  (forwarded? #f)
                  (curl-bin (or (get-environment-variable "COLLAR_CURL") (sys-default-curl)))
                  (dir (pathname-directory hist-path))
                  (fds (make-s32vector 1 0))
                  (evs (make-s32vector 1 POLLIN))
                  (revs (make-s32vector 1 0))
                  (deadline (+ (now-ms) 300000)))
              (display port) (newline) (flush-output)
              (s32vector-set! fds 0 lfd)
              (let accept-loop ((seq 0))
                (when (< (now-ms) deadline)
                  (let ((cfd (tcp-accept-nb lfd)))
                    (cond
                      ((not cfd)
                       (sys-poll fds evs revs 1 100)
                       (accept-loop seq))
                      ((eq? cfd 'error) #f)
                      (else
                       (let ((req (relay-read-http-request cfd)))
                         (if (not req)
                             (fd-close! cfd)
                             (let* ((method (vector-ref req 0))
                                    (path (vector-ref req 1))
                                    (hdrs (vector-ref req 2))
                                    (body (vector-ref req 3)))
                               (if (not (str-prefix? prefix path))
                                   (begin
                                     (fd-write-all! cfd "HTTP/1.1 404 Not Found\r\nConnection: close\r\n\r\n")
                                     (fd-close! cfd))
                                   (let* ((up-path (substring path (+ (string-length token) 1)))
                                          (qpos (str-index-of up-path "?"))
                                          (clean-path (if qpos (substring up-path 0 qpos) up-path))
                                          (is-gen? (and (string=? method "POST") (string=? clean-path "/v1/messages"))))
                                     (if (and is-gen? forwarded?)
                                         (begin
                                           (fd-write-all! cfd "HTTP/1.1 409 Conflict\r\nConnection: close\r\n\r\n")
                                           (fd-close! cfd))
                                         (let* ((out-body
                                                 (if is-gen?
                                                     (begin
                                                       (set! forwarded? #t)
                                                       (let ((obj (json-parse-safe body)))
                                                         (if (and obj (json-object? obj))
                                                             (json->string
                                                              (cons (cons "messages" hist-vec)
                                                                    (filter (lambda (p) (not (string=? (car p) "messages"))) obj)))
                                                             body)))
                                                     body))
                                                (tag (string-append "rl-" (number->string (sys-getpid)) "-" (number->string seq)))
                                                (cfg-p (make-pathname dir (string-append tag ".cfg")))
                                                (req-p (make-pathname dir (string-append tag ".body")))
                                                (fwd-hdrs (filter (lambda (p)
                                                                    (not (member (car p) '("host" "connection" "content-length" "accept-encoding" "transfer-encoding"))))
                                                                  hdrs))
                                                (cfg-str (string-append
                                                          "url = \"" (curl-escape-cfg-val (string-append "https://api.anthropic.com" up-path)) "\"\n"
                                                          (apply string-append
                                                                 (map (lambda (kv)
                                                                        (string-append "header = \""
                                                                                       (curl-escape-cfg-val (car kv)) ": "
                                                                                       (curl-escape-cfg-val (cdr kv)) "\"\n"))
                                                                      fwd-hdrs)))))
                                           (write-file-atomic! cfg-p cfg-str #o600)
                                           (when (> (string-length out-body) 0)
                                             (write-file-atomic! req-p out-body #o600))
                                           (let* ((argv (append (list curl-bin "--http1.1" "-sS" "-N" "--no-buffer" "-i"
                                                                      "-X" method "-K" cfg-p)
                                                                (if (> (string-length out-body) 0)
                                                                    (list "--data-binary" (string-append "@" req-p))
                                                                    '())))
                                                  (cp (proc-spawn argv '() #f #f)))
                                             (when cp
                                               (let ((cpid (vector-ref cp 0))
                                                     (rfd (vector-ref cp 1))
                                                     (pfds (make-s32vector 1 0))
                                                     (pevs (make-s32vector 1 POLLIN))
                                                     (prevs (make-s32vector 1 0)))
                                                 (s32vector-set! pfds 0 rfd)
                                                 (let stream-loop ()
                                                   (let ((ch (fd-read-nb rfd 16384)))
                                                     (cond
                                                       ((not ch)
                                                        (fd-close! rfd)
                                                        (proc-wait-nb cpid))
                                                       ((string=? ch "")
                                                        (sys-poll pfds pevs prevs 1 50)
                                                        (stream-loop))
                                                       (else
                                                        (fd-write-all! cfd ch)
                                                        (stream-loop)))))))
                                             (fd-close! cfd)
                                             (when (file-exists? cfg-p) (handle-exceptions _ #f (delete-file cfg-p)))
                                             (when (file-exists? req-p) (handle-exceptions _ #f (delete-file req-p)))))))))))
                       (accept-loop (+ seq 1)))))))
              (fd-close! lfd)
              0)))))
