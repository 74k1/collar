;;;; providers.scm — Provider requests and streaming HTTP/SSE and WebSocket clients.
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
      ((openai-responses grok)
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
      ((openai-responses grok)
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
         ,@(if (string=? th "default") '()
               `(("generationConfig" . (("thinkingConfig" . (("thinkingLevel" . ,th)))))))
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
      ((openai-responses grok)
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
                     relay-wfd thinking-blocks claude-state error cost retry-after-ms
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
  (claude-state    ps-claude-state    ps-claude-state-set!)
  ;; #f or the message of an error the provider sent inside the stream
  (error           ps-error           ps-error-set!)
  (cost            ps-cost            ps-cost-set!)
  (retry-after-ms  ps-retry-after-ms  ps-retry-after-ms-set!)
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
  (let* ((key (case proto ((codex openai-responses grok) "input") ((gemini) "contents") (else "messages")))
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
  (when (and (eq? proto 'grok) (string=? api-key ""))
    (error "Not signed in to Grok. Run /login grok."))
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
                          (cond-expand (linux #t) (else #f))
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
                   "write-out = \"\\n__COLLAR_HTTP_STATUS__:%{http_code}|%header{retry-after-ms}|%header{retry-after}\\n\"\n")))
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

;; Keep an excessive delay above the one-minute limit without building a bignum.
(define (http-decimal s)
  (let loop ((i 0) (n 0))
    (if (= i (string-length s)) (and (> i 0) n)
        (let ((d (- (char->integer (string-ref s i)) 48)))
          (and (<= 0 d 9) (loop (+ i 1) (min 60001 (+ (* 10 n) d))))))))

(define (ps-process-sse-line! ps raw-line)
  (let ((line (str-trim-right raw-line)))
    (if (eq? (ps-proto ps) 'claude-code)
        (when (> (string-length line) 0)
          (ps-handle-claude-code-line! ps line))
        (cond
          ((str-prefix? "__COLLAR_HTTP_STATUS__:" line)
           (let* ((fields (string-split (substring line (string-length "__COLLAR_HTTP_STATUS__:")) "|" #t))
                  (code (and (pair? fields) (= (string-length (car fields)) 3) (http-decimal (car fields)))))
             (when (and code (or (zero? code) (<= 100 code 599)))
               (ps-http-status-set! ps code)
               (ps-retry-after-ms-set! ps
                 (and (= (length fields) 3)
                      (or (http-decimal (cadr fields))
                          (let ((s (http-decimal (caddr fields)))) (and s (* 1000 s)))))))))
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
                     ((openai-responses codex grok) (ps-handle-openai-responses-json! ps obj))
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
          ((openai-responses codex grok)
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
      (retry-after-ms  . ,(ps-retry-after-ms ps))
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
  (make-retries requests streams connections waited-ms)
  retries?
  (requests retry-requests retry-requests-set!)
  (streams retry-streams retry-streams-set!)
  (connections retry-connections retry-connections-set!)
  (waited-ms retry-waited-ms retry-waited-ms-set!))

(define (prov-retry! cfg state res)
  (let* ((status (cdr (assoc 'status res)))
         (err (cdr (assoc 'error res)))
         (text (if (string? err) (string-downcase err) ""))
         (asked (sexp-ref res 'retry-after-ms))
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
         (base (cond ((not asked) (* 2000 (expt 2 (min 4 n)))) ((zero? asked) 1000) (else asked)))
         (budget (cfg-retry-budget-s cfg))
         (left (if budget (- (* budget 1000) (retry-waited-ms state)) 60000)))
    (and err (or stream? connection? (memv status '(408 429 500 502 503 504 529)))
         (not (says? '("quota" "usage limit" "billing" "credit")))
         (or (not limit) (< n limit)) (<= base (min 60000 left))
         (let* ((spread (if (and (= status 429) (not asked)) (min (quotient base 2) (- left base)) 0))
                (ms (if (positive? spread) (+ base (random-index (+ 1 spread))) base)))
           (retry-waited-ms-set! state (+ (retry-waited-ms state) ms))
           (cond (unlimited? (retry-connections-set! state (+ n 1)))
                 (stream? (retry-streams-set! state (+ n 1)))
                 (else (retry-requests-set! state (+ n 1))))
           (cons ms
                 (string-append "trying again in "
                                (if (zero? (remainder ms 1000))
                                    (number->string (quotient ms 1000))
                                    (fmt-fixed (/ ms 1000.0) 3)) " s ("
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
