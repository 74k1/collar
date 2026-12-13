;;;; providers.scm — Streaming HTTP/SSE client over lazy non-blocking curl.
;;;;
;;;; Protocols supported:
;;;;   - 'anthropic        (/v1/messages)
;;;;   - 'openai-chat      (/chat/completions — OpenAI, OpenRouter, local vLLM)
;;;;   - 'openai-responses (/responses)
;;;;
;;;; Secrets hygiene: API keys and request bodies are written to 0600 temp files
;;;; (curl -K) inside the 0700 session directory and unlinked immediately after
;;;; completion or cancellation. Keys never appear in process argv.

(import (chicken base)
        (chicken file)
        (chicken pathname)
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
      ((openai-responses)
       `(("type" . "function")
         ("name" . ,shell-name)
         ("description" . ,desc)
         ("parameters" . ,schema)))
      (else
       `(("type" . "function")
         ("function" . (("name" . ,shell-name)
                        ("description" . ,desc)
                        ("parameters" . ,schema))))))))

;;; Build JSON request payload for the active provider protocol.
;;; items-vec: vector of provider-native message/input objects.
(define (prov-build-request proto model system-prompt items-vec shell-name
                            #!key (max-tokens 16384) (stream? #t) (include-tool? #t))
  (case proto
    ((anthropic)
     (append
      `(("model" . ,model)
        ("max_tokens" . ,max-tokens)
        ("system" . ,system-prompt)
        ("messages" . ,items-vec)
        ("stream" . ,stream?))
      (if include-tool?
          `(("tools" . ,(vector (prov-tool-schema 'anthropic shell-name))))
          '())))
    ((openai-responses)
     (append
      `(("model" . ,model)
        ("instructions" . ,system-prompt)
        ("input" . ,items-vec)
        ("max_output_tokens" . ,max-tokens)
        ("stream" . ,stream?))
      (if include-tool?
          `(("tools" . ,(vector (prov-tool-schema 'openai-responses shell-name))))
          '())))
    (else
     ;; openai-chat / openrouter
     (let ((msgs (list->vector
                  (cons `(("role" . "system") ("content" . ,system-prompt))
                        (vector->list items-vec)))))
       (append
        `(("model" . ,model)
          ("messages" . ,msgs)
          ("max_tokens" . ,max-tokens)
          ("stream" . ,stream?))
        (if stream?
            `(("stream_options" . (("include_usage" . #t))))
            '())
        (if include-tool?
            `(("tools" . ,(vector (prov-tool-schema 'openai-chat shell-name))))
            '()))))))

;;; Streaming request handle
(define-record-type prov-stream
  (make-prov-stream proto pid fd req-path cfg-path
                    line-buf raw-acc text-acc thinking-acc
                    tool-blocks cur-event http-status
                    in-tok cached-tok out-tok
                    on-text on-thinking done?)
  prov-stream?
  (proto        ps-proto)
  (pid          ps-pid)
  (fd           ps-fd           ps-fd-set!)
  (req-path     ps-req-path)
  (cfg-path     ps-cfg-path)
  (line-buf     ps-line-buf     ps-line-buf-set!)
  (raw-acc      ps-raw-acc      ps-raw-acc-set!)
  (text-acc     ps-text-acc     ps-text-acc-set!)
  (thinking-acc ps-thinking-acc ps-thinking-acc-set!)
  ;; alist of (index . (vector id name args-acc-list))
  (tool-blocks  ps-tool-blocks  ps-tool-blocks-set!)
  (cur-event    ps-cur-event    ps-cur-event-set!)
  (http-status  ps-http-status  ps-http-status-set!)
  (in-tok       ps-in-tok       ps-in-tok-set!)
  (cached-tok   ps-cached-tok   ps-cached-tok-set!)
  (out-tok      ps-out-tok      ps-out-tok-set!)
  (on-text      ps-on-text)
  (on-thinking  ps-on-thinking)
  (done?        ps-done?        ps-done?-set!))

(define (curl-escape-cfg-val s)
  (str-replace-all (str-replace-all s "\\" "\\\\") "\"" "\\\""))

(define (prov-cleanup-files! ps)
  (when (and (ps-req-path ps) (file-exists? (ps-req-path ps)))
    (handle-exceptions _ #f (delete-file (ps-req-path ps))))
  (when (and (ps-cfg-path ps) (file-exists? (ps-cfg-path ps)))
    (handle-exceptions _ #f (delete-file (ps-cfg-path ps)))))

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

;; Spawn non-blocking streaming curl request.
(define (prov-start-stream! proto base-url api-key req-obj work-dir
                            #!key (on-text #f) (on-thinking #f))
  (mkdir-p-mode! work-dir #o700)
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
         (cfg-text
          (string-append
           "url = \"" (curl-escape-cfg-val url) "\"\n"
           "header = \"Content-Type: application/json\"\n"
           "header = \"Accept: text/event-stream, application/json\"\n"
           auth-hdr
           "write-out = \"\\n__SCSH_HTTP_STATUS__:%{http_code}\\n\"\n"))
         (body-json (json->string req-obj))
         (curl-bin (or (get-environment-variable "SCSH_CURL") (sys-default-curl))))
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
                            req-path cfg-path
                            "" '() '() '() '() "" 0
                            0 0 0
                            on-text on-thinking #f)))))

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
                                   (json-alist-ref cb "name" "")))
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
       (let ((u (json-alist-ref obj "usage" '())))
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
             (delta (or (json-alist-ref c0 "delta" #f)
                        (json-alist-ref c0 "message" #f))))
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
      ((string=? t "response.completed")
       (let* ((resp (json-alist-ref obj "response" '()))
              (u (if (json-object? resp) (json-alist-ref resp "usage" '()) '())))
         (when (json-object? u)
           (let* ((it (json-alist-ref u "input_tokens" 0))
                  (ot (json-alist-ref u "output_tokens" 0))
                  (idets (json-alist-ref u "input_tokens_details" '()))
                  (cached (if (json-object? idets) (json-alist-ref idets "cached_tokens" 0) 0)))
             (when (number? it) (ps-in-tok-set! ps it))
             (when (number? cached) (ps-cached-tok-set! ps cached))
             (when (number? ot) (ps-out-tok-set! ps ot)))))))))

(define (ps-process-sse-line! ps raw-line)
  (let ((line (str-trim-right raw-line)))
    (cond
      ((str-prefix? "__SCSH_HTTP_STATUS__:" line)
       (let ((code (string->number (substring line 21))))
         (when code (ps-http-status-set! ps code))))
      ((str-prefix? "event:" line)
       (ps-cur-event-set! ps (str-trim (substring line 6))))
      ((str-prefix? "data:" line)
       (let ((payload (str-trim (substring line 5))))
         (unless (or (string=? payload "") (string=? payload "[DONE]"))
           (let ((obj (json-parse-safe payload)))
             (when (and obj (json-object? obj))
               (case (ps-proto ps)
                 ((anthropic)        (ps-handle-anthropic-json! ps obj))
                 ((openai-responses) (ps-handle-openai-responses-json! ps obj))
                 (else               (ps-handle-openai-chat-json! ps obj))))))))
      (else
       ;; Retain raw non-SSE lines for non-streaming JSON or HTTP error diagnosis
       (when (> (string-length line) 0)
         (ps-raw-acc-set! ps (cons line (ps-raw-acc ps))))))))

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
          ((openai-responses)
           (let ((output (json-alist-ref obj "output" #()))
                 (u (json-alist-ref obj "usage" '())))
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
                      (ps-append-tool-args! ps i (json-alist-ref it "arguments" "{}")))))))
             (when (json-object? u)
               (ps-in-tok-set! ps (json-alist-ref u "input_tokens" 0))
               (ps-out-tok-set! ps (json-alist-ref u "output_tokens" 0)))))
          (else
           (ps-handle-openai-chat-json! ps obj)))))))

;; Drain available bytes from curl pipe. Returns #t when stream finished (EOF).
(define (prov-pump! ps)
  (if (ps-done? ps)
      #t
      (let loop ()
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
             (loop)))))))

;; Extract finalized result from completed prov-stream.
;; Returns alist:
;;   ok?: bool, http-status: int, error: string|#f,
;;   text: string, thinking: string,
;;   tool-calls: list of (vector id name args-alist raw-args-str),
;;   usage: (vector in-tok cached-tok out-tok)
(define (prov-stream-result ps)
  (let* ((status (ps-http-status ps))
         (ok? (and (>= status 200) (< status 300)))
         (err (if ok?
                  #f
                  (let ((raw (str-join (reverse (ps-raw-acc ps)) "\n")))
                    (if (> (string-length raw) 0)
                        (string-append "HTTP " (number->string status) ": " raw)
                        (string-append "HTTP " (number->string status) " (request failed)")))))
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
    `((ok?        . ,ok?)
      (status     . ,status)
      (error      . ,err)
      (text       . ,(apply string-append (reverse (ps-text-acc ps))))
      (thinking   . ,(apply string-append (reverse (ps-thinking-acc ps))))
      (tool-calls . ,tcs)
      (usage      . ,(vector (ps-in-tok ps) (ps-cached-tok ps) (ps-out-tok ps))))))

;; Blocking single request helper (used by `scsh rlm infer`).
(define (prov-run-sync! proto base-url api-key req-obj work-dir)
  (let ((ps (prov-start-stream! proto base-url api-key req-obj work-dir))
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
