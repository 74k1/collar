;;;; mock-server.scm — Deterministic local HTTP/SSE mock LLM server in pure CHICKEN 5.
;;;;
;;;; Supports Gemini, Anthropic Messages (/v1/messages), OpenAI Chat (/chat/completions),
;;;; and OpenAI Responses (/responses) scripted via a simple scenario mode:
;;;;   mock-server <port> <scenario> <capture-dir>
;;;;
;;;; Scenarios:
;;;;   freehand-edit  Turn 1: calls bash to edit transcript.json & echo marker.
;;;;                  Turn 2: verifies edited transcript was sent, replies "DONE_EDITED".
;;;;   too-long       Turns 1-5: one command each. After that HTTP 400 "prompt is too long" for
;;;;                  as long as the first command's output is in the request, then "FITS_NOW".
;;;;                  (collar answers the refusal by starting over from a pointer to the record.)
;;;;   rollback-400   Turn 1: calls bash to corrupt transcript.json (valid JSON but triggers 400).
;;;;                  Turn 2: returns HTTP 400 when marker seen, then 200 "RECOVERED_OK" on retry.
;;;;   goal-loop      Turn 1: replies without tool ("not ready") -> goal verify fails.
;;;;                  Turn 2: calls bash to create pass-flag file.
;;;;                  Turn 3: replies "GOAL_DONE" -> goal verify passes.
;;;;   overloaded     Turn 1: HTTP 503 with "Retry-After: 1". After that "SERVED".
;;;;   nested         One shell call runs two headless children before the parent replies.

(import (chicken base)
        (chicken file)
        (chicken format)
        (chicken io)
        (chicken pathname)
        (chicken port)
        (chicken process-context)
        (chicken string)
        (chicken tcp))

(include "sys.scm")
(include "text.scm")

(define (read-http-request in)
  (let ((req-line (read-line in)))
    (if (eof-object? req-line)
        #f
        (let* ((parts (string-split (str-trim-right req-line) " "))
               (method (if (pair? parts) (car parts) "GET"))
               (path (if (and (pair? parts) (pair? (cdr parts))) (cadr parts) "/")))
          (let hdr-loop ((clen 0) (hdrs '()))
            (let ((line (read-line in)))
              (if (or (eof-object? line) (string=? (str-trim-right line) ""))
                  (let ((body (if (> clen 0) (read-string clen in) "")))
                    (vector method path body (reverse hdrs)))
                  (let* ((t (str-trim-right line))
                         (low (string-downcase t))
                         (col (str-index-of t ":"))
                         (next-hdrs (if col
                                        (cons (cons (string-downcase (str-trim (substring t 0 col)))
                                                    (str-trim (substring t (+ col 1))))
                                              hdrs)
                                        hdrs)))
                    (if (str-prefix? "content-length:" low)
                        (hdr-loop (or (string->number (str-trim (substring t 15))) clen) next-hdrs)
                        (hdr-loop clen next-hdrs))))))))))

(define (send-sse-response out events)
  (display "HTTP/1.1 200 OK\r\n" out)
  (display "Content-Type: text/event-stream\r\n" out)
  (display "Connection: close\r\n\r\n" out)
  (for-each (lambda (ev)
              (display "data: " out)
              (display (if (string? ev) ev (json->string ev)) out)
              (display "\n\n" out))
            events)
  (flush-output out))

(define (send-error-response out code msg #!optional (header ""))
  (let ((body (json->string `(("error" . (("message" . ,msg)))))))
    (fprintf out "HTTP/1.1 ~A Bad Request\r\n" code)
    (display "Content-Type: application/json\r\n" out)
    (display header out)
    (fprintf out "Content-Length: ~A\r\n" (string-length body))
    (display "Connection: close\r\n\r\n" out)
    (display body out)
    (flush-output out)))

(define (anthropic-text-events text)
  (list
   `(("type" . "message_start")
     ("message" . (("usage" . (("input_tokens" . 120) ("cache_read_input_tokens" . 40) ("output_tokens" . 0))))))
   `(("type" . "content_block_start") ("index" . 0) ("content_block" . (("type" . "text") ("text" . ""))))
   `(("type" . "content_block_delta") ("index" . 0) ("delta" . (("type" . "text_delta") ("text" . ,text))))
   `(("type" . "content_block_stop") ("index" . 0))
   `(("type" . "message_delta") ("usage" . (("output_tokens" . 25))))
   `(("type" . "message_stop"))))

(define (anthropic-tool-events tool-name call-id cmd)
  (let ((arg-str (json->string `(("command" . ,cmd) ("timeout_s" . 30)))))
    (list
     `(("type" . "message_start")
       ("message" . (("usage" . (("input_tokens" . 100) ("cache_read_input_tokens" . 20) ("output_tokens" . 0))))))
     `(("type" . "content_block_start") ("index" . 0)
       ("content_block" . (("type" . "tool_use") ("id" . ,call-id) ("name" . ,tool-name))))
     `(("type" . "content_block_delta") ("index" . 0)
       ("delta" . (("type" . "input_json_delta") ("partial_json" . ,arg-str))))
     `(("type" . "content_block_stop") ("index" . 0))
     `(("type" . "message_delta") ("usage" . (("output_tokens" . 30))))
     `(("type" . "message_stop")))))

(define (openai-chat-text-events text)
  (list
   `(("choices" . ,(vector `(("delta" . (("content" . ,text)))))))
   `(("choices" . #()) ("usage" . (("prompt_tokens" . 110) ("completion_tokens" . 18)
                                   ("prompt_tokens_details" . (("cached_tokens" . 10))))))
   "[DONE]"))

(define (openai-responses-text-events text)
  (list
   `(("type" . "response.output_text.delta") ("delta" . ,text))
   `(("type" . "response.completed")
     ("response" . (("usage" . (("input_tokens" . 90) ("output_tokens" . 15)
                                ("input_tokens_details" . (("cached_tokens" . 5))))))))))

(define (handle-request scenario turn-num capture-dir method path body hdrs out)
  ;; Save captured request body (and metadata for relay tests) for test assertions
  (when (and capture-dir (> (string-length capture-dir) 0))
    (mkdir-p-mode! capture-dir #o755)
    (write-file-atomic! (make-pathname capture-dir (string-append "req-" (number->string turn-num) ".json"))
                        body #o644)
    (write-file-atomic! (make-pathname capture-dir (string-append "meta-" (number->string turn-num) ".json"))
                        (json->string `(("method" . ,method) ("path" . ,path) ("headers" . ,hdrs))) #o644))
  (let ((is-anthropic? (str-contains? path "/messages"))
        (is-responses? (str-contains? path "/responses")))
    (cond
      ((string=? scenario "claude-relay")
       (let ((c1 "event: one\n\n")
             (c2 "event: two\n\n"))
         (if (string=? path "/missing")
             (begin
               (display "HTTP/1.1 404 Not Found\r\nContent-Type: text/plain\r\nContent-Length: 7\r\nConnection: close\r\n\r\nmissing" out)
               (flush-output out))
             (begin
               (display "HTTP/1.1 200 OK\r\n" out)
               (display "Content-Type: text/event-stream\r\n" out)
               (display "request-id: req_relay_1\r\n" out)
               (display "Transfer-Encoding: chunked\r\n" out)
               (display "Connection: close\r\n\r\n" out)
               (fprintf out "~X\r\n~A\r\n" (string-length c1) c1)
               (fprintf out "~X\r\n~A\r\n" (string-length c2) c2)
               (display "0\r\n\r\n" out)
               (flush-output out)))))
      ((string=? scenario "claude-overage")
       (display "HTTP/1.1 200 OK\r\n" out)
       (display "Content-Type: text/event-stream\r\n" out)
       (display "anthropic-ratelimit-unified-status: rejected\r\n" out)
       (display "anthropic-ratelimit-unified-overage-status: allowed_warning\r\n" out)
       (display "Connection: close\r\n\r\n" out)
       (display "event: message_start\n\n" out)
       (flush-output out))
      ((string=? scenario "output-limit")
       (send-sse-response out
         (list '(("choices" . #((("delta" . (("reasoning" . "still working"))) ("finish_reason" . "length")))))
               '(("choices" . #()) ("usage" . (("prompt_tokens" . 262412) ("completion_tokens" . 16384))))
               "[DONE]")))
      ((string=? scenario "no-options")
       (cond ((str-contains? body "stream_options")
              (send-error-response out 400 "unsupported parameter: stream_options"))
             ((= turn-num 2)
              (send-sse-response out (list (car (openai-chat-text-events "TRUNCATED")))))
             (else (send-sse-response out (openai-chat-text-events "SERVED")))))
      ((string=? scenario "rate-limit")
       (send-error-response out 429 "busy" "Retry-After: 60\r\nRetry-After-Ms: 25\r\n"))
      ((string=? scenario "overloaded")
       (if (= turn-num 1)
           (send-error-response out 503 "overloaded" "Retry-After: 1\r\n")
           (send-sse-response out (openai-chat-text-events "SERVED"))))
      ((string=? scenario "empty-answer")
       (send-sse-response out (openai-chat-text-events "")))
      ((string=? scenario "gemini-call")
       (let ((parts (if (= turn-num 1)
                        '#((("functionCall" . (("name" . "bash") ("id" . "c1")
                                               ("args" . (("command" . "test -z \"$GEMINI_API_KEY\" && echo key-absent")))))
                            ("thoughtSignature" . "YWJj"))
                           (("functionCall" . (("name" . "bash") ("args" . (("command" . "echo second")))))))
                        '#((("text" . "DONE"))))))
         (send-sse-response out
           (list `(("candidates" . ,(vector `(("content" . (("role" . "model") ("parts" . ,parts)))
                                              ("finishReason" . "STOP")))))))))
      ((string=? scenario "freehand-edit")
       (if (= turn-num 1)
           (let ((cmd (string-append
                       "printf '{\"items\":[{\"role\":\"user\",\"content\":\"PRUNED_MARKER\"}]}\\n' > \"$COLLAR_TRANSCRIPT\"; echo ran-bash")))
             (send-sse-response out (anthropic-tool-events "bash" "toolu_1" cmd)))
           (let ((saw-pruned? (str-contains? body "PRUNED_MARKER")))
             (send-sse-response out (anthropic-text-events (if saw-pruned? "DONE_EDITED" "MISSING_EDIT"))))))
      ((string=? scenario "rollback-400")
       (cond
         ((= turn-num 1)
          (let ((cmd "m=\"BAD_\"\"FOR_\"\"API\"; printf '{\"items\":[{\"role\":\"user\",\"content\":\"%s\"}]}\\n' \"$m\" > \"$COLLAR_TRANSCRIPT\"; echo broke-it"))
            (send-sse-response out (anthropic-tool-events "bash" "toolu_bad" cmd))))
         ((and (= turn-num 2) (str-contains? body "BAD_FOR_API"))
          (send-error-response out 400 "rejected invalid edited transcript"))
         (else
          (let ((reverted? (not (str-contains? body "BAD_FOR_API"))))
            (send-sse-response out (anthropic-text-events (if reverted? "RECOVERED_OK" "STILL_BAD")))))))
      ((string=? scenario "too-long")
       (cond
         ((= turn-num 1)
          (send-sse-response out (anthropic-tool-events "bash" "toolu_t1" "printf 'FIRST_%s\\n' MARK; seq 1 80")))
         ((<= turn-num 5)
          (send-sse-response out (anthropic-tool-events "bash" (string-append "toolu_t" (number->string turn-num)) "seq 1 80")))
         ((str-contains? body "FIRST_MARK")
          (send-error-response out 400 "prompt is too long: 250000 tokens > 200000 maximum"))
         (else
          (send-sse-response out (anthropic-text-events "FITS_NOW")))))
      ((string=? scenario "edit-file")
       (cond
         ((= turn-num 1)
          (send-sse-response out (anthropic-tool-events "bash" "toolu_e1" "printf 'one\\ntwo\\n' > notes.txt; echo wrote")))
         ((= turn-num 2)
          (send-sse-response out (anthropic-tool-events "bash" "toolu_e2" "printf 'one\\n2\\nthree\\n' > notes.txt; ls nothing-here")))
         (else
          (send-sse-response out (anthropic-text-events "EDITED")))))
      ((string=? scenario "goal-loop")
       (cond
         ((= turn-num 1)
          (send-sse-response out (anthropic-text-events "Attempt 1 without fix")))
         ((= turn-num 2)
          (send-sse-response out (anthropic-tool-events "bash" "toolu_g1" "touch goal-passed.flag && echo created")))
         (else
          (send-sse-response out (anthropic-text-events "GOAL_DONE")))))
      ((string=? scenario "nested")
       (cond
         ((= turn-num 1)
          (send-sse-response out (anthropic-tool-events "bash" "toolu_nested"
                                  (string-append
                                   "\"$COLLAR_BIN\" --provider openai --base-url \"$COLLAR_BASE_URL\" -p first && "
                                   "\"$COLLAR_BIN\" --provider openai-responses --base-url \"$COLLAR_BASE_URL\" -p second"))))
         (is-anthropic? (send-sse-response out (anthropic-text-events "PARENT_DONE")))
         (is-responses? (send-sse-response out (openai-responses-text-events "RESPONSES_DONE")))
         (else (send-sse-response out (openai-chat-text-events "CHAT_DONE")))))
      (else
       (send-sse-response out (anthropic-text-events "OK"))))))

(let ((args (command-line-arguments)))
  (when (< (length args) 3)
    (fprintf (current-error-port) "usage: mock-server <port> <scenario> <capture-dir> [max-requests]\n")
    (exit 2))
  (let* ((port (string->number (car args)))
         (scenario (cadr args))
         (capture-dir (caddr args))
         (max-reqs (if (>= (length args) 4) (string->number (cadddr args)) 10))
         (listener (tcp-listen port 16 "127.0.0.1")))
    ;; Signal readiness on stdout
    (printf "READY ~A\n" port)
    (flush-output)
    (let loop ((n 1))
      (when (<= n max-reqs)
        (receive (in out) (tcp-accept listener)
          (let ((req (read-http-request in)))
            (when req
              (handle-request scenario n capture-dir
                              (vector-ref req 0) (vector-ref req 1)
                              (vector-ref req 2) (vector-ref req 3) out))
            (close-input-port in)
            (close-output-port out)))
        (loop (+ n 1))))
    (tcp-close listener)
    (exit 0)))
