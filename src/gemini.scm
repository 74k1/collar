;;;; Gemini GenerateContent. Parts, including signatures, stay in wire order.

;; A call need not have an ID. In that case the reply matches by position.
(define (gemini-id f index)
  (json-alist-ref f "id" (string-append "call_" (number->string index))))

(define (gemini-functions item key)
  (let ((parts (json-alist-ref item "parts")))
    (if (vector? parts)
        (filter-map (lambda (p) (json-alist-ref p key)) (vector->list parts)) '())))

(define (gemini-result call text)
  `(("functionResponse" . (("name" . ,(json-alist-ref call "name"))
                           ,@(if (assoc "id" call) (list (assoc "id" call)) '())
                           ("response" . (("output" . ,text)))))))

;; For display and conversion only. Join streamed text without adding newlines.
(define (gemini-view it)
  (let ((parts (json-alist-ref it "parts")) (index 0) (text '()) (blocks '()))
    (if (not (vector? parts)) it
        (begin
          (for-each
           (lambda (p)
             (let ((fc (json-alist-ref p "functionCall")) (fr (json-alist-ref p "functionResponse"))
                   (s (json-alist-ref p "text")))
               (cond
                 ((or fc fr)
                  (let ((id (gemini-id (or fc fr) index)))
                    (set! index (+ index 1))
                    (set! blocks
                      (cons (if fc
                                `(("type" . "tool_use") ("id" . ,id) ("name" . ,(json-alist-ref fc "name"))
                                  ("input" . ,(json-alist-ref fc "args" '())))
                                `(("type" . "tool_result") ("tool_use_id" . ,id)
                                  ("content" . ,(json-alist-ref (json-alist-ref fr "response") "output" ""))))
                            blocks))))
                 ((and (string? s) (json-alist-ref p "thought"))
                  (set! blocks (cons `(("type" . "thinking") ("thinking" . ,s)) blocks)))
                 ((string? s) (set! text (cons s text))))))
           (vector->list parts))
          (when (pair? text)
            (set! blocks (cons `(("type" . "text") ("text" . ,(string-concat-rev text))) blocks)))
          `(("role" . ,(if (equal? (json-alist-ref it "role") "model") "assistant" "user"))
            ("content" . ,(list->vector (reverse blocks))))))))

(define (ps-handle-gemini-json! ps obj)
  (let* ((usage (json-alist-ref obj "usageMetadata"))
         (tools (json-alist-ref (ps-request ps) "tools"))
         (cs (json-alist-ref obj "candidates" #()))
         (c (and (vector? cs) (positive? (vector-length cs)) (vector-ref cs 0)))
         (reason (json-alist-ref c "finishReason"))
         (blocked (json-alist-ref (json-alist-ref obj "promptFeedback") "blockReason"))
         (parts (json-alist-ref (json-alist-ref c "content") "parts")))
    (define (count key)
      (let ((v (json-alist-ref usage key))) (and (exact-integer? v) (>= v 0) v)))
    (define (reject msg)
      (ps-error-set! ps msg)
      (ps-stop-reason-set! ps "error"))
    (when (count "promptTokenCount")
      (ps-in-tok-set! ps (+ (count "promptTokenCount") (or (count "toolUsePromptTokenCount") 0))))
    (when (count "cachedContentTokenCount") (ps-cached-tok-set! ps (count "cachedContentTokenCount")))
    (when (or (count "candidatesTokenCount") (count "thoughtsTokenCount"))
      (ps-out-tok-set! ps (+ (or (count "candidatesTokenCount") 0) (or (count "thoughtsTokenCount") 0))))
    ;; Usage can follow STOP. A second candidate or a block invalidates the whole turn.
    (cond
      ((not (vector? cs)) (reject "Invalid Gemini candidate list."))
      ((> (vector-length cs) 1) (reject "Gemini returned more than one candidate."))
      ((or blocked (and reason (not (member reason '("STOP" "MAX_TOKENS")))))
       (reject (format "Gemini stopped the response: ~A." (or blocked reason))))
      ((ps-stop-reason ps)
       (when (and c (equal? (ps-stop-reason ps) "STOP"))
         (reject "Gemini returned a candidate after STOP.")))
      ((equal? reason "STOP") (ps-stop-reason-set! ps reason))
      ((equal? reason "MAX_TOKENS") (ps-stop-reason-set! ps "max_tokens")))
    (when (and (vector? parts) (not (ps-error ps)))
      (for-each
       (lambda (p)
         (let ((fc (json-alist-ref p "functionCall")) (s (json-alist-ref p "text")))
           (ps-thinking-blocks-set! ps (cons (cons #f (vector 'item p)) (ps-thinking-blocks ps)))
           (cond
             (fc
              (let* ((i (length (ps-tool-blocks ps))) (id (gemini-id fc i))
                     (name (json-alist-ref fc "name")) (args (json-alist-ref fc "args"))
                     (decls (and tools (json-alist-ref (vector-ref tools 0) "functionDeclarations"))))
                (if (and (string? id) (positive? (string-length id)) (string? name)
                         decls (equal? name (json-alist-ref (vector-ref decls 0) "name"))
                         (string? (json-alist-ref args "command")) (not (json-alist-ref fc "willContinue"))
                         (not (any (lambda (e) (equal? id (vector-ref (cdr e) 0))) (ps-tool-blocks ps))))
                    (begin (ps-ensure-tool-block! ps i id name)
                           (ps-append-tool-args! ps i (json->string args)))
                    (reject "Invalid Gemini function call."))))
             ((json-alist-ref p "thought") (ps-emit-thinking! ps s))
             (else (ps-emit-text! ps s)))))
       (vector->list parts)))))
