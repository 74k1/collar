;;;; prices.scm -- what a call costs: OpenRouter's public list of models and their prices.
;;;;
;;;; prices.sexp has one row per model: (name max-output tier ... (context tokens)). A tier is
;;;; (min-prompt-tokens input cached-input output) in US dollars per token, the highest first.
;;;; When the file is a day old, a call starts `collar _prices` to replace it: the list is 1 MB,
;;;; too much to parse between two frames.

(define *prices-url* "https://openrouter.ai/api/v1/models")
(define *prices-ttl-s* 86400)
(define *prices-retry-s* 600)
(define *prices-pid* #f)                 ; the running `collar _prices`
(define *prices-asked* 0)                ; when this process last started one
(define *prices* '())
(define *prices-mtime* #f)               ; of the file that *prices* was read from

(define (prices-path) (make-pathname (collar-state-dir) "prices.sexp"))

;; "anthropic/claude-opus-5.6" and Claude Code's "claude-opus-5-6" are one model.
(define (price-name id)
  (let ((slash (str-last-index-of id "/")))
    (str-replace-all (string-downcase (if slash (substring id (+ slash 1) (string-length id)) id)) "." "-")))

(define (price-tier p)
  (define (rate key)
    (let* ((v (json-alist-ref p key #f))
           (n (and (string? v) (string->number v))))
      (and n (real? n) (<= 0 n 1) (exact->inexact n))))
  (let ((in (rate "prompt")) (out (rate "completion")))
    (and in out
         ;; Input that was not cached is written to the cache, and some charge more for that
         (list (json-alist-ref p "min_prompt_tokens" 0)
               (max in (or (rate "input_cache_write") 0.0))
               (or (rate "input_cache_read") in)
               out))))

;; Not for a variant such as "x:batch". Prices for a time of day are left out.
(define (price-row m)
  (let* ((id (json-alist-ref m "id" #f))
         (pricing (json-alist-ref m "pricing" #f))
         (base (price-tier pricing))
         (overrides (json-alist-ref pricing "overrides" #f))
         (cap (json-alist-ref (json-alist-ref m "top_provider" #f) "max_completion_tokens" #f))
         (window (json-alist-ref m "context_length" #f)))
    (and (string? id) (not (str-index-of id ":")) base
         (append
          (list (price-name id) (and (number? cap) cap))
          (sort (cons base (filter-map
                            (lambda (o) (and (number? (json-alist-ref o "min_prompt_tokens" #f)) (price-tier o)))
                            (if (vector? overrides) (vector->list overrides) '())))
                (lambda (a b) (> (car a) (car b))))
          (if (number? window) `((context ,window)) '())))))

(define (prices-parse raw)
  (let ((data (json-alist-ref (json-parse-safe raw) "data" #f)))
    (if (vector? data) (filter-map price-row (vector->list data)) '())))

;; `collar _prices`
(define (prices-main)
  (let* ((res (auth-curl-sync "GET" *prices-url* '() #f 60))
         (rows (if (eqv? (car res) 200) (prices-parse (cdr res)) '())))
    (if (null? rows)
        1
        (begin
          (write-file-atomic! (prices-path)
                              (call-with-output-string (lambda (p) (write (cons 'collar-prices-v1 rows) p)))
                              #o600)
          0))))

(define (prices-refresh!)
  (when (and *prices-pid* (proc-wait-nb *prices-pid*))
    (set! *prices-pid* #f))
  (let ((now (now-epoch))
        (mtime (file-mtime-ms (prices-path))))
    (when (and (not *prices-pid*)
               (>= (- now *prices-asked*) *prices-retry-s*)
               (or (not mtime) (>= (- now (quotient mtime 1000)) *prices-ttl-s*)))
      (set! *prices-asked* now)
      (let ((proc (proc-spawn (list (self-exe-path) "_prices") '() #f #f)))
        (when proc
          (fd-close! (vector-ref proc 1))
          (set! *prices-pid* (vector-ref proc 0)))))))

;; The row of the longest listed name that `model` is, or continues after a separator
;; ("claude-haiku-4-5-20251001"), or #f.
(define (price-find model)
  (let ((mtime (file-mtime-ms (prices-path))))
    (unless (equal? mtime *prices-mtime*)
      (let ((form (read-sexp-file (prices-path))))
        (set! *prices* (if (and (pair? form) (eq? (car form) 'collar-prices-v1)) (cdr form) '()))
        (set! *prices-mtime* mtime))))
  (let* ((name (price-name model)) (len (string-length name)))
    (let loop ((rows *prices*) (best #f))
      (if (null? rows)
          best
          (let* ((row (car rows)) (n (string-length (car row))))
            (loop (cdr rows)
                  (if (and (str-prefix? (car row) name)
                           (or (= n len)
                               (let ((c (string-ref name n))) (not (or (char-alphabetic? c) (char-numeric? c)))))
                           (or (not best) (> n (string-length (car best)))))
                      row
                      best)))))))

(define (price-max-output model)
  (let ((row (price-find model))) (and row (cadr row))))

;; The window in tokens, or #f.
(define (price-context model)
  (let* ((row (price-find model)) (c (and row (assq 'context (cddr row)))))
    (and c (cadr c))))

;; A model that is not listed counts as 3 and 15 dollars per million, so that a budget still ends.
(define *price-unlisted* '(0 3e-6 3e-7 15e-6))

(define (model-rates model in)
  (let ((row (price-find model)))
    (and row (find (lambda (t) (and (number? (car t)) (>= in (car t)))) (cddr row)))))

;; What a call cost: what its provider said, else the list price of its tokens.
(define (usage-cost model usage)
  (or (vector-ref usage 3)
      (let* ((in (vector-ref usage 0))
             (cached (vector-ref usage 1))
             (tier (or (model-rates model in) *price-unlisted*)))
        (+ (* (max 0 (- in cached)) (cadr tier))
           (* cached (caddr tier))
           (* (vector-ref usage 2) (cadddr tier))))))
