;;;; text.scm — UTF-8, display width, ANSI/OSC slicing, base64, and RFC 8259 JSON.
;;;;
;;;; Pure, allocation-conscious Scheme routines with zero external egg deps.

(import (chicken base)
        (chicken bitwise)
        (chicken condition)
        (chicken fixnum)
        (chicken port)
        (chicken string)
        (chicken format))

(define (condition->message exn)
  (if (condition? exn)
      (let ((msg (get-condition-property exn 'exn 'message #f))
            (args (get-condition-property exn 'exn 'arguments '())))
        (cond
          ((and (string? msg) (pair? args))
           (string-append msg ": " (str-join (map (lambda (a) (format "~A" a)) args) " ")))
          ((string? msg) msg)
          (else (format "~A" exn))))
      (format "~A" exn)))

;;; ---------------------------------------------------------------------------
;;; Core list / vector / hash-table helpers (zero external eggs)
;;; ---------------------------------------------------------------------------

(define (filter pred lst)
  (let loop ((xs lst) (acc '()))
    (cond ((null? xs) (reverse acc))
          ((pred (car xs)) (loop (cdr xs) (cons (car xs) acc)))
          (else (loop (cdr xs) acc)))))

(define (filter-map fn lst)
  (let loop ((xs lst) (acc '()))
    (if (null? xs)
        (reverse acc)
        (let ((r (fn (car xs))))
          (loop (cdr xs) (if r (cons r acc) acc))))))

(define (find pred lst)
  (let loop ((xs lst))
    (cond ((null? xs) #f)
          ((pred (car xs)) (car xs))
          (else (loop (cdr xs))))))

(define (any pred lst)
  (let loop ((xs lst))
    (cond ((null? xs) #f)
          ((pred (car xs)) => (lambda (v) v))
          (else (loop (cdr xs))))))

(define (take lst n)
  (let loop ((xs lst) (k n) (acc '()))
    (if (or (<= k 0) (null? xs))
        (reverse acc)
        (loop (cdr xs) (- k 1) (cons (car xs) acc)))))

(define (drop lst n)
  (let loop ((xs lst) (k n))
    (if (or (<= k 0) (null? xs))
        xs
        (loop (cdr xs) (- k 1)))))

(define (last lst)
  (let loop ((xs lst))
    (if (null? (cdr xs)) (car xs) (loop (cdr xs)))))

(define (append-map fn lst)
  (let loop ((xs lst) (acc '()))
    (if (null? xs)
        (reverse acc)
        (let push ((ys (fn (car xs))) (a acc))
          (if (null? ys)
              (loop (cdr xs) a)
              (push (cdr ys) (cons (car ys) a)))))))

(define (list-sum lst)
  (let loop ((xs lst) (acc 0))
    (if (null? xs) acc (loop (cdr xs) (+ acc (car xs))))))

(define (list-max lst default)
  (let loop ((xs lst) (best default))
    (if (null? xs) best (loop (cdr xs) (if (> (car xs) best) (car xs) best)))))

(define (list-min lst)
  (let loop ((xs (cdr lst)) (best (car lst)))
    (if (null? xs) best (loop (cdr xs) (if (< (car xs) best) (car xs) best)))))

(define (make-list n val)
  (let loop ((k n) (acc '()))
    (if (<= k 0) acc (loop (- k 1) (cons val acc)))))

(define (delete-duplicates lst)
  (let loop ((xs lst) (acc '()))
    (cond ((null? xs) (reverse acc))
          ((member (car xs) acc) (loop (cdr xs) acc))
          (else (loop (cdr xs) (cons (car xs) acc))))))

(define (vector-copy v)
  (let* ((n (vector-length v))
         (out (make-vector n)))
    (do ((i 0 (+ i 1))) ((= i n) out)
      (vector-set! out i (vector-ref v i)))))

(define (string-downcase s)
  (let* ((n (string-length s))
         (out (make-string n)))
    (do ((i 0 (+ i 1))) ((= i n) out)
      (string-set! out i (char-downcase (string-ref s i))))))

;;; Simple bucketed hash table (replaces srfi-69 with zero egg deps)
(define (simple-hash-key k)
  (cond
    ((string? k) (fnv1a-hash k))
    ((symbol? k) (fnv1a-hash (symbol->string k)))
    ((integer? k) (bitwise-and (abs k) #x3fffffff))
    (else (fnv1a-hash (call-with-output-string (lambda (o) (write k o)))))))

(define (make-hash-table #!optional (eq-fn equal?) (nbuckets 64))
  (vector eq-fn (make-vector nbuckets '())))

(define (ht-bucket-idx ht k)
  (modulo (simple-hash-key k) (vector-length (vector-ref ht 1))))

(define (ht-assoc eq-fn k alist)
  (let loop ((xs alist))
    (cond ((null? xs) #f)
          ((eq-fn (caar xs) k) (car xs))
          (else (loop (cdr xs))))))

(define (hash-table-ref/default ht k default)
  (let* ((eq-fn (vector-ref ht 0))
         (b (vector-ref (vector-ref ht 1) (ht-bucket-idx ht k)))
         (p (ht-assoc eq-fn k b)))
    (if p (cdr p) default)))

(define (hash-table-ref ht k)
  (let* ((eq-fn (vector-ref ht 0))
         (b (vector-ref (vector-ref ht 1) (ht-bucket-idx ht k)))
         (p (ht-assoc eq-fn k b)))
    (if p (cdr p) (error "hash-table-ref: key not found" k))))

(define (hash-table-set! ht k v)
  (let* ((eq-fn (vector-ref ht 0))
         (buckets (vector-ref ht 1))
         (idx (ht-bucket-idx ht k))
         (b (vector-ref buckets idx))
         (p (ht-assoc eq-fn k b)))
    (if p
        (set-cdr! p v)
        (vector-set! buckets idx (cons (cons k v) b)))))

(define (hash-table-delete! ht k)
  (let* ((eq-fn (vector-ref ht 0))
         (buckets (vector-ref ht 1))
         (idx (ht-bucket-idx ht k))
         (b (vector-ref buckets idx)))
    (vector-set! buckets idx (filter (lambda (p) (not (eq-fn (car p) k))) b))))

(define (hash-table-keys ht)
  (let* ((buckets (vector-ref ht 1))
         (n (vector-length buckets)))
    (let loop ((i 0) (acc '()))
      (if (= i n)
          acc
          (loop (+ i 1) (append (map car (vector-ref buckets i)) acc))))))

;;; ---------------------------------------------------------------------------
;;; String / list helpers
;;; ---------------------------------------------------------------------------

(define (str-join lst sep)
  (if (null? lst)
      ""
      (let loop ((xs (cdr lst)) (acc (list (car lst))))
        (if (null? xs)
            (string-concat-rev acc)
            (loop (cdr xs) (cons (car xs) (cons sep acc)))))))

(define (str-prefix? prefix str)
  (let ((plen (string-length prefix)))
    (and (<= plen (string-length str))
         (substring=? prefix str 0 0 plen))))

(define (str-suffix? suffix str)
  (let ((xlen (string-length suffix))
        (slen (string-length str)))
    (and (<= xlen slen)
         (let ((off (- slen xlen)))
           (let loop ((i 0))
             (or (= i xlen)
                 (and (char=? (string-ref suffix i) (string-ref str (+ off i)))
                      (loop (+ i 1)))))))))

(define (str-index-of str sub #!optional (start 0))
  (let ((slen (string-length str))
        (nlen (string-length sub)))
    (cond
      ((= nlen 0) start)
      ((or (< start 0) (> (+ start nlen) slen)) #f)
      (else
       (let ((i (string-search-from str slen sub nlen start)))
         (and (>= i 0) i))))))

(define (str-last-index-of str sub)
  (let ((slen (string-length str))
        (nlen (string-length sub)))
    (cond
      ((= nlen 0) slen)
      ((> nlen slen) #f)
      (else
       (let ((i (string-search-back str slen sub nlen)))
         (and (>= i 0) i))))))

(define (str-contains? str sub)
  (and (str-index-of str sub) #t))

(define (str-replace-all str from to)
  (let ((flen (string-length from)))
    (if (= flen 0)
        str
        (let loop ((pos 0) (acc '()))
          (let ((idx (str-index-of str from pos)))
            (if (not idx)
                (if (null? acc)
                    str
                    (string-concat-rev (cons (substring str pos) acc)))
                (loop (+ idx flen)
                      (cons to (cons (substring str pos idx) acc)))))))))

(define (str-trim-right str)
  (let loop ((i (string-length str)))
    (if (and (> i 0)
             (let ((c (string-ref str (- i 1))))
               (or (char=? c #\space) (char=? c #\tab) (char=? c #\return))))
        (loop (- i 1))
        (if (= i (string-length str)) str (substring str 0 i)))))

(define (str-trim-left str)
  (let ((len (string-length str)))
    (let loop ((i 0))
      (if (and (< i len)
               (let ((c (string-ref str i)))
                 (or (char=? c #\space) (char=? c #\tab) (char=? c #\return))))
          (loop (+ i 1))
          (if (zero? i) str (substring str i len))))))

(define (str-trim str)
  (let ((len (string-length str)))
    (let loop-l ((l 0))
      (if (and (< l len) (char-whitespace? (string-ref str l)))
          (loop-l (+ l 1))
          (let loop-r ((r len))
            (if (and (> r l) (char-whitespace? (string-ref str (- r 1))))
                (loop-r (- r 1))
                (if (and (zero? l) (= r len)) str (substring str l r))))))))

(define (str-split-lines str)
  (let loop ((start 0) (acc '()))
    (let ((nl (str-index-of str "\n" start)))
      (cond
        (nl
         (let ((end (if (and (> nl start) (char=? (string-ref str (- nl 1)) #\return))
                        (- nl 1) nl)))
           (loop (+ nl 1) (cons (substring str start end) acc))))
        ((null? acc) (list str))
        (else (reverse (cons (substring str start) acc)))))))

(define (str-repeat s n)
  (if (<= n 0)
      ""
      (let ((slen (string-length s)))
        (if (= slen 0)
            ""
            (let* ((total (* slen n))
                   (out (make-string total)))
              (do ((k 0 (+ k 1)) (pos 0 (+ pos slen)))
                  ((= k n) out)
                (string-copy-into! out pos total s slen)))))))

;;; ---------------------------------------------------------------------------
;;; UTF-8 decoding & encoding (strings in CHICKEN 5 are raw UTF-8 byte strings)
;;; ---------------------------------------------------------------------------

;; Decode one UTF-8 codepoint starting at byte offset `i`.
;; Returns (values codepoint next-byte-index).
(define (utf8-decode-at str i)
  (let* ((len (string-length str))
         (b0 (char->integer (string-ref str i))))
    (cond
      ((< b0 #x80) (values b0 (+ i 1)))
      ((and (= (bitwise-and b0 #xe0) #xc0) (< (+ i 1) len))
       (let ((b1 (char->integer (string-ref str (+ i 1)))))
         (values (bitwise-ior (arithmetic-shift (bitwise-and b0 #x1f) 6)
                              (bitwise-and b1 #x3f))
                 (+ i 2))))
      ((and (= (bitwise-and b0 #xf0) #xe0) (< (+ i 2) len))
       (let ((b1 (char->integer (string-ref str (+ i 1))))
             (b2 (char->integer (string-ref str (+ i 2)))))
         (values (bitwise-ior (arithmetic-shift (bitwise-and b0 #x0f) 12)
                              (arithmetic-shift (bitwise-and b1 #x3f) 6)
                              (bitwise-and b2 #x3f))
                 (+ i 3))))
      ((and (= (bitwise-and b0 #xf8) #xf0) (< (+ i 3) len))
       (let ((b1 (char->integer (string-ref str (+ i 1))))
             (b2 (char->integer (string-ref str (+ i 2))))
             (b3 (char->integer (string-ref str (+ i 3)))))
         (values (bitwise-ior (arithmetic-shift (bitwise-and b0 #x07) 18)
                              (arithmetic-shift (bitwise-and b1 #x3f) 12)
                              (arithmetic-shift (bitwise-and b2 #x3f) 6)
                              (bitwise-and b3 #x3f))
                 (+ i 4))))
      (else (values #xfffd (+ i 1))))))

(define (utf8-encode-cp cp)
  (cond
    ((or (< cp 0) (and (>= cp #xd800) (<= cp #xdfff)) (> cp #x10ffff))
     "\xef\xbf\xbd")
    ((< cp #x80)
     (string (integer->char cp)))
    ((< cp #x800)
     (string (integer->char (bitwise-ior #xc0 (arithmetic-shift cp -6)))
             (integer->char (bitwise-ior #x80 (bitwise-and cp #x3f)))))
    ((< cp #x10000)
     (string (integer->char (bitwise-ior #xe0 (arithmetic-shift cp -12)))
             (integer->char (bitwise-ior #x80 (bitwise-and (arithmetic-shift cp -6) #x3f)))
             (integer->char (bitwise-ior #x80 (bitwise-and cp #x3f)))))
    (else
     (string (integer->char (bitwise-ior #xf0 (arithmetic-shift cp -18)))
             (integer->char (bitwise-ior #x80 (bitwise-and (arithmetic-shift cp -12) #x3f)))
             (integer->char (bitwise-ior #x80 (bitwise-and (arithmetic-shift cp -6) #x3f)))
             (integer->char (bitwise-ior #x80 (bitwise-and cp #x3f)))))))

(define (utf8-prev-index str i)
  (let loop ((p (- i 1)))
    (if (<= p 0)
        0
        (if (= (bitwise-and (char->integer (string-ref str p)) #xc0) #x80)
            (loop (- p 1))
            p))))

;;; ---------------------------------------------------------------------------
;;; ANSI / OSC escape scanning & terminal column utilities
;;; ---------------------------------------------------------------------------

(define (ansi-sgr? seq)
  (let ((len (string-length seq)))
    (and (>= len 3)
         (= (char->integer (string-ref seq 0)) 27)
         (char=? (string-ref seq 1) #\[)
         (char=? (string-ref seq (- len 1)) #\m))))

(define (strip-terminal-sequences str)
  (let ((len (string-length str)))
    (let loop ((i 0) (acc '()))
      (if (>= i len)
          (string-concat-rev acc)
          (let ((end (ansi-seq-end str i)))
            (if end
                (loop end acc)
                (let scan ((j (+ i 1)))
                  (if (or (>= j len) (= (char->integer (string-ref str j)) 27))
                      (loop j (cons (substring str i j) acc))
                      (scan (+ j 1))))))))))

;; Paths and session names are data, not terminal escapes or OSC terminators.
(define (terminal-label s)
  (let ((len (string-length s)))
    ;; Fast path: printable ASCII without ESC/C0/DEL needs zero allocations.
    (let scan ((i 0))
      (if (>= i len)
          s
          (let ((b (char->integer (string-ref s i))))
            (if (and (>= b 32) (< b 127))
                (scan (+ i 1))
                (let ((clean (strip-terminal-sequences s)))
                  (let loop ((j 0) (out '()))
                    (if (>= j (string-length clean))
                        (string-concat-rev out)
                        (receive (cp next) (utf8-decode-at clean j)
                          (loop next (cons (if (or (< cp 32) (<= 127 cp 159))
                                               " "
                                               (utf8-encode-cp cp))
                                           out))))))))))))

(define (visible-width str)
  (sys-visible-width str))

;; Track active SGR prefix string (reset on \x1b[0m or \x1b[m).
(define (sgr-accumulate active seq)
  (if (or (string=? seq "\x1b[0m") (string=? seq "\x1b[m"))
      ""
      (string-append active seq)))

;; Slice `str` by terminal columns [start-col, start-col + max-cols).
;; Preserves active SGR before the cut and closes with \x1b[0m if styled.
(define (slice-by-column str start-col max-cols #!optional (strict? #t))
  (if (<= max-cols 0)
      ""
      (let ((len (string-length str))
            (end-col (+ start-col max-cols)))
        (let loop ((i 0) (col 0) (active "") (started? #f) (acc '()))
          (if (>= i len)
              (let ((body (string-concat-rev acc)))
                (if (and started? (not (string=? active "")))
                    (string-append body "\x1b[0m")
                    body))
              (let ((esc-end (ansi-seq-end str i)))
                (if esc-end
                    (let ((seq (substring str i esc-end)))
                      (if (ansi-sgr? seq)
                          (let ((next-active (sgr-accumulate active seq)))
                            (loop esc-end col next-active started?
                                  (if started? (cons seq acc) acc)))
                          (loop esc-end col active started? acc)))
                    (receive (cp next) (utf8-decode-at str i)
                      (let ((cw (char-wcwidth cp)))
                        (cond
                          ((<= (+ col cw) start-col)
                           (loop next (+ col cw) active started? acc))
                          ((and (= cw 0) (not started?))
                           (loop next col active started? acc))
                          ((>= col end-col)
                           (let ((body (string-concat-rev acc)))
                             (if (and started? (not (string=? active "")))
                                 (string-append body "\x1b[0m")
                                 body)))
                          ((and strict? (> (+ col cw) end-col))
                           (let ((body (string-concat-rev acc)))
                             (if (and started? (not (string=? active "")))
                                 (string-append body "\x1b[0m")
                                 body)))
                          ((< col start-col)
                           ;; Wide char straddling start-col: emit space for right half
                           (let ((acc1 (if (not started?)
                                           (if (string=? active "") '() (list active))
                                           acc)))
                             (loop next (+ col cw) active #t (cons " " acc1))))
                          (else
                           (let ((acc1 (if (not started?)
                                           (if (string=? active "") '() (list active))
                                           acc)))
                             (loop next (+ col cw) active #t
                                   (cons (substring str i next) acc1))))))))))))))

(define (truncate-to-width str width #!optional (ellipsis "…"))
  (if (<= width 0)
      ""
      (let ((vw (visible-width str)))
        (if (<= vw width)
            str
            (let ((ew (visible-width ellipsis)))
              (if (<= width ew)
                  (slice-by-column ellipsis 0 width #t)
                  (string-append (slice-by-column str 0 (- width ew) #t) ellipsis)))))))

;; Head-truncate plain text without inserting ANSI resets (safe over bg cards).
(define (head-truncate-to-width text width)
  (if (<= (visible-width text) width)
      text
      (if (<= width 1)
          "…"
          (let ((len (string-length text))
                (limit (- width 1)))
            (let loop ((i 0) (w 0))
              (if (>= i len)
                  text
                  (receive (cp next) (utf8-decode-at text i)
                    (let ((cw (char-wcwidth cp)))
                      (if (> (+ w cw) limit)
                          (string-append (substring text 0 i) "…")
                          (loop next (+ w cw)))))))))))

;; Word-wrap ANSI-styled text into rows of at most `width` cells.
;; Preserves active SGR codes across wrapped rows.
(define (wrap-text-with-ansi text width)
  (let ((w (max 1 width)))
    (append-map (lambda (line) (wrap-single-line-ansi line w #f))
                (str-split-lines text))))

(define (osc8-open-link? seq)
  (and (str-prefix? "\x1b]8;" seq)
       (not (str-suffix? ";\x07" seq))
       (not (str-suffix? ";\x1b\\" seq))))

(define (osc8-close-link? seq)
  (or (string=? seq "\x1b]8;;\x07")
      (string=? seq "\x1b]8;;\x1b\\")))

;; The URI of the OSC-8 hyperlink over column col of str, or #f. An OSC 8 with an
;; empty URI, such as a clean-copy marker, ends the link.
(define (osc8-url-at str col)
  (let ((len (string-length str)))
    (let loop ((i 0) (c 0) (url #f))
      (if (>= i len)
          #f
          (let ((esc-end (ansi-seq-end str i)))
            (if esc-end
                (let ((seq (substring str i esc-end)))
                  (loop esc-end c
                        (if (str-prefix? "\x1b]8;" seq)
                            ;; ESC ] 8 ; params ; URI, then BEL or ESC \
                            (let ((semi (str-index-of seq ";" 4))
                                  (end (- (string-length seq) (if (str-suffix? "\x07" seq) 1 2))))
                              (and semi (< (+ semi 1) end) (substring seq (+ semi 1) end)))
                            url)))
                (receive (cp next) (utf8-decode-at str i)
                  (let ((c2 (+ c (char-wcwidth cp))))
                    (if (< col c2) url (loop next c2 url))))))))))

;; Word-wrap a single ANSI line in O(N) time using byte-range slices (zero per-char
;; string copies), keeping ANSI SGR and OSC-8 hyperlink state across wrapped rows.
(define (wrap-single-line-ansi line width mark)
  (if (<= (visible-width line) width)
      (list line)
      (let ((len (string-length line)))
        (define (add-row rows start row)
          (cons (if (and mark (pair? rows))
                    (mark (car rows) (char=? (string-ref line (- start 1)) #\space) row)
                    row)
                rows))
        (define (emit-row pfx start end act lnk)
          (string-append pfx
                         (if (< start end) (substring line start end) "")
                         (if (string=? lnk "") "" "\x1b]8;;\x07")
                         (if (string=? act "") "" "\x1b[0m")))
        (let loop ((i 0) (seg-start 0) (prefix "") (row-w 0) (active "") (link "")
                   (sp-end #f) (sp-next 0) (sp-active "") (sp-link "")
                   (rows '()))
          (if (>= i len)
              (let ((tail (if (< seg-start len) (substring line seg-start len) "")))
                (reverse (add-row rows seg-start (if (string=? prefix "") tail (string-append prefix tail)))))
              (let ((b (char->integer (string-ref line i))))
                (cond
                  ;; Escape sequence: update active SGR / OSC-8 state in-place without copying
                  ((= b 27)
                   (let* ((esc-end (or (ansi-seq-end line i) (+ i 1)))
                          (seq (substring line i esc-end))
                          (next-active (if (ansi-sgr? seq)
                                           (sgr-accumulate active seq)
                                           active))
                          (next-link (cond
                                       ((osc8-open-link? seq) seq)
                                       ((osc8-close-link? seq) "")
                                       (else link))))
                     (loop esc-end seg-start prefix row-w next-active next-link
                           sp-end sp-next sp-active sp-link rows)))
                  ;; ASCII space: record potential break point
                  ((= b 32)
                   (if (<= (+ row-w 1) width)
                       (loop (+ i 1) seg-start prefix (+ row-w 1) active link
                             i (+ i 1) active link rows)
                       ;; Space at exact end of line: drop trailing space and break
                       (let ((closed (emit-row prefix seg-start i active link)))
                         (loop (+ i 1) (+ i 1) (string-append link active) 0 active link
                               #f 0 "" "" (add-row rows seg-start closed)))))
                  ;; Printable ASCII fast path (cw = 1, next = i + 1)
                  ((and (> b 32) (< b 127))
                   (cond
                     ((<= (+ row-w 1) width)
                      (loop (+ i 1) seg-start prefix (+ row-w 1) active link
                            sp-end sp-next sp-active sp-link rows))
                     (sp-end
                      (let ((closed (emit-row prefix seg-start sp-end sp-active sp-link)))
                        (loop sp-next sp-next (string-append sp-link sp-active) 0 sp-active sp-link
                              #f 0 "" "" (add-row rows seg-start closed))))
                     ((> row-w 0)
                      (let ((closed (emit-row prefix seg-start i active link)))
                        (loop i i (string-append link active) 0 active link
                              #f 0 "" "" (add-row rows seg-start closed))))
                     (else
                      (loop (+ i 1) seg-start prefix 1 active link #f 0 "" "" rows))))
                  ;; Non-ASCII / control character
                  (else
                   (receive (cp next) (utf8-decode-at line i)
                     (let ((cw (char-wcwidth cp)))
                       (cond
                         ((<= (+ row-w cw) width)
                          (loop next seg-start prefix (+ row-w cw) active link
                                sp-end sp-next sp-active sp-link rows))
                         (sp-end
                          (let ((closed (emit-row prefix seg-start sp-end sp-active sp-link)))
                            (loop sp-next sp-next (string-append sp-link sp-active) 0 sp-active sp-link
                                  #f 0 "" "" (add-row rows seg-start closed))))
                         ((> row-w 0)
                          (let ((closed (emit-row prefix seg-start i active link)))
                            (loop i i (string-append link active) 0 active link
                                  #f 0 "" "" (add-row rows seg-start closed))))
                         (else
                          (loop next seg-start prefix cw active link #f 0 "" "" rows)))))))))))))

;;; ---------------------------------------------------------------------------
;;; Base64 encoder (for OSC 52 clipboard payloads)
;;; ---------------------------------------------------------------------------

(define *b64-alphabet*
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")

(define (base64-encode str)
  (let* ((len (string-length str))
         (out-len (* 4 (quotient (+ len 2) 3)))
         (out (make-string out-len #\=)))
    (let loop ((i 0) (j 0))
      (if (>= i len)
          out
          (let* ((b0 (char->integer (string-ref str i)))
                 (has1 (< (+ i 1) len))
                 (has2 (< (+ i 2) len))
                 (b1 (if has1 (char->integer (string-ref str (+ i 1))) 0))
                 (b2 (if has2 (char->integer (string-ref str (+ i 2))) 0))
                 (n (bitwise-ior (arithmetic-shift b0 16)
                                 (arithmetic-shift b1 8)
                                 b2)))
            (string-set! out j       (string-ref *b64-alphabet* (bitwise-and (arithmetic-shift n -18) 63)))
            (string-set! out (+ j 1) (string-ref *b64-alphabet* (bitwise-and (arithmetic-shift n -12) 63)))
            (when has1
              (string-set! out (+ j 2) (string-ref *b64-alphabet* (bitwise-and (arithmetic-shift n -6) 63))))
            (when has2
              (string-set! out (+ j 3) (string-ref *b64-alphabet* (bitwise-and n 63))))
            (loop (+ i 3) (+ j 4)))))))

(define (base64url-encode str)
  (let* ((s (base64-encode str))
         (s1 (str-replace-all (str-replace-all s "+" "-") "/" "_")))
    (let loop ((n (string-length s1)))
      (if (and (> n 0) (char=? (string-ref s1 (- n 1)) #\=))
          (loop (- n 1))
          (substring s1 0 n)))))

(define (b64-val ch)
  (let ((b (char->integer ch)))
    (cond
      ((and (>= b 65) (<= b 90))  (- b 65))
      ((and (>= b 97) (<= b 122)) (+ (- b 97) 26))
      ((and (>= b 48) (<= b 57))  (+ (- b 48) 52))
      ((or (= b 43) (= b 45))     62) ;; + or -
      ((or (= b 47) (= b 95))     63) ;; / or _
      (else -1))))

(define (base64url-decode str)
  (let* ((len (string-length str))
         (clean (call-with-output-string
                  (lambda (p)
                    (do ((i 0 (+ i 1))) ((= i len))
                      (let ((c (string-ref str i)))
                        (when (>= (b64-val c) 0) (write-char c p)))))))
         (clen (string-length clean)))
    (call-with-output-string
      (lambda (out)
        (let loop ((i 0))
          (when (< (+ i 1) clen)
            (let* ((v0 (b64-val (string-ref clean i)))
                   (v1 (b64-val (string-ref clean (+ i 1))))
                   (has2 (< (+ i 2) clen))
                   (has3 (< (+ i 3) clen))
                   (v2 (if has2 (b64-val (string-ref clean (+ i 2))) 0))
                   (v3 (if has3 (b64-val (string-ref clean (+ i 3))) 0))
                   (n (bitwise-ior (arithmetic-shift v0 18)
                                   (arithmetic-shift v1 12)
                                   (arithmetic-shift v2 6)
                                   v3)))
              (write-char (integer->char (bitwise-and (arithmetic-shift n -16) 255)) out)
              (when has2 (write-char (integer->char (bitwise-and (arithmetic-shift n -8) 255)) out))
              (when has3 (write-char (integer->char (bitwise-and n 255)) out))
              (loop (+ i 4)))))))))

(define (url-encode str)
  (let ((hex "0123456789ABCDEF")
        (len (string-length str)))
    (call-with-output-string
      (lambda (out)
        (do ((i 0 (+ i 1))) ((= i len))
          (let* ((c (string-ref str i))
                 (b (char->integer c)))
            (if (or (and (>= b 65) (<= b 90))
                    (and (>= b 97) (<= b 122))
                    (and (>= b 48) (<= b 57))
                    (memv c '(#\- #\_ #\. #\~)))
                (write-char c out)
                (begin
                  (write-char #\% out)
                  (write-char (string-ref hex (arithmetic-shift b -4)) out)
                  (write-char (string-ref hex (bitwise-and b 15)) out)))))))))

(define (hex-digit-val c)
  (cond
    ((and (char>=? c #\0) (char<=? c #\9)) (- (char->integer c) 48))
    ((and (char>=? c #\a) (char<=? c #\f)) (+ 10 (- (char->integer c) 97)))
    ((and (char>=? c #\A) (char<=? c #\F)) (+ 10 (- (char->integer c) 65)))
    (else #f)))

(define (url-decode str)
  (let ((len (string-length str)))
    (call-with-output-string
      (lambda (out)
        (let loop ((i 0))
          (when (< i len)
            (let ((c (string-ref str i)))
              (cond
                ((char=? c #\+) (write-char #\space out) (loop (+ i 1)))
                ((and (char=? c #\%) (< (+ i 2) len)
                      (hex-digit-val (string-ref str (+ i 1)))
                      (hex-digit-val (string-ref str (+ i 2))))
                 (let ((hi (hex-digit-val (string-ref str (+ i 1))))
                       (lo (hex-digit-val (string-ref str (+ i 2)))))
                   (write-char (integer->char (+ (* hi 16) lo)) out)
                   (loop (+ i 3))))
                (else (write-char c out) (loop (+ i 1)))))))))))

(define (parse-query-string qs)
  (if (or (not (string? qs)) (= (string-length qs) 0))
      '()
      (filter-map
       (lambda (part)
         (let ((eq (str-index-of part "=")))
           (if eq
               (cons (url-decode (substring part 0 eq))
                     (url-decode (substring part (+ eq 1))))
               (and (> (string-length part) 0) (cons (url-decode part) "")))))
       (string-split qs "&"))))

;;; ---------------------------------------------------------------------------
;;; RFC 8259 JSON parser & serializer
;;; Representation:
;;;   object -> alist (("k" . v) ...)   (empty object = '())
;;;   array  -> vector #(v ...)
;;;   string -> string
;;;   number -> number
;;;   bool   -> #t / #f
;;;   null   -> 'null
;;; ---------------------------------------------------------------------------

;; key's value in obj, or default when obj is not an object or has no such key.
(define (json-alist-ref obj key #!optional (default #f))
  (let loop ((xs obj))
    (cond ((not (and (pair? xs) (pair? (car xs)))) default)
          ((equal? (caar xs) key) (cdar xs))
          (else (loop (cdr xs))))))

(define (json-object? v)
  (or (null? v) (and (pair? v) (pair? (car v)) (string? (caar v)))))

;; Each reader returns a value and the position after it.
(define (json-space-end str i len)
  (let loop ((i i))
    (if (fx< i len)
        (case (string-ref str i)
          ((#\space #\newline #\tab #\return) (loop (fx+ i 1)))
          (else i))
        i)))

(define (json-char? str i len c)
  (and (fx< i len) (char=? (string-ref str i) c)))

(define (json-read-string str i len)
  (let* ((start (out-length))
         (end (json-string-end str i len)))
    (when (fx< end 0) (error "json-parse: malformed string"))
    (values (if (fx= (out-length) start)
                (substring str i (fx- end 1))
                (out-take! start))
            end)))

(define (json-read-number str i len)
  (let scan ((j (fx+ i 1)))
    (if (and (fx< j len)
             (let ((c (string-ref str j)))
               (or (char-numeric? c) (memv c '(#\- #\+ #\. #\e #\E)))))
        (scan (fx+ j 1))
        (let ((n (string->number (substring str i j))))
          (unless n (error "json-parse: invalid number"))
          (values n j)))))

(define (json-read-word str i len word value)
  (let ((end (fx+ i (string-length word))))
    (unless (and (fx<= end len) (string=? (substring str i end) word))
      (error "json-parse: unexpected text" (substring str i (min len (fx+ i 20)))))
    (values value end)))

(define (json-read-array str i len)
  (let ((i (json-space-end str i len)))
    (if (json-char? str i len #\])
        (values (vector) (fx+ i 1))
        (let loop ((i i) (acc '()))
          (receive (val end) (json-read str i len)
            (let ((xs (cons val acc)) (j (json-space-end str end len)))
              (cond ((json-char? str j len #\,) (loop (fx+ j 1) xs))
                    ((json-char? str j len #\]) (values (list->vector (reverse xs)) (fx+ j 1)))
                    (else (error "json-parse: expected ',' or ']' in array")))))))))

(define (json-read-object str i len)
  (let ((i (json-space-end str i len)))
    (if (json-char? str i len #\})
        (values '() (fx+ i 1))
        (let loop ((i i) (acc '()))
          (unless (json-char? str i len #\") (error "json-parse: expected string key in object"))
          (receive (key end) (json-read-string str (fx+ i 1) len)
            (let ((colon (json-space-end str end len)))
              (unless (json-char? str colon len #\:) (error "json-parse: expected ':' after key"))
              (receive (val end) (json-read str (fx+ colon 1) len)
                (let ((xs (cons (cons key val) acc)) (j (json-space-end str end len)))
                  (cond ((json-char? str j len #\,) (loop (json-space-end str (fx+ j 1) len) xs))
                        ((json-char? str j len #\}) (values (reverse xs) (fx+ j 1)))
                        (else (error "json-parse: expected ',' or '}' in object")))))))))))

(define (json-read str i len)
  (let ((i (json-space-end str i len)))
    (when (fx>= i len) (error "json-parse: unexpected end of input"))
    (case (string-ref str i)
      ((#\") (json-read-string str (fx+ i 1) len))
      ((#\{) (json-read-object str (fx+ i 1) len))
      ((#\[) (json-read-array str (fx+ i 1) len))
      ((#\t) (json-read-word str i len "true" #t))
      ((#\f) (json-read-word str i len "false" #f))
      ((#\n) (json-read-word str i len "null" 'null))
      ((#\- #\0 #\1 #\2 #\3 #\4 #\5 #\6 #\7 #\8 #\9) (json-read-number str i len))
      (else (error "json-parse: unexpected character" (string-ref str i))))))

(define (json-parse str)
  (let ((len (string-length str)))
    (receive (val pos) (json-read str 0 len)
      (let ((end (json-space-end str pos len)))
        (when (fx< end len)
          (error "json-parse: trailing garbage" (substring str end (min len (fx+ end 20)))))
        val))))

(define (json-parse-safe str)
  (handle-exceptions exn #f (values (json-parse str))))

(define (json-indent! depth)
  (out-add-char! #\newline)
  (out-add-char! #\space (fx* depth 2)))

;; Write the members without the enclosing braces.
(define (json-add-fields! fields pretty? depth)
  (let loop ((xs fields))
    (when (pair? xs)
      (unless (eq? xs fields) (out-add-char! #\,))
      (when pretty? (json-indent! depth))
      (out-add-json-string! (caar xs))
      (out-add! (if pretty? ": " ":"))
      (json-add! (cdar xs) pretty? depth)
      (loop (cdr xs)))))

(define (json-add! val pretty? depth)
  (cond
    ((string? val) (out-add-json-string! val))
    ((eq? val 'null) (out-add! "null"))
    ((eq? val #t) (out-add! "true"))
    ((eq? val #f) (out-add! "false"))
    ((number? val)
     (out-add! (if (and (inexact? val) (not (finite? val))) "null" (number->string val))))
    ((vector? val)
     (if (fx= (vector-length val) 0)
         (out-add! "[]")
         (begin
           (out-add-char! #\[)
           (do ((i 0 (fx+ i 1)))
               ((fx= i (vector-length val)))
             (json-add-element! (vector-ref val i) i pretty? (fx+ depth 1)))
           (when pretty? (json-indent! depth))
           (out-add-char! #\]))))
    ((null? val) (out-add! "{}"))
    ((json-object? val)
     (out-add-char! #\{)
     (json-add-fields! val pretty? (fx+ depth 1))
     (when pretty? (json-indent! depth))
     (out-add-char! #\}))
    (else (error "json-add!: unsupported value" val))))

(define (json-add-element! val i pretty? depth)
  (when (fx> i 0) (out-add-char! #\,))
  (when pretty? (json-indent! depth))
  (json-add! val pretty? depth))

(define (json->string val)
  (let ((start (out-length)))
    (json-add! val #f 0)
    (out-take! start)))

(define (json->pretty-string val)
  (let ((start (out-length)))
    (json-add! val #t 0)
    (out-take! start)))
