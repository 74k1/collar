;;;; find.scm — Ctrl+F: find text in the conversation, in the rows that the screen shows of it.

;; #f, or (vector query rows at) while a search is open: the content rows that contain the
;; query, the last one first, and the place in them of the row it is at.
(define *find* #f)

(define (find-row f)
  (let ((rows (vector-ref f 1)))
    (and (pair? rows) (list-ref rows (vector-ref f 2)))))

;; The places of the query in a row, as (column . column after it). Case does not count.
(define (find-spans row query)
  (let* ((plain (strip-terminal-sequences row))
         (low (string-downcase plain))
         (q (string-downcase query))
         (n (string-length q)))
    (let loop ((from 0) (acc '()))
      (let ((i (and (> n 0) (str-index-of low q from))))
        (if i
            (let ((col (visible-width (substring plain 0 i))))
              (loop (+ i n) (cons (cons col (+ col (visible-width (substring plain i (+ i n))))) acc)))
            (reverse acc))))))

(define (find-rows content query)
  (let ((q (string-downcase query)))
    (let loop ((i 0) (acc '()))
      (cond ((or (string=? q "") (= i (vector-length content))) acc)
            ((str-index-of (string-downcase (strip-terminal-sequences (vector-ref content i))) q)
             (loop (+ i 1) (cons i acc)))
            (else (loop (+ i 1) acc))))))

;; Go to the last match that `ok?` accepts, or stay with the match at the far end.
(define (tui-find! ts query ok?)
  (let* ((rows (find-rows (ts-content-vec ts) query))
         (at (let loop ((rs rows) (i 0))
               (cond ((null? rs) (max 0 (- (length rows) 1)))
                     ((ok? (car rs)) i)
                     (else (loop (cdr rs) (+ i 1)))))))
    (set! *find* (vector query rows at))
    (let ((row (find-row *find*)) (top (ts-scroll-top ts)) (h (tui-viewport-height ts)))
      (when (and row (not (< (- top 1) row (+ top h))))
        (tui-scroll-by! ts (- row (quotient h 2) top))))
    (ts-dirty?-set! ts #t)))

(define (tui-find-key! ts key)
  (let* ((query (vector-ref *find* 0))
         (row (find-row *find*))
         (bottom (+ (ts-scroll-top ts) (tui-viewport-height ts))))
    (cond
      ((memq key '(esc ctrl-c)) (set! *find* #f) (ts-dirty?-set! ts #t))
      ((memq key '(enter up ctrl-f ctrl-p)) (when row (tui-find! ts query (lambda (r) (< r row)))))
      ((memq key '(down ctrl-n))
       (when row
         (let ((later (filter (lambda (r) (> r row)) (vector-ref *find* 1))))
           (when (pair? later) (tui-find! ts query (lambda (r) (= r (last later))))))))
      ((memq key '(page-up page-down))
       (tui-scroll-by! ts (* (if (eq? key 'page-up) -1 1) (max 1 (- (tui-viewport-height ts) 4)))))
      ((eq? key 'ctrl-u) (tui-find! ts "" (lambda (r) #t)))
      ((and (eq? key 'backspace) (> (string-length query) 0))
       (tui-find! ts (substring query 0 (utf8-prev-index query (string-length query))) (lambda (r) (< r bottom))))
      ((string? key)
       (tui-find! ts (string-append query (terminal-label key))
                  (lambda (r) (if row (<= r row) (< r bottom))))))))

(define (find-render cols)
  (let* ((query (vector-ref *find* 0))
         (rows (vector-ref *find* 1))
         (n (length rows))
         (count (cond ((string=? query "") "")
                      ((= n 0) "no match · ")
                      (else (string-append "row " (number->string (- n (vector-ref *find* 2)))
                                           " of " (number->string n) " · "))))
         (hint (string-append count (if (> n 1) "↑↓ move · " "") "esc close"))
         (room (max 4 (- cols (visible-width hint) 9)))
         (w (visible-width query))
         (shown (if (> w room) (slice-by-column query (- w room) room #t) query)))
    (list (dock-separator-row cols)
          (truncate-to-width
           (string-append " " (theme-fg 'accent "find ") shown "\x1b[7m \x1b[27m "
                          (theme-fg 'dim hint))
           cols "…"))))

;; Mark the matches on the screen: the row the search is at in reverse, others underlined.
(define (find-mark! screen top height)
  (when (> (string-length (vector-ref *find* 0)) 0)
    (do ((r 0 (+ r 1)))
        ((= r height))
      (let ((line (vector-ref screen r)))
        (for-each
         (lambda (span)
           (set! line
                 (if (eqv? (+ top r) (find-row *find*))
                     (highlight-line-range line (car span) (cdr span))
                     (string-append (slice-by-column line 0 (car span) #t)
                                    "\x1b[4m"
                                    (slice-by-column line (car span) (- (cdr span) (car span)) #t)
                                    "\x1b[24m"
                                    (slice-by-column line (cdr span) (max 0 (- (visible-width line) (cdr span))) #t)))))
         (find-spans line (vector-ref *find* 0)))
        (vector-set! screen r line)))))
