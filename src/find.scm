;;;; find.scm — Ctrl+F: find text in the conversation, in the rows that the screen shows of it.

;; #f, or (vector query matches at stepped?) while a search is open: the matches in the
;; content rows as (row column . column after it), the last one first; the one it is at, or #f;
;; and whether the last key went to another match.
(define *find* #f)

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

(define (find-matches content query)
  (let loop ((i 0) (acc '()))
    (if (or (string=? query "") (= i (vector-length content)))
        acc
        (loop (+ i 1)
              (append (reverse (map (lambda (span) (cons i span)) (find-spans (vector-ref content i) query)))
                      acc)))))

(define (find-before? a b)
  (or (< (car a) (car b))
      (and (= (car a) (car b)) (< (cadr a) (cadr b)))))

;; Go to the match that `pick` takes from the list of them, or to the last if it takes none.
(define (tui-find! ts query pick #!optional (stepped? #f))
  (let* ((matches (find-matches (ts-content-vec ts) query))
         (at (and (pair? matches) (or (pick matches) (car matches)))))
    (set! *find* (vector query matches at stepped?))
    (when at
      (let ((row (car at)) (top (ts-scroll-top ts)) (h (tui-viewport-height ts)))
        (unless (< (- top 1) row (+ top h))
          (tui-scroll-by! ts (- row (quotient h 2) top)))))
    (ts-dirty?-set! ts #t)))

;; With vi keys n and N go on from match to match, until the query is typed further.
(define (find-vi-steps?)
  (and *vim-keys?* (vector-ref *find* 3)))

(define (tui-find-key! ts key)
  (let* ((query (vector-ref *find* 0))
         (at (vector-ref *find* 2))
         (bottom (+ (ts-scroll-top ts) (tui-viewport-height ts)))
         (typed (lambda (matches)
                  (find (lambda (m) (if at (not (find-before? at m)) (< (car m) bottom))) matches))))
    (cond
      ((memq key '(esc ctrl-c)) (set! *find* #f) (ts-dirty?-set! ts #t))
      ((or (memq key '(enter up ctrl-f ctrl-p)) (and (equal? key "n") (find-vi-steps?)))
       (when at
         (tui-find! ts query (lambda (matches) (find (lambda (m) (find-before? m at)) matches)) #t)))
      ((or (memq key '(down ctrl-n)) (and (equal? key "N") (find-vi-steps?)))
       (when at
         (tui-find! ts query
                    (lambda (matches)
                      (let ((later (filter (lambda (m) (find-before? at m)) matches)))
                        (last (if (pair? later) later matches))))
                    #t)))
      ((memq key '(page-up page-down))
       (tui-scroll-by! ts (* (if (eq? key 'page-up) -1 1) (max 1 (- (tui-viewport-height ts) 4)))))
      ((eq? key 'ctrl-u) (tui-find! ts "" car))
      ((and (eq? key 'backspace) (> (string-length query) 0))
       (tui-find! ts (substring query 0 (utf8-prev-index query (string-length query))) typed))
      ((string? key) (tui-find! ts (string-append query (terminal-label key)) typed)))))

(define (find-render cols)
  (let* ((query (vector-ref *find* 0))
         (matches (vector-ref *find* 1))
         (n (length matches))
         (count (cond ((string=? query "") "")
                      ((= n 0) "no match · ")
                      (else (string-append (number->string (length (memq (vector-ref *find* 2) matches)))
                                           " of " (number->string n) " · "))))
         (hint (string-append count (cond ((< n 2) "") ((find-vi-steps?) "n N move · ") (else "↑↓ move · ")) "esc close"))
         (room (max 4 (- cols (visible-width hint) 9)))
         (w (visible-width query))
         (shown (if (> w room) (slice-by-column query (- w room) room #t) query)))
    (list (dock-separator-row cols)
          (truncate-to-width
           (string-append " " (theme-fg 'accent "find ") shown "\x1b[7m \x1b[27m "
                          (theme-fg 'dim hint))
           cols "…"))))

;; Mark the matches on the screen: the one the search is at in reverse, others underlined.
(define (find-mark! screen top height)
  (when (> (string-length (vector-ref *find* 0)) 0)
    (do ((r 0 (+ r 1)))
        ((= r height))
      (let ((line (vector-ref screen r)))
        (for-each
         (lambda (span)
           (set! line
                 (if (equal? (cons (+ top r) span) (vector-ref *find* 2))
                     (highlight-line-range line (car span) (cdr span))
                     (highlight-line-range line (car span) (cdr span) "\x1b[4m" "\x1b[24m"))))
         ;; from the right, so that no slice has the sequences of a match already marked
         (reverse (find-spans line (vector-ref *find* 0))))
        (vector-set! screen r line)))))
