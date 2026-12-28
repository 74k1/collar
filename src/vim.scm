;;;; vim.scm — vi keys in the prompt (setting "vimKeys"): Esc leaves insert mode.
;;;;
;;;; The keys of a command are collected until vim-parse can read them, as
;;;; (operator count . keys): the operator is #\d, #\c, #\y or #f, the count a number or #f.
;;;; A region is (from to whole-lines?).

;; #f in insert mode, else the keys of a command that is not complete yet, "" if none.
(define *vim-pending* #f)

;; In visual mode (vector start whole-lines? text): a selection ends when the text is another.
(define *vim-visual* #f)

;; The last f, F, t or T with its character, for ; and ,
(define *vim-find* #f)

;; The last change, for . as (command . the text typed after it), or #f.
(define *vim-change* #f)

;; The insert that a command began, or #f: (vector text cursor undo text-before cursor-before).
(define *vim-insert* #f)

;;; ---------------------------------------------------------------------------
;;; Reading a command
;;; ---------------------------------------------------------------------------

;; The count at i in the keys, or #f, and the index after it. 0 alone is a motion.
(define (vim-count keys i)
  (let loop ((j i) (n #f))
    (let ((d (if (< j (string-length keys)) (- (char->integer (string-ref keys j)) 48) -1)))
      (if (and (<= 0 d 9) (or n (> d 0)))
          (loop (+ j 1) (min 999 (+ (* 10 (or n 0)) d)))
          (values n j)))))

;; The command that the keys are, or #f if it is not complete.
(define (vim-parse keys visual?)
  (receive (n i) (vim-count keys 0)
    (let* ((rest (substring keys i))
           (short (and (not visual?)
                       (assoc rest '(("x" . "dl") ("X" . "dh") ("D" . "d$") ("C" . "c$") ("s" . "cl") ("S" . "cc")))))
           (rest (if short (cdr short) rest))
           (op (and (not visual?) (not (string=? rest "")) (memv (string-ref rest 0) '(#\d #\c #\y))
                    (string-ref rest 0)))
           (part? (lambda (s)
                    (or (member s '("" "g" "f" "F" "t" "T" "r"))
                        (and (or op visual?) (member s '("i" "a")))))))
      (if op
          (receive (m j) (vim-count rest 1)
            (let ((keys (substring rest j)))
              (and (not (part? keys))
                   (cons op (cons (and (or n m) (min 999 (* (or n 1) (or m 1)))) keys)))))
          (and (not (part? rest)) (cons #f (cons n rest)))))))

;;; ---------------------------------------------------------------------------
;;; Places in the text
;;; ---------------------------------------------------------------------------

(define (vim-class c big?)
  (cond ((char-whitespace? c) 'blank)
        ((or big? (char-alphabetic? c) (char-numeric? c) (char=? c #\_) (>= (char->integer c) 128)) 'word)
        (else 'mark)))

;; The end of the run of one class that starts at i, and the start of the one that ends there.
(define (vim-run-end t i big?)
  (let loop ((j i))
    (if (and (< j (string-length t)) (eq? (vim-class (string-ref t j) big?) (vim-class (string-ref t i) big?)))
        (loop (+ j 1))
        j)))

(define (vim-run-start t i big?)
  (let loop ((j i))
    (if (and (> j 0) (eq? (vim-class (string-ref t (- j 1)) big?) (vim-class (string-ref t (- i 1)) big?)))
        (loop (- j 1))
        j)))

(define (vim-blank-at? t i)
  (and (>= i 0) (< i (string-length t)) (char-whitespace? (string-ref t i))))

(define (vim-line-end t i)
  (or (str-index-of t "\n" i) (string-length t)))

(define (vim-next-char t i)
  (if (< i (string-length t))
      (receive (_ next) (utf8-decode-at t i) next)
      i))

;; The place after the n-th end of a word from i on.
(define (vim-word-ends t i n big?)
  (if (= n 0)
      i
      (let ((j (if (vim-blank-at? t i) (vim-run-end t i big?) i)))
        (vim-word-ends t (vim-run-end t j big?) (- n 1) big?))))

;; The place n lines down, or up if n is negative, as far along its line as i is. It stops
;; at the first and the last line.
(define (vim-line t i n)
  (let* ((start (text-line-start t i))
         (line (let go ((s start) (n n))
                 (cond ((and (< n 0) (> s 0)) (go (text-line-start t (- s 1)) (+ n 1)))
                       ((and (> n 0) (< (vim-line-end t s) (string-length t))) (go (+ (vim-line-end t s) 1) (- n 1)))
                       (else s))))
         (end (vim-line-end t line)))
    (let walk ((from start) (to line))
      (if (or (>= from i) (= to end))
          to
          (walk (vim-next-char t from) (vim-next-char t to))))))

;; Where f, F, t or T leads, n times. Going on from a t or T skips the character it is next to.
(define (vim-find t i n keys on?)
  (let* ((kind (string-ref keys 0)) (wanted (substring keys 1))
         (forward? (memv kind '(#\f #\t))) (till? (memv kind '(#\t #\T)))
         (start (text-line-start t i)) (end (vim-line-end t i))
         (step (lambda (j) (cond (forward? (vim-next-char t j)) ((> j start) (utf8-prev-index t j)) (else -1)))))
    (let loop ((j (step (if (and on? till?) (step i) i))) (n n))
      (cond
        ((or (< j start) (>= j end)) #f)
        ((not (string=? (substring t j (vim-next-char t j)) wanted)) (loop (step j) n))
        ((> n 1) (loop (step j) (- n 1)))
        (else (cons (cond ((not till?) j) (forward? (utf8-prev-index t j)) (else (vim-next-char t j)))
                    (if forward? 'on 'to)))))))

;; Where a motion from i leads, or #f if the keys are none: (place . kind). An operator takes
;; what is before the place ('to), also the character there ('on), or whole lines ('lines).
(define (vim-motion t i n keys)
  (let* ((c (string-ref keys 0)) (big? (char-upper-case? c)) (k (or n 1))
         (start (text-line-start t i)) (end (vim-line-end t i))
         (times (lambda (step)
                  (let loop ((j i) (k k)) (if (= k 0) j (loop (step j) (- k 1))))))
         (line (lambda (n)
                 (let ((to (vim-line t i n)))
                   (and (not (= (text-line-start t to) start)) (cons to 'lines))))))
    (cond
      ((string=? keys "gg") (cons (vim-line t 0 (- k 1)) 'lines))
      ((> (string-length keys) 1)
       (and (memv c '(#\f #\F #\t #\T)) (vim-find t i k keys #f)))
      (else
       (case c
         ((#\h) (cons (max start (times (lambda (j) (utf8-prev-index t j)))) 'to))
         ((#\l) (cons (min end (times (lambda (j) (vim-next-char t j)))) 'to))
         ((#\0) (cons start 'to))
         ((#\^) (cons (let loop ((j start)) (if (and (< j end) (vim-blank-at? t j)) (loop (+ j 1)) j)) 'to))
         ((#\$) (cons (vim-line-end t (vim-line t i (- k 1))) 'to))
         ((#\w #\W) (cons (times (lambda (i)
                                   (let ((j (if (vim-blank-at? t i) i (vim-run-end t i big?))))
                                     (if (vim-blank-at? t j) (vim-run-end t j big?) j))))
                          'to))
         ((#\b #\B) (cons (times (lambda (i)
                                   (let ((j (if (vim-blank-at? t (- i 1)) (vim-run-start t i big?) i)))
                                     (if (> j 0) (vim-run-start t j big?) 0))))
                          'to))
         ((#\e #\E) (cons (utf8-prev-index t (vim-word-ends t (vim-next-char t i) k big?)) 'on))
         ((#\j) (line k))
         ((#\k) (line (- k)))
         ((#\G) (cons (if n (vim-line t 0 (- n 1)) (text-line-start t (string-length t))) 'lines))
         ((#\;) (and *vim-find* (vim-find t i k *vim-find* #t)))
         ((#\,) (and *vim-find*
                     (vim-find t i k
                               (string-append (string (if (char-upper-case? (string-ref *vim-find* 0))
                                                          (char-downcase (string-ref *vim-find* 0))
                                                          (char-upcase (string-ref *vim-find* 0))))
                                              (substring *vim-find* 1))
                               #t)))
         (else #f))))))

;;; ---------------------------------------------------------------------------
;;; Regions
;;; ---------------------------------------------------------------------------

;; With the blanks after it, or if there are none, those before it.
(define (vim-with-blanks t from to)
  (let* ((blank? (lambda (j) (and (vim-blank-at? t j) (not (char=? (string-ref t j) #\newline)))))
         (after (let loop ((j to)) (if (blank? j) (loop (+ j 1)) j))))
    (list (if (> after to) from (let loop ((j from)) (if (blank? (- j 1)) (loop (- j 1)) j)))
          after #f)))

;; The quotes in the line of i that it is in, or else the next ones.
(define (vim-quoted t i quote around?)
  (let* ((end (vim-line-end t i))
         (next (lambda (j)
                 (let loop ((j j))
                   (cond ((>= j end) #f)
                         ((char=? (string-ref t j) #\\) (loop (+ j 2)))
                         ((char=? (string-ref t j) quote) j)
                         (else (loop (+ j 1))))))))
    (let loop ((j (text-line-start t i)))
      (let* ((open (next j)) (close (and open (next (+ open 1)))))
        (cond ((not close) #f)
              ((> i close) (loop (+ close 1)))
              (around? (vim-with-blanks t open (+ close 1)))
              (else (list (+ open 1) close #f)))))))

(define (vim-bracketed t i open close around?)
  (let* ((seek (lambda (j step wanted other)
                 (let loop ((j j) (depth 1))
                   (and (<= 0 j) (< j (string-length t))
                        (let ((depth (cond ((char=? (string-ref t j) wanted) (- depth 1))
                                           ((char=? (string-ref t j) other) (+ depth 1))
                                           (else depth))))
                          (if (= depth 0) j (loop (+ j step) depth)))))))
         (from (if (and (< i (string-length t)) (char=? (string-ref t i) open)) i (seek (- i 1) -1 open close)))
         (to (and from (seek (+ from 1) 1 close open))))
    (and to (if around? (list from (+ to 1) #f) (list (+ from 1) to #f)))))

;; iw, a", i( and the like.
(define (vim-object t i keys)
  (let* ((around? (char=? (string-ref keys 0) #\a)) (c (string-ref keys 1)) (big? (char=? c #\W))
         (pair (find (lambda (p) (memv c p)) '((#\( #\) #\b) (#\[ #\]) (#\{ #\} #\B) (#\< #\>)))))
    (cond
      ((memv c '(#\" #\' #\`)) (vim-quoted t i c around?))
      (pair (vim-bracketed t i (car pair) (cadr pair) around?))
      ((and (memv c '(#\w #\W)) (< i (string-length t)))
       (let ((from (vim-run-start t (vim-next-char t i) big?)) (to (vim-run-end t i big?)))
         (if around? (vim-with-blanks t from to) (list from to #f))))
      (else #f))))

;; What the operator takes, or #f if the keys after it name nothing.
(define (vim-region t i op n keys)
  (let* ((c (string-ref keys 0)) (k (or n 1))
         (lines (lambda (to) (list (text-line-start t (min i to)) (vim-line-end t (max i to)) #t))))
    (cond
      ((string=? keys (string op)) (lines (vim-line t i (- k 1))))
      ((memv c '(#\i #\a)) (vim-object t i keys))
      ((and (char=? op #\c) (memv c '(#\w #\W)) (not (vim-blank-at? t i)))
       (list i (vim-word-ends t i k (char=? c #\W)) #f))
      ((memv c '(#\w #\W))
       ;; the last word of a line does not take the line's end with it
       (let* ((last (car (vim-motion t i (- k 1) keys))) (end (vim-line-end t last))
              (to (car (vim-motion t i k keys))))
         (list i (if (< last end) (min to end) to) #f)))
      ((vim-motion t i n keys)
       => (lambda (m)
            (let ((from (min i (car m))) (to (max i (car m))))
              (case (cdr m)
                ((lines) (lines (car m)))
                ((on) (list from (vim-next-char t to) #f))
                (else (list from to #f))))))
      (else #f))))

;; What visual mode has selected, or #f.
(define (vim-selection ed)
  (let ((t (ed-text ed)) (i (ed-cursor ed)))
    (and *vim-visual* (eq? (vector-ref *vim-visual* 2) t)
         (let ((from (min i (vector-ref *vim-visual* 0))) (to (max i (vector-ref *vim-visual* 0))))
           (if (vector-ref *vim-visual* 1)
               (list (text-line-start t from) (vim-line-end t to) #t)
               (list from (vim-next-char t to) #f))))))

;;; ---------------------------------------------------------------------------
;;; Changes
;;; ---------------------------------------------------------------------------

(define (vim-splice! ed from to s cursor)
  (let ((t (ed-text ed)))
    (ed-text-set! ed (string-append (substring t 0 from) s (substring t to)))
    (ed-cursor-set! ed cursor)))

(define (vim-insert! ed at)
  (ed-cursor-set! ed at)
  (set! *vim-pending* #f))

(define (vim-operate! ed op region)
  (let* ((t (ed-text ed)) (from (car region)) (to (cadr region)) (lines? (caddr region)))
    ;; whole lines are put back as such: their text ends with a newline
    (cond (lines? (ed-kill-set! ed (string-append (substring t from to) "\n")))
          ((< from to) (ed-kill-set! ed (substring t from to))))
    (case op
      ((#\y) (unless lines? (ed-cursor-set! ed from)))
      ((#\c) (vim-splice! ed from to "" from) (vim-insert! ed from))
      (else
       (cond ((not lines?) (vim-splice! ed from to "" from))
             ((< to (string-length t)) (vim-splice! ed from (+ to 1) "" from))
             ((> from 0) (vim-splice! ed (- from 1) to "" (text-line-start t (- from 1))))
             (else (vim-splice! ed from to "" from)))))))

(define (vim-put! ed after? n)
  (let* ((t (ed-text ed)) (i (ed-cursor ed)) (end (vim-line-end t i))
         (kill (string-concat (make-list n (ed-kill ed)))))
    (cond
      ((string=? kill "") #f)
      ((not (str-suffix? "\n" kill))
       (let ((at (if after? (min end (vim-next-char t i)) i)))
         (vim-splice! ed at at kill (+ at (utf8-prev-index kill (string-length kill))))))
      ((not after?) (let ((at (text-line-start t i))) (vim-splice! ed at at kill at)))
      ((< end (string-length t)) (vim-splice! ed (+ end 1) (+ end 1) kill (+ end 1)))
      (else (vim-splice! ed end end (string-append "\n" (substring kill 0 (- (string-length kill) 1))) (+ end 1))))))

;; The text with each character but the newlines replaced.
(define (vim-fill s char)
  (let loop ((j 0) (acc '()))
    (if (= j (string-length s))
        (string-concat-rev acc)
        (loop (vim-next-char s j) (cons (if (char=? (string-ref s j) #\newline) "\n" char) acc)))))

(define (vim-move! ed n keys)
  (let ((to (vim-motion (ed-text ed) (ed-cursor ed) n keys)))
    (when (and (> (string-length keys) 1) (memv (string-ref keys 0) '(#\f #\F #\t #\T)))
      (set! *vim-find* keys))
    (when to (ed-cursor-set! ed (car to)))))

;; Do a command that needs only the prompt.
(define (vim-run! ed command)
  (let* ((op (car command)) (n (cadr command)) (keys (cddr command)) (c (string-ref keys 0))
         (t (ed-text ed)) (i (ed-cursor ed)) (start (text-line-start t i)) (end (vim-line-end t i)))
    (cond
      (op (let ((region (vim-region t i op n keys)))
            (when (and (> (string-length keys) 1) (memv c '(#\f #\F #\t #\T))) (set! *vim-find* keys))
            (when region (vim-operate! ed op region))))
      ((and (char=? c #\r) (> (string-length keys) 1))
       (let ((to (car (vim-motion t i n "l"))) (char (substring keys 1)))
         (let ((s (vim-fill (substring t i to) char)))
           ;; as many characters as the count says, or none
           (when (= (string-length s) (* (or n 1) (string-length char)))
             (vim-splice! ed i to s (- (+ i (string-length s)) (string-length char)))))))
      ((> (string-length keys) 1) (vim-move! ed n keys))
      (else
       (case c
         ((#\i) (vim-insert! ed i))
         ((#\a) (vim-insert! ed (min end (vim-next-char t i))))
         ((#\I) (vim-insert! ed (car (vim-motion t i #f "^"))))
         ((#\A) (vim-insert! ed end))
         ((#\o) (vim-splice! ed end end "\n" (+ end 1)) (vim-insert! ed (+ end 1)))
         ((#\O) (vim-splice! ed start start "\n" start) (vim-insert! ed start))
         ((#\p #\P) (vim-put! ed (char=? c #\p) (or n 1)))
         ((#\v #\V) (set! *vim-visual* (vector i (char=? c #\V) t)))
         (else (vim-move! ed n keys)))))))

;; A command in visual mode.
(define (vim-select! ed command)
  (let* ((keys (cddr command)) (c (string-ref keys 0)) (two? (> (string-length keys) 1))
         (t (ed-text ed)) (i (ed-cursor ed)) (region (vim-selection ed))
         (from (car region)) (to (cadr region)) (lines? (caddr region)) (text (substring t from to)))
    (cond
      ((and two? (memv c '(#\i #\a)))
       (let ((object (vim-object t i keys)))
         (when (and object (< (car object) (cadr object)))
           (set! *vim-visual* (vector (car object) #f t))
           (ed-cursor-set! ed (utf8-prev-index t (cadr object))))))
      ((and two? (char=? c #\r))
       (set! *vim-visual* #f)
       (vim-splice! ed from to (vim-fill text (substring keys 1)) from))
      (two? (vim-move! ed (cadr command) keys))
      (else
       (case c
         ((#\d #\x #\c #\s #\y)
          (let ((op (case c ((#\x) #\d) ((#\s) #\c) (else c)))
                (newlines (length (filter (lambda (c) (char=? c #\newline)) (string->list text)))))
            (set! *vim-visual* #f)
            (ed-cursor-set! ed from)
            (vim-operate! ed op region)
            ;; . takes as much from where the cursor is then; a part of several lines has no command
            (unless (char=? op #\y)
              (set! *vim-change*
                (cond (lines? (cons (cons op (cons (+ newlines 1) (string op))) ""))
                      ((= newlines 0) (cons (cons op (cons (string-length (vim-fill text "x")) "l")) ""))
                      (else #f))))))
         ((#\p #\P)
          (let ((kill (ed-kill ed)))
            (set! *vim-visual* #f)
            (vim-splice! ed from to (if (and lines? (str-suffix? "\n" kill)) (substring kill 0 (- (string-length kill) 1)) kill) from)
            (ed-kill-set! ed (if lines? (string-append text "\n") text))))
         ((#\o) (let ((other (vector-ref *vim-visual* 0)))
                  (vector-set! *vim-visual* 0 i)
                  (ed-cursor-set! ed other)))
         ((#\v #\V) (if (eq? lines? (char=? c #\V))
                        (set! *vim-visual* #f)
                        (vector-set! *vim-visual* 1 (char=? c #\V))))
         (else (vim-move! ed (cadr command) keys)))))))

;; What a count adds to the text typed after i, a, I, A, o or O.
(define (vim-copies command typed)
  (let ((n (or (cadr command) 1)))
    (cond ((car command) "")
          ((member (cddr command) '("o" "O")) (string-concat (make-list (- n 1) (string-append "\n" typed))))
          (else (string-concat (make-list (- n 1) typed))))))

;; Esc in insert mode. What was typed since the command that began it is one step of undo, and
;; belongs to that command for the dot, unless something else in the text changed as well.
(define (vim-leave-insert! ed)
  (let* ((t (ed-text ed)) (insert *vim-insert*)
         (typed (and insert
                     (let* ((base (vector-ref insert 0)) (at (vector-ref insert 1))
                            (n (- (string-length t) (string-length base))))
                       (and (>= n 0)
                            (string=? (substring base 0 at) (substring t 0 at))
                            (string=? (substring base at) (substring t (+ at n)))
                            (substring t at (+ at n)))))))
    (when typed
      (when *vim-change*
        (set! *vim-change* (cons (car *vim-change*) typed))
        (let ((more (vim-copies (car *vim-change*) typed)) (at (+ (vector-ref insert 1) (string-length typed))))
          (unless (string=? more "") (vim-splice! ed at at more (+ at (string-length more))))))
      (unless (string=? (ed-text ed) (vector-ref insert 3))
        (ed-undo-set! ed (cons (cons (vector-ref insert 3) (vector-ref insert 4)) (vector-ref insert 2)))))
    (set! *vim-insert* #f)
    (set! *vim-visual* #f)
    (set! *vim-pending* "")
    (vim-move! ed #f "h")))

(define (vim-repeat! ed n)
  (let* ((command (car *vim-change*)) (typed (cdr *vim-change*))
         (command (if n (cons (car command) (cons n (cddr command))) command)))
    (vim-run! ed command)
    (unless *vim-pending*
      (editor-insert! ed (string-append typed (vim-copies command typed)))
      (set! *vim-pending* "")
      (vim-move! ed #f "h"))))

;;; ---------------------------------------------------------------------------
;;; Keys
;;; ---------------------------------------------------------------------------

;; A command in normal mode. In an empty prompt j, k, gg and G are for the conversation.
(define (vim-command! ts ed command)
  (let* ((n (cadr command)) (keys (cddr command)) (k (or n 1)) (text (ed-text ed))
         (rows (vector-length (ts-content-vec ts)))
         (scroll (and (string=? text "") (not (car command))
                      (assoc keys `(("j" . ,k) ("k" . ,(- k)) ("gg" . ,(- rows)) ("G" . ,rows))))))
    (cond
      (scroll ((if (ts-btw-panel ts) tui-btw-scroll! tui-scroll-by!) ts (cdr scroll)))
      ((and (not (car command)) (member keys '("j" "k")))
       (do ((k k (- k 1))) ((= k 0)) (tui-handle-key! ts (if (string=? keys "j") 'down 'up))))
      ((string=? keys "/") (tui-find! ts "" car))
      ((string=? keys "u") (do ((k k (- k 1))) ((= k 0)) (editor-undo! ed)))
      ((string=? keys ".") (when *vim-change* (vim-repeat! ed n)))
      (else
       (vim-run! ed command)
       (when (or (not *vim-pending*) (not (string=? (ed-text ed) text)))
         (set! *vim-change* (cons command "")))))))

;; A key for the prompt. #t if it was a vi key; #f leaves it to the prompt's own keys.
(define (vim-key! ts key)
  (let* ((ed (ts-editor ts)) (text (ed-text ed)) (cursor (ed-cursor ed)) (undo (ed-undo ed))
         (running? (and (or (not (eq? (ts-phase ts) 'idle)) (ts-user-job ts)) (not (ts-btw-panel ts)))))
    (unless (vim-selection ed) (set! *vim-visual* #f))
    (let* ((visual? (and *vim-visual* #t))
           (named (and (equal? *vim-pending* "")
                       (assq key (append (if visual? '((up . "k") (down . "j")) '())
                                         '((left . "h") (backspace . "h") (right . "l") (home . "0") (end . "$") (delete . "x"))))))
           (key (if named (cdr named) key))
           (ours?
            (cond
              ((not *vim-pending*)
               (when (memq key '(enter alt-enter ctrl-c)) (set! *vim-insert* #f))
               (and (eq? key 'esc) (null? (tui-completions ts)) (not (ts-login-session ts))
                    (begin (vim-leave-insert! ed) #t)))
              ((string? key)
               (let* ((keys (string-append *vim-pending* key)) (command (vim-parse keys visual?)))
                 (set! *vim-pending* (if command "" keys))
                 (when command
                   (if visual? (vim-select! ed command) (vim-command! ts ed command))
                   (unless (and (not visual?) (member (cddr command) '("u" "j" "k")))
                     (editor-note-change! ed 'vim text cursor))
                   (unless *vim-pending*
                     (set! *vim-insert* (vector (ed-text ed) (ed-cursor ed) undo text cursor))))
                 #t))
              ;; Esc and Enter drop a command that is not complete
              ((and (memq key '(esc enter)) (not (string=? *vim-pending* ""))) (set! *vim-pending* "") #t)
              ((and (eq? key 'esc) visual?) (set! *vim-visual* #f) #t)
              ;; Esc is pressed too easily to stop a run: Ctrl+C does that
              ((eq? key 'esc) running?)
              (else
               (set! *vim-visual* #f)
               (set! *vim-pending* (if (or (memq key '(enter alt-enter)) (and (eq? key 'ctrl-c) (not running?))) #f ""))
               #f))))
      (when ours?
        ;; outside insert mode the cursor is on a character, not after the last one
        (let ((i (min (ed-cursor ed) (string-length (ed-text ed)))))
          (ed-cursor-set! ed i)
          (when (and *vim-pending* (= i (vim-line-end (ed-text ed) i))) (vim-move! ed #f "h")))
        (ts-dirty?-set! ts #t))
      (and ours? #t))))
