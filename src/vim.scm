;;;; vim.scm — vi keys in the prompt (setting "vimKeys"): Esc leaves insert mode.
;;;;
;;;; A prompt with nothing in it is always in insert mode, so Esc there keeps its meaning.

;; #f in insert mode, else the keys of a command that is not complete yet, "" if none.
(define *vim-pending* #f)

(define (vim-class c)
  (cond ((char-whitespace? c) 'blank)
        ((or (char-alphabetic? c) (char-numeric? c) (char=? c #\_) (>= (char->integer c) 128)) 'word)
        (else 'mark)))

;; The end of the run of one class that starts at i, and the start of the one that ends there.
(define (vim-run-end t i)
  (let loop ((j i))
    (if (and (< j (string-length t)) (eq? (vim-class (string-ref t j)) (vim-class (string-ref t i))))
        (loop (+ j 1))
        j)))

(define (vim-run-start t i)
  (let loop ((j i))
    (if (and (> j 0) (eq? (vim-class (string-ref t (- j 1))) (vim-class (string-ref t (- i 1)))))
        (loop (- j 1))
        j)))

(define (vim-blank-at? t i)
  (and (>= i 0) (< i (string-length t)) (eq? (vim-class (string-ref t i)) 'blank)))

(define (vim-line-end t i)
  (or (str-index-of t "\n" i) (string-length t)))

(define (vim-next-char t i)
  (if (< i (string-length t))
      (receive (_ next) (utf8-decode-at t i) next)
      i))

;; Where a motion from i leads, or #f if the key is none. The end of a word is the place after it.
(define (vim-motion t i key)
  (let ((start (text-line-start t i)) (end (vim-line-end t i)))
    (case key
      ((#\h) (max start (utf8-prev-index t i)))
      ((#\l) (min end (vim-next-char t i)))
      ((#\0) start)
      ((#\^) (let loop ((j start)) (if (and (< j end) (vim-blank-at? t j)) (loop (+ j 1)) j)))
      ((#\$) end)
      ((#\w) (let ((j (if (vim-blank-at? t i) i (vim-run-end t i))))
               (if (vim-blank-at? t j) (vim-run-end t j) j)))
      ((#\e) (let* ((j (vim-next-char t i)) (j (if (vim-blank-at? t j) (vim-run-end t j) j)))
               (vim-run-end t j)))
      ((#\b) (let ((j (if (vim-blank-at? t (- i 1)) (vim-run-start t i) i)))
               (if (> j 0) (vim-run-start t j) 0)))
      (else #f))))

;; What d, c or y with these keys after it takes, as (from . to), or #f if they are no motion.
(define (vim-region t i op keys)
  (let* ((key (string-ref keys 0))
         (to (vim-motion t i key)))
    (cond
      ((string=? keys "iw")
       (and (< i (string-length t))
            (cons (vim-run-start t (vim-next-char t i)) (vim-run-end t i))))
      ((and (char=? key #\w) (char=? op #\c) (< i (string-length t))) (cons i (vim-run-end t i)))
      ;; the last word of a line does not take the line's end with it
      ((and (char=? key #\w) (< i (vim-line-end t i))) (cons i (min to (vim-line-end t i))))
      (to (cons (min i to) (max i to)))
      (else #f))))

(define (vim-insert! ed at)
  (ed-cursor-set! ed at)
  (set! *vim-pending* #f))

(define (vim-operate! ed op keys)
  (let* ((t (ed-text ed)) (i (ed-cursor ed)) (len (string-length t))
         (cut! (lambda (from to)
                 (ed-text-set! ed (string-append (substring t 0 from) (substring t to)))
                 (ed-cursor-set! ed from))))
    (if (string=? keys (string op))
        ;; a whole line, which is put back as one: its text ends with a newline
        (let ((from (text-line-start t i)) (to (vim-line-end t i)))
          (ed-kill-set! ed (string-append (substring t from to) "\n"))
          (case op
            ((#\d) (cond ((< to len) (cut! from (+ to 1)))
                         ((> from 0) (cut! (- from 1) to)
                                     (ed-cursor-set! ed (text-line-start (ed-text ed) (- from 1))))
                         (else (cut! from to))))
            ((#\c) (cut! from to) (vim-insert! ed from))))
        (let ((region (vim-region t i op keys)))
          (when region
            (ed-kill-set! ed (substring t (car region) (cdr region)))
            (if (char=? op #\y)
                (ed-cursor-set! ed (car region))
                (cut! (car region) (cdr region)))
            (when (char=? op #\c) (vim-insert! ed (car region))))))))

(define (vim-put! ed after?)
  (let* ((t (ed-text ed)) (i (ed-cursor ed)) (kill (ed-kill ed)) (end (vim-line-end t i))
         (put! (lambda (at s cursor)
                 (ed-text-set! ed (string-append (substring t 0 at) s (substring t at)))
                 (ed-cursor-set! ed cursor))))
    (cond
      ((string=? kill "") #f)
      ((not (str-suffix? "\n" kill))
       (let ((at (if after? (min end (vim-next-char t i)) i)))
         (put! at kill (utf8-prev-index (string-append (substring t 0 at) kill) (+ at (string-length kill))))))
      ((not after?) (let ((at (text-line-start t i))) (put! at kill at)))
      ((< end (string-length t)) (put! (+ end 1) kill (+ end 1)))
      (else (put! end (string-append "\n" (substring kill 0 (- (string-length kill) 1))) (+ end 1))))))

;; One key of a command.
(define (vim-command! ts ed c)
  (let* ((keys (string-append *vim-pending* (string c)))
         (short (assoc keys '(("x" . "dl") ("X" . "dh") ("D" . "d$") ("C" . "c$") ("s" . "cl") ("S" . "cc"))))
         (keys (if short (cdr short) keys))
         (t (ed-text ed)) (i (ed-cursor ed)) (end (vim-line-end t i)))
    (set! *vim-pending* "")
    (cond
      ((member keys '("d" "c" "y" "g" "di" "ci" "yi")) (set! *vim-pending* keys))
      ((memv (string-ref keys 0) '(#\d #\c #\y))
       (vim-operate! ed (string-ref keys 0) (substring keys 1)))
      ((string=? keys "gg") (ed-cursor-set! ed 0))
      ((> (string-length keys) 1) #f)
      (else
       (case c
         ((#\i) (vim-insert! ed i))
         ((#\a) (vim-insert! ed (min end (vim-next-char t i))))
         ((#\I) (vim-insert! ed (vim-motion t i #\^)))
         ((#\A) (vim-insert! ed end))
         ((#\o) (vim-insert! ed end) (editor-insert! ed "\n"))
         ((#\O) (let ((start (text-line-start t i)))
                  (vim-insert! ed start) (editor-insert! ed "\n") (ed-cursor-set! ed start)))
         ((#\p) (vim-put! ed #t))
         ((#\P) (vim-put! ed #f))
         ((#\G) (ed-cursor-set! ed (text-line-start t (string-length t))))
         ;; the word ends on its last character, not after it
         ((#\e) (ed-cursor-set! ed (max i (utf8-prev-index t (vim-motion t i #\e)))))
         (else (let ((to (vim-motion t i c)))
                 (when to (ed-cursor-set! ed to)))))))))

;; A key for the prompt. #t if it was a vi key; #f leaves it to the prompt's own keys.
(define (vim-key! ts key)
  (let* ((ed (ts-editor ts)) (before (ed-text ed)) (before-cursor (ed-cursor ed)))
    (when (string=? before "") (set! *vim-pending* #f))
    (let ((ours?
           (cond
             ((not *vim-pending*)
              (and (eq? key 'esc) (not (string=? before "")) (null? (tui-completions ts))
                   (begin (set! *vim-pending* "")
                          (ed-cursor-set! ed (vim-motion before before-cursor #\h))
                          #t)))
             ((eq? key 'enter) (set! *vim-pending* #f) #f)
             ((and (eq? key 'esc) (not (string=? *vim-pending* ""))) (set! *vim-pending* "") #t)
             ((eq? key 'backspace) (ed-cursor-set! ed (vim-motion before before-cursor #\h)) #t)
             ((not (string? key)) #f)
             ((string=? *vim-pending* "")
              (cond ((string=? key "u") (editor-undo! ed) #t)
                    ((string=? key "k") (tui-handle-key! ts 'up) #t)
                    ((string=? key "j") (tui-handle-key! ts 'down) #t)
                    (else (vim-command! ts ed (string-ref key 0)) #t)))
             (else (vim-command! ts ed (string-ref key 0)) #t))))
      (when ours?
        (unless (member key '("u" "k" "j")) (editor-note-change! ed 'vim before before-cursor))
        ;; outside insert mode the cursor is on a character, not after the last one
        (let* ((t (ed-text ed)) (i (min (ed-cursor ed) (string-length t))))
          (ed-cursor-set! ed (if (and *vim-pending* (= i (vim-line-end t i))) (vim-motion t i #\h) i)))
        (ts-dirty?-set! ts #t))
      ours?)))
