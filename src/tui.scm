;;;; tui.scm — Fullscreen alternate-screen TUI styled after ../pi-agent.
;;;;
;;;; Single-threaded poll(2) loop multiplexing stdin, SIGWINCH self-pipe,
;;;; lazy curl SSE pipe, singular shell child pipe, and monotonic timers.
;;;; Frame 0 paints in one synchronized write(2) with zero subprocesses.

(import (chicken base)
        (chicken file)
        (chicken format)
        (chicken pathname)
        (chicken port)
        (chicken process-context)
        (chicken string)
        (srfi 4))

;;; ---------------------------------------------------------------------------
;;; Terminal control sequences (matching pi-tui tui-alt-screen.js)
;;; ---------------------------------------------------------------------------

(define TERM-ENTER-ALT    "\x1b[?1049h")
(define TERM-EXIT-ALT     "\x1b[?1049l")
(define TERM-NO-AUTOWRAP  "\x1b[?7l")
(define TERM-AUTOWRAP     "\x1b[?7h")
(define TERM-BRACKET-ON   "\x1b[?2004h")
(define TERM-BRACKET-OFF  "\x1b[?2004l")
(define TERM-FOCUS-ON     "\x1b[?1004h")
(define TERM-FOCUS-OFF    "\x1b[?1004l")
(define TERM-MOUSE-BTN    "\x1b[?1000h\x1b[?1002h\x1b[?1006h")
(define TERM-MOUSE-ALL    "\x1b[?1000h\x1b[?1002h\x1b[?1003h\x1b[?1006h")
(define TERM-MOUSE-OFF    "\x1b[?1006l\x1b[?1004l\x1b[?1003l\x1b[?1002l\x1b[?1000l")
(define TERM-SYNC-BEGIN   "\x1b[?2026h")
(define TERM-SYNC-END     "\x1b[?2026l")
(define TERM-CURSOR-HIDE  "\x1b[?25l")
(define TERM-CURSOR-SHOW  "\x1b[?25h")

(define (tui-mouse-enable-seq)
  (let ((term (string-downcase (or (get-environment-variable "TERM") ""))))
    (if (or (get-environment-variable "TMUX")
            (get-environment-variable "ZELLIJ")
            (get-environment-variable "STY")
            (str-prefix? "tmux" term)
            (str-prefix? "screen" term))
        TERM-MOUSE-BTN
        TERM-MOUSE-ALL)))

;;; ---------------------------------------------------------------------------
;;; Verified native clipboard + OSC 52 auto-copy
;;; ---------------------------------------------------------------------------

(define *clip-cmd-checked?* #f)
(define *clip-cmd-argv* #f)

(define (find-in-path bin)
  (let ((path-env (or (get-environment-variable "PATH") "")))
    (let loop ((dirs (string-split path-env ":")))
      (if (null? dirs)
          #f
          (let ((cand (make-pathname (car dirs) bin)))
            (if (and (file-exists? cand) (file-executable? cand))
                cand
                (loop (cdr dirs))))))))

(define (detect-clipboard-cmd!)
  (unless *clip-cmd-checked?*
    (set! *clip-cmd-checked?* #t)
    (let ((wl (get-environment-variable "WAYLAND_DISPLAY"))
          (disp (get-environment-variable "DISPLAY")))
      (set! *clip-cmd-argv*
            (cond
              ((and wl (> (string-length wl) 0) (find-in-path "wl-copy"))
               => (lambda (p) (list p)))
              ((and disp (> (string-length disp) 0) (find-in-path "xclip"))
               => (lambda (p) (list p "-selection" "clipboard")))
              ((and disp (> (string-length disp) 0) (find-in-path "xsel"))
               => (lambda (p) (list p "--clipboard" "--input")))
              ((find-in-path "pbcopy")
               => (lambda (p) (list p)))
              (else #f)))))
  *clip-cmd-argv*)

(define (clipboard-copy! text)
  (let ((cmd (detect-clipboard-cmd!))
        (ssh? (and (get-environment-variable "SSH_TTY") #t))
        (osc52 (string-append "\x1b]52;c;" (base64-encode text) "\x07")))
    ;; Always emit OSC 52 when over SSH or when no native clipboard tool exists
    (when (or ssh? (not cmd))
      (tty-write-all osc52))
    (if (not cmd)
        #t
        (let ((proc (proc-spawn cmd '() #f #t)))
          (if (not proc)
              (begin (tty-write-all osc52) #t)
              (let ((pid (vector-ref proc 0))
                    (rfd (vector-ref proc 1))
                    (wfd (vector-ref proc 2))
                    (len (string-length text))
                    (deadline (+ (now-ms) 400)))
                (when (>= rfd 0) (fd-close! rfd))
                ;; Feed clipboard stdin non-blocking with tight cap
                (let loop ((off 0))
                  (when (and (< off len) (< (now-ms) deadline))
                    (let ((n (fd-write-nb wfd text off)))
                      (cond
                        ((> n 0) (loop (+ off n)))
                        ((= n -1)
                         (let ((fds (make-s32vector 1 wfd))
                               (evs (make-s32vector 1 POLLOUT))
                               (revs (make-s32vector 1 0)))
                           (sys-poll fds evs revs 1 50)
                           (loop off)))
                        (else #f)))))
                (fd-close! wfd)
                ;; Note: wl-copy forks a background daemon and exits 0 quickly; reap if ready
                (let wait ((tries 0))
                  (let ((c (proc-wait-nb pid)))
                    (cond
                      ((integer? c) (= c 0))
                      ((>= tries 8) #t) ;; background clipboard holder still running
                      (else
                       (let ((fds (make-s32vector 1 0))
                             (evs (make-s32vector 1 0))
                             (revs (make-s32vector 1 0)))
                         (sys-poll fds evs revs 0 15)
                         (wait (+ tries 1)))))))))))))

;;; ---------------------------------------------------------------------------
;;; Compact formatting & 1-line adaptive footer (../pi-agent/extensions/footer.ts)
;;; ---------------------------------------------------------------------------

;; 623, 1.2K, 14.2K, 1.5M: at most one decimal, and none when it would be zero.
(define (fmt-tokens n)
  (define (one x suffix)
    (let* ((t (inexact->exact (round (* x 10))))
           (frac (remainder t 10)))
      (string-append (number->string (quotient t 10))
                     (if (= frac 0) "" (string-append "." (number->string frac)))
                     suffix)))
  (let ((n (inexact->exact (round n))))
    (cond ((< n 1000) (number->string n))
          ((< n 999950) (one (/ n 1000.0) "K"))
          ((< n 999950000) (one (/ n 1000000.0) "M"))
          (else (one (/ n 1000000000.0) "B")))))

;; 4s, 1m 15s, 2h 0s: every unit that is not zero, and always the seconds.
(define (fmt-duration secs)
  (let loop ((rem (max 0 secs)) (units '(("d" . 86400) ("h" . 3600) ("m" . 60) ("s" . 1))) (acc '()))
    (if (null? units)
        (str-join (reverse acc) " ")
        (let* ((size (cdar units)) (amount (quotient rem size)))
          (loop (remainder rem size) (cdr units)
                (if (or (> amount 0) (= size 1))
                    (cons (string-append (number->string amount) (caar units)) acc)
                    acc))))))

;; How long one command ran: tenths of a second while that still says something.
(define (fmt-run-ms ms)
  (if (< ms 10000)
      (string-append (fmt-fixed (/ ms 1000.0) 1) "s")
      (fmt-duration (quotient ms 1000))))

(define (shorten-home dir)
  (let ((home (or (get-environment-variable "HOME") "")))
    (cond
      ((and (> (string-length home) 0) (string=? dir home)) "~")
      ((and (> (string-length home) 0) (str-prefix? (string-append home "/") dir))
       (string-append "~" (substring dir (string-length home))))
      (else dir))))

;; The last line. `left` is (#(rank text paint) ...) in the order shown. Too narrow, the
;; part with the highest rank goes first, a name (rank 4) cut short before it goes; what
;; has rank 0 stays, and the first part is then cut from its left end, where a path says
;; least.
(define (format-footer-line left right-str sep width)
  (let* ((rw (visible-width right-str))
         (sw (visible-width sep))
         (wide (lambda (segs)
                 (+ (apply + (map (lambda (s) (visible-width (vector-ref s 1))) segs))
                    (* sw (max 0 (- (length segs) 1)))
                    2 rw)))
         (kept (let loop ((segs left))
                 (let ((worst (if (null? segs) 0 (apply max (map (lambda (s) (vector-ref s 0)) segs))))
                       (over (- (wide segs) width)))
                   (if (or (<= over 0) (= worst 0))
                       segs
                       ;; the last part of that rank: cut short if that is enough, else gone
                       (let drop ((xs (reverse segs)) (after '()))
                         (let* ((s (car xs)) (room (- (visible-width (vector-ref s 1)) over)))
                           (cond
                             ((not (= (vector-ref s 0) worst)) (drop (cdr xs) (cons s after)))
                             ((and (>= worst 4) (>= room 8))
                              (append (reverse (cdr xs))
                                      (list (vector 0 (truncate-to-width (vector-ref s 1) room "…") (vector-ref s 2)))
                                      after))
                             (else (loop (append (reverse (cdr xs)) after))))))))))
         (over (- (wide kept) width))
         (kept (if (and (> over 0) (pair? kept))
                   (let* ((s (car kept)) (t (vector-ref s 1)) (w (visible-width t)) (room (- w over)))
                     (if (>= room 4)
                         (cons (vector 0 (string-append "…" (slice-by-column t (- w (- room 1)) (- room 1))) (vector-ref s 2))
                               (cdr kept))
                         kept))
                   kept))
         (lstr (str-join (map (lambda (s) ((vector-ref s 2) (vector-ref s 1))) kept) sep))
         (gap (make-string (max 2 (- width (visible-width lstr) rw)) #\space)))
    (truncate-to-width (string-append lstr gap right-str) width "")))

;;; ---------------------------------------------------------------------------
;;; Transcript display items & tool rendering (../pi-agent/extensions/tui)
;;; ---------------------------------------------------------------------------

;; The gutter. The first cells of a row say what the row is: in the rail style a glyph, in
;; the tags style a word of three letters. Everything else starts in the column after.
;; ▸ stands before what a click unfolds, ▾ before what a click folds again.
(define (gutter-width) (if (eq? *style* 'tags) 5 3))
(define (gutter-pad) (make-string (gutter-width) #\space))

(define (gutter kind #!optional (colour 'accent))
  (if (eq? *style* 'tags)
      (case kind
        ((you)      (string-append " " (theme-fg colour "USR") " "))
        ((queued)   (string-append " " (theme-fg 'dim "QUE") " "))
        ((ok)       (string-append " " (theme-fg 'success " OK") " "))
        ((err)      (string-append " " (theme-bg 'error (theme-fg 'bg "ERR")) " "))
        ((run)      (string-append " " (theme-fg 'accent "RUN") " "))
        ((shared)   (string-append " " (theme-fg 'success "  !") " "))
        ((private)  (string-append " " (theme-fg 'comment " !!") " "))    ; yellow is MOD here, and too near OK's green
        ((changed)  (string-append " " (theme-fg 'change "MOD") " "))
        ((note)     (string-append " " (theme-fg 'dim "SYS") " "))
        ((note-err) (string-append " " (theme-fg 'error "SYS") " "))
        ((body)     (string-append " " (theme-fg 'dim "│") "   "))
        ((shut)     (string-append "  " (theme-fg 'dim "▸") "  "))
        ((open)     (string-append "  " (theme-fg 'dim "▾") "  "))
        (else       "     "))
      (case kind
        ((you)      (string-append " " (theme-fg colour "┃") " "))
        ((queued)   (string-append " " (theme-fg 'dim "┃") " "))
        ((ok)       (string-append " " (theme-fg 'accent "✓") " "))
        ((err)      (string-append " " (theme-fg 'error "✗") " "))
        ((run)      (string-append " " (theme-fg 'dim "·") " "))
        ((shared)   (string-append " " (theme-fg 'success "!") " "))
        ((private)  (string-append (theme-fg 'change "!!") " "))
        ((changed)  "   ")
        ((note)     (string-append " " (theme-fg 'dim "┃") " "))
        ((note-err) (string-append " " (theme-fg 'error "┃") " "))
        ((body)     (string-append " " (theme-fg 'dim "│") " "))
        ((shut)     (string-append " " (theme-fg 'dim "▸") " "))
        ((open)     (string-append " " (theme-fg 'dim "▾") " "))
        (else       "   "))))

;; Item forms:
;;   (vector 'user text generated?)
;;   (vector 'assistant text thinking thinking-label)
;;   (vector 'tool call-id who command timeout-s status output is-error?
;;           start-ms run-ms end changed diff)
;;     who:     the shell's name, or "!" / "!!" for a command you ran yourself
;;     status:  'pending | 'success | 'error
;;     end:     exit status, or 'timeout | 'cancelled
;;     changed: ((mark . file) ...) it changed in the working copy, mark "+" new, "-" gone,
;;              "±" changed; diff: that change, ready to draw
;;   (vector 'notice text is-error?)
;;   (vector 'metrics seconds up down tok-per-second interrupted?)

(define (make-tool-item call-id who command timeout-s status output err? #!optional (start-ms (now-ms)))
  (vector 'tool call-id who command timeout-s status output err? start-ms #f #f '() #f))

(define (one-line-summary s max-w)
  (let* ((collapsed (str-trim (str-replace-all (str-replace-all (str-replace-all s "\r\n" " ") "\n" " ") "\t" " ")))
         (clean (let loop ((cur collapsed))
                  (let ((next (str-replace-all cur "  " " ")))
                    (if (string=? next cur) cur (loop next))))))
    (head-truncate-to-width clean max-w)))

;; What a command printed, made safe to draw. Colour (SGR) stays; every other escape
;; sequence and control byte goes; a carriage return does what it does on a terminal,
;; so of a progress bar only its last state is left.
(define (display-safe-text s)
  (let ((len (string-length s)))
    (let loop ((i 0) (line '()) (acc '()))
      (define (line-so-far) (apply string-append (reverse line)))
      (if (>= i len)
          (apply string-append (reverse (cons (line-so-far) acc)))
          (let ((b (char->integer (string-ref s i))))
            (cond
              ((= b 10) (loop (+ i 1) '() (cons "\n" (cons (line-so-far) acc))))
              ((= b 13)
               (if (and (< (+ i 1) len) (char=? (string-ref s (+ i 1)) #\newline))
                   (loop (+ i 1) line acc)
                   (loop (+ i 1) '() acc)))
              ((= b 27)
               (let* ((end (min len (or (ansi-seq-end s i) (+ i 1))))
                      (seq (substring s i end)))
                 (loop end (if (ansi-sgr? seq) (cons seq line) line) acc)))
              ((= b 9) (loop (+ i 1) (cons "   " line) acc))
              ((or (< b 32) (= b 127)) (loop (+ i 1) line acc))
              (else
               (let scan ((j (+ i 1)))
                 (if (and (< j len)
                          (let ((c (char->integer (string-ref s j)))) (and (>= c 32) (not (= c 127)))))
                     (scan (+ j 1))
                     (loop j (cons (substring s i j) line) acc))))))))))

;; Without the blank lines a command leaves at the end of what it prints.
(define (drop-trailing-blank s)
  (let loop ((i (string-length s)))
    (if (and (> i 0) (char-whitespace? (string-ref s (- i 1))))
        (loop (- i 1))
        (substring s 0 i))))

;; Rows without the blank ones at the end; a row that only switches a colour off is blank.
(define (drop-blank-tail rows)
  (let loop ((rs (reverse rows)))
    (if (and (pair? rs) (string=? (str-trim (strip-terminal-sequences (car rs))) ""))
        (loop (cdr rs))
        (reverse rs))))

;; A line that sets a colour must not leak it into the next row.
(define (close-sgr line)
  (if (str-contains? line "\x1b") (string-append line "\x1b[0m") line))

;; What stands at the right end of a command's row: how long it has run against its
;; timeout while it runs, how long it took once that is worth a glance, how it failed.
(define (tool-row-note item err? now)
  (let* ((st (vector-ref item 5))
         (start (vector-ref item 8))
         (ran (vector-ref item 9))
         (end (vector-ref item 10))
         (took (and ran (>= ran 1000) (fmt-run-ms ran))))
    (cond
      ((eq? st 'pending)
       (let ((el (if start (quotient (- now start) 1000) 0)))
         (if (>= el 1)
             (theme-fg 'dim (string-append (fmt-duration el) " / " (number->string (vector-ref item 4)) "s"))
             "")))
      (err?
       (let ((why (cond ((eq? end 'timeout) "timed out")
                        ((eq? end 'cancelled) "cancelled")
                        ((integer? end) (string-append "exit " (number->string end)))
                        (else #f))))
         (theme-fg 'error (str-join (filter identity (list why took)) " · "))))
      (took (theme-fg 'dim took))
      (else ""))))

;; Does this colour sequence leave the foreground at the terminal's own?
(define (sgr-default-fg? seq)
  (let* ((body (substring seq 2 (- (string-length seq) 1)))
         (codes (if (string=? body "") '("0") (string-split body ";" #t))))
    (let loop ((cs codes) (default? #f))
      (cond
        ((null? cs) default?)
        ;; an extended colour takes the codes after it: 5;n or 2;r;g;b
        ((member (car cs) '("38" "48" "58"))
         (let* ((n (cond ((null? (cdr cs)) 0) ((string=? (cadr cs) "5") 2) ((string=? (cadr cs) "2") 4) (else 0)))
                (rest (let skip ((xs (cdr cs)) (n n)) (if (or (= n 0) (null? xs)) xs (skip (cdr xs) (- n 1))))))
           (loop rest (if (string=? (car cs) "38") #f default?))))
        ((member (car cs) '("0" "" "39")) (loop (cdr cs) #t))
        (else
         (let ((n (string->number (car cs))))
           (loop (cdr cs)
                 (if (and n (or (and (>= n 30) (<= n 37)) (and (>= n 90) (<= n 97)))) #f default?))))))))

;; A line on a quiet ground: what it does not colour itself is drawn as command output
;; is, so that in a diff the changed lines stand out and the code around them steps back.
(define (on-quiet-ground line)
  (let ((ground (rgb-fg-code (palette-rgb 'tool-out)))
        (len (string-length line)))
    (let loop ((i 0) (start 0) (acc '()))
      (cond
        ((>= i len)
         (apply string-append ground (reverse (cons "\x1b[0m" (cons (substring line start len) acc)))))
        ((= (char->integer (string-ref line i)) 27)
         (let* ((end (min len (or (ansi-seq-end line i) (+ i 1))))
                (seq (substring line i end)))
           (if (and (ansi-sgr? seq) (sgr-default-fg? seq))
               (loop end end (cons ground (cons seq (cons (substring line start i) acc))))
               (loop end start acc))))
        (else (loop (+ i 1) start acc))))))

;; A diff of one file often opens with a line that names the file ("Added regular file
;; x:"). The row above the diff has said that already.
(define (diff-without-its-title diff changed)
  (let ((nl (str-index-of diff "\n")))
    (if (and nl (pair? changed) (null? (cdr changed))
             (str-suffix? (string-append (cdar changed) ":")
                          (str-trim (strip-terminal-sequences (substring diff 0 nl)))))
        (substring diff (+ nl 1))
        diff)))

;; What a command changed in the working copy: the files, each after its mark (+ new,
;; - gone, ± changed), and the whole diff as rows. A diff longer than two hundred rows
;; is cut there and counted.
(define (tool-files-line item)
  (let ((changed (vector-ref item 11)))
    (and (pair? changed)
         (str-join (map (lambda (c)
                          (string-append (cond ((string=? (car c) "+") (theme-fg 'success "+ "))
                                               ((string=? (car c) "-") (theme-fg 'error "- "))
                                               ((string=? (car c) "") "")
                                               (else (theme-fg 'change "± ")))
                                         (theme-fg 'muted (cdr c))))
                        changed)
                   "  "))))

(define (tool-diff-rows item inner)
  (let* ((diff (vector-ref item 12))
         (rows (if (and (string? diff) (> (string-length (str-trim diff)) 0))
                   (drop-blank-tail
                    (append-map (lambda (l) (wrap-text-with-ansi (on-quiet-ground l) inner))
                                (str-split-lines (drop-trailing-blank diff))))
                   '())))
    (if (> (length rows) 200)
        (append (take rows 200)
                (list (theme-fg 'dim (string-append "… +" (number->string (- (length rows) 200)) " lines"))))
        rows)))

;; The lines a command printed, without the blank ones it leaves at the end.
(define (tool-output-lines item)
  (let ((text (drop-trailing-blank (vector-ref item 6))))
    (if (string=? text "") '() (str-split-lines text))))

;; "!" or "!!" when you ran the command yourself, else #f.
(define (tool-mine item)
  (let ((who (vector-ref item 2)))
    (and (string? who) (or (string=? who "!") (string=? who "!!")) who)))

;; The end of what a command printed: n rows at most, the first of them a count when
;; there was more. The last line of a failure is the reason, in red.
(define (tool-preview-rows item width n)
  (let* ((err? (or (vector-ref item 7) (eq? (vector-ref item 5) 'error)))
         (pad (gutter-pad))
         (lines (tool-output-lines item))
         (total (length lines))
         (shown (if (<= total n) lines (drop lines (- total (- n 1)))))
         (last-i (- (length shown) 1)))
    (append
     (if (> total n)
         (list (string-append pad (theme-fg 'dim (string-append "… " (number->string (- total (- n 1))) " lines above"))))
         '())
     (let loop ((ls shown) (i 0) (acc '()))
       (if (null? ls)
           (reverse acc)
           (loop (cdr ls) (+ i 1)
                 (cons (truncate-to-width
                        (string-append pad (if (and err? (= i last-i))
                                               (theme-fg 'error (strip-terminal-sequences (car ls)))
                                               (theme-fg 'tool-out (close-sgr (car ls)))))
                        width "…")
                       acc)))))))

;; What a command changed, as rows of their own: the names, then the diff.
(define (tool-edit-rows item width)
  (let ((files (tool-files-line item))
        (pad (gutter-pad)))
    (if files
        (cons (truncate-to-width (string-append (gutter 'changed) files) width "…")
              (map (lambda (r) (truncate-to-width (string-append pad r) width ""))
                   (tool-diff-rows item (max 8 (- width (gutter-width) 1)))))
        '())))

;; Under a command, on one dim rail: the command in full when its row had to cut it,
;; then max-out lines of what it printed, then what it changed. A failure is at the end
;; of the output and so is anything still running, so those show the tail.
;; -> (values rows more), more: which of the rows counts the lines not shown, or #f
(define (render-tool-body item width cut? max-out)
  (let* ((dim (lambda (s) (theme-fg 'dim s)))
         (rail (gutter 'body))
         (inner (max 8 (- width (gutter-width) 1)))
         (st (vector-ref item 5))
         (err? (or (vector-ref item 7) (eq? st 'error)))
         (cmd-rows
          (if cut?
              (let loop ((ls (str-split-lines (str-replace-all (vector-ref item 3) "\t" "   "))) (first? #t) (acc '()))
                (if (null? ls)
                    (reverse acc)
                    (let* ((wrapped (wrap-text-with-ansi (theme-fg 'text (car ls)) (max 4 (- inner 2))))
                           (rows (if (null? wrapped) (list "") wrapped)))
                      (loop (cdr ls) #f
                            (append (reverse
                                     (cons (string-append (if first? (dim "$ ") "  ") (car rows))
                                           (map (lambda (r) (string-append "  " r)) (cdr rows))))
                                    acc)))))
              '()))
         (lines (tool-output-lines item))
         (total (length lines))
         (tail? (or err? (eq? st 'pending)))
         (hidden (max 0 (- total max-out)))
         (shown (cond ((= hidden 0) lines)
                      (tail? (drop lines hidden))
                      (else (take lines max-out))))
         (wrapped (drop-blank-tail
                   (append-map (lambda (l) (wrap-text-with-ansi (theme-fg 'tool-out (close-sgr l)) inner))
                               shown)))
         (count-row (and (> hidden 0)
                         (dim (if tail?
                                  (string-append "… " (number->string hidden) " lines above")
                                  (string-append "… +" (number->string hidden) " lines")))))
         (out-rows (cond ((= total 0) (if (eq? st 'pending) '() (list (dim "(no output)"))))
                         ((not count-row) wrapped)
                         (tail? (cons count-row wrapped))
                         (else (append wrapped (list count-row)))))
         (files (tool-files-line item))
         (diff-rows (append (if files (list files) '())
                            (tool-diff-rows item inner)))
         (before (+ (length cmd-rows) (if (and (pair? cmd-rows) (pair? out-rows)) 1 0))))
    (values
     (map (lambda (r) (truncate-to-width (string-append rail r) width ""))
          (append cmd-rows
                  (if (and (pair? cmd-rows) (pair? out-rows)) (list "") '())
                  out-rows
                  (if (and (pair? diff-rows) (or (pair? cmd-rows) (pair? out-rows))) (list "") '())
                  diff-rows))
     (and count-row (if tail? before (+ before (length wrapped)))))))

;; A command is a row: what it is in the gutter, the command, and at the right end how
;; it went. There is one tool, so its name says nothing.
;; -> (values row cut?), cut? when the row could not hold the whole command
(define (tool-head-row item width now)
  (let* ((cmd (vector-ref item 3))
         (st (vector-ref item 5))
         (err? (or (vector-ref item 7) (eq? st 'error)))
         (mine (tool-mine item))
         (mark (gutter (cond ((equal? mine "!!") 'private)
                             (mine 'shared)
                             ((eq? st 'pending) 'run)
                             (err? 'err)
                             (else 'ok))))
         (note (tool-row-note item err? now))
         (note-w (visible-width note))
         (room (max 8 (- width (gutter-width) 1 (if (> note-w 0) (+ note-w 2) 0))))
         (flat (one-line-summary cmd room))
         (cut? (or (str-contains? (str-trim cmd) "\n") (not (string=? flat (one-line-summary cmd 100000)))))
         (left (string-append mark (theme-fg 'tool-title flat)))
         (head (if (> note-w 0)
                   (string-append left
                                  (make-string (max 2 (- width 1 note-w (visible-width left))) #\space)
                                  note)
                   left)))
    (values (truncate-to-width head width "…") cut?)))

;; The rows of a command, and which of them are its handles: a click on a handle shows
;; all the command printed, a second click what was shown before. Its own row is a
;; handle, and so is the row that counts the lines not shown.
;;   'preview  the last three lines, the files it changed and their diff
;;   'open     the command in full and forty lines, on a rail
;;   'all      the same, with every line
;; A command you ran yourself has no preview: twelve lines on the rail, or all.
;; -> (values rows handles)
(define (tool-item-rows item mode width now)
  (receive (head cut?) (tool-head-row item width now)
    (let ((mine (tool-mine item)))
      (if (and (eq? mode 'preview) (not mine))
          (values (cons head (append (tool-preview-rows item width 3) (tool-edit-rows item width)))
                  (if (> (length (tool-output-lines item)) 3) '(0 1) '(0)))
          (receive (body more)
              (render-tool-body item width cut? (cond ((eq? mode 'all) 1000000) (mine 12) (else 40)))
            (values (cons head body)
                    (if more (list 0 (+ 1 more)) '(0))))))))

;; The line that closes a run: 6s · ↑29.1K ↓623 · 48 tok/s
(define (run-metrics-text secs up down tps)
  (str-join (filter identity
                    (list (fmt-duration secs)
                          (and (> (+ up down) 0) (string-append "↑" (fmt-tokens up) " ↓" (fmt-tokens down)))
                          (and tps (string-append (number->string (inexact->exact (round tps))) " tok/s"))))
            " · "))

(define (render-metrics-item it width)
  (list "" (truncate-to-width
            (string-append (gutter-pad) (theme-fg 'dim (string-append (run-metrics-text (vector-ref it 1) (vector-ref it 2)
                                                                               (vector-ref it 3) (vector-ref it 4))
                                                             (if (vector-ref it 5) " · interrupted" ""))))
            width "…")))

(define (render-user-item text generated? width)
  (let* ((prefix (gutter 'you (if generated? 'dim 'accent)))
         (inner (max 4 (- width (gutter-width))))
         (body (render-markdown text inner 0)))
    (cons "" (map (lambda (l) (string-append prefix l)) body))))

(define (render-notice-item text is-error? width)
  (let* ((prefix (gutter (if is-error? 'note-err 'note)))
         (inner (max 4 (- width (gutter-width))))
         (body (render-markdown text inner 0)))
    (cons "" (map (lambda (l) (string-append prefix l)) body))))

;; A thought: in full, dim and slanted, under ▾; or one row that counts its lines, after
;; ▸. Its first row is its handle. -> rows, none when nothing was thought
(define (thought-rows thinking full? width)
  (let ((t (if (string? thinking) (str-trim thinking) "")))
    (if (string=? t "")
        '()
        (let ((raw (str-split-lines t)))
          (if full?
              (let* ((inner (max 8 (- width (gutter-width) 1)))
                     (paint (lambda (l) (theme-fg 'thinking (theme-italic l))))
                     (wrapped (append-map (lambda (l)
                                            (if (string=? (str-trim l) "")
                                                (list "")
                                                (wrap-text-with-ansi l inner)))
                                          raw)))
                (cons (string-append (gutter 'open) (paint (car wrapped)))
                      (map (lambda (l) (string-append (gutter-pad) (paint l))) (cdr wrapped))))
              (let ((n (length raw)))
                (list (string-append (gutter 'shut)
                                     (theme-fg 'dim (string-append "thought, " (number->string n)
                                                                   (if (= n 1) " line" " lines")))))))))))

;; A run of commands and thoughts as one row: how many of each, and how many of the
;; commands failed. parts: ((tool . item) | (thought . item) ...). The row is the run's handle.
(define (block-row parts open? width)
  (let* ((tools (filter (lambda (p) (eq? (car p) 'tool)) parts))
         (nt (length tools))
         (nf (length (filter (lambda (p) (or (vector-ref (cdr p) 7) (eq? (vector-ref (cdr p) 5) 'error))) tools)))
         (nth (- (length parts) nt))
         (count (lambda (n one many) (string-append (number->string n) " " (if (= n 1) one many))))
         (muted (lambda (s) (theme-fg 'muted s))))
    (truncate-to-width
     (string-append
      (gutter (if open? 'open 'shut))
      (str-join
       (filter identity
               (list (and (> nt 0)
                          (string-append (muted (count nt "command" "commands"))
                                         (if (> nf 0)
                                             (string-append (muted ", ") (theme-fg 'error (string-append (number->string nf) " failed")))
                                             "")))
                     (and (> nth 0) (muted (count nth "thought" "thoughts")))))
       (theme-fg 'dim " · ")))
     width "…")))

;;; ---------------------------------------------------------------------------
;;; Fuzzy matcher & ChoicePanel picker (/spinner, /label)
;;; ---------------------------------------------------------------------------

(define (fuzzy-score query text)
  (let ((q (string-downcase query))
        (t (string-downcase text)))
    (let ((qlen (string-length q))
          (tlen (string-length t)))
      (if (= qlen 0)
          100
          (let ((sub (str-index-of t q)))
            (if sub
                (+ 1000 (- 500 (min 500 sub)) (- 100 (min 100 (- tlen qlen))))
                (let loop ((qi 0) (ti 0) (score 0) (streak 0))
                  (cond
                    ((= qi qlen) score)
                    ((= ti tlen) #f)
                    ((char=? (string-ref q qi) (string-ref t ti))
                     (loop (+ qi 1) (+ ti 1) (+ score 10 (* streak 5)) (+ streak 1)))
                    (else (loop qi (+ ti 1) score 0))))))))))

(define (fuzzy-filter-choices choices query)
  (if (string=? (str-trim query) "")
      choices
      (let ((scored (filter-map (lambda (c)
                                  (let ((sc (fuzzy-score query (vector-ref c 1))))
                                    (and sc (cons sc c))))
                                choices)))
        (map cdr (sort scored (lambda (a b) (> (car a) (car b))))))))

;; Picker record: choices = list of (vector value label description-or-#f spinner-idx-or-#f)
(define-record-type picker-state
  (make-picker-state title all-choices shown current index query on-done)
  picker-state?
  (title       pk-title)
  (all-choices pk-all)
  (shown       pk-shown   pk-shown-set!)
  (current     pk-current)
  (index       pk-index   pk-index-set!)
  (query       pk-query   pk-query-set!)
  (on-done     pk-on-done))

(define (picker-open title choices current on-done)
  (let ((idx (let loop ((cs choices) (i 0))
               (cond ((null? cs) 0)
                     ((equal? (vector-ref (car cs) 0) current) i)
                     (else (loop (cdr cs) (+ i 1)))))))
    (make-picker-state title choices choices current idx "" on-done)))

(define (picker-update-filter! pk new-q)
  (pk-query-set! pk new-q)
  (let ((s (fuzzy-filter-choices (pk-all pk) new-q)))
    (pk-shown-set! pk s)
    (pk-index-set! pk 0)))

(define (picker-render pk width max-height tick-ms)
  (let* ((dim (lambda (s) (theme-fg 'dim s)))
         (acc (lambda (s) (theme-fg 'accent s)))
         (inner (max 8 (- width 2)))
         (max-vis (max 1 (min 10 (- max-height 6))))
         (shown (pk-shown pk))
         (cnt (length shown))
         (idx (if (= cnt 0) 0 (max 0 (min (pk-index pk) (- cnt 1)))))
         (start (max 0 (min (- idx (quotient max-vis 2)) (max 0 (- cnt max-vis)))))
         (end (min cnt (+ start max-vis)))
         (vis (take (drop shown start) (max 0 (- end start))))
         (lbl-w (min (max 12 (if (null? vis) 12 (apply max (map (lambda (c) (visible-width (vector-ref c 1))) vis))))
                     (max 10 (quotient inner 2))))
         (q (pk-query pk))
         (qline (string-append " " (acc "┃ ")
                               (if (= (string-length q) 0)
                                   (string-append "\x1b[7m \x1b[27m" (dim "Filter…"))
                                   (string-append q "\x1b[7m \x1b[27m"))))
         (rows
          (if (= cnt 0)
              (list (string-append "   " (dim "No matches")))
              (let loop ((cs vis) (i start) (out '()))
                (if (null? cs)
                    (reverse out)
                    (let* ((c (car cs))
                           (sel? (= i idx))
                           (cur? (equal? (vector-ref c 0) (pk-current pk)))
                           (ptr (if sel? (acc "› ") "  "))
                           (mk (if cur? (acc "✓ ") "  "))
                           (lbl (truncate-to-width (vector-ref c 1) lbl-w "…"))
                           (pad (make-string (max 0 (- lbl-w (visible-width lbl))) #\space))
                           (sp-idx (vector-ref c 3))
                           (desc (cond
                                   ((and sp-idx (>= inner 36))
                                    (let* ((fc (spinner-frame-count-at sp-idx))
                                           (iv (max 40 (spinner-interval-at sp-idx)))
                                           (fi (modulo (quotient tick-ms iv) (max 1 fc)))
                                           (live (spinner-frame-at sp-idx fi)))
                                      (string-append pad "   " (acc live) "  " (dim (spinner-preview sp-idx 5)))))
                                   ((and (vector-ref c 2) (>= inner 32))
                                    (string-append pad "   " (dim (vector-ref c 2))))
                                   (else ""))))
                      (loop (cdr cs) (+ i 1)
                            (cons (truncate-to-width
                                   (string-append " " ptr mk (if sel? (acc lbl) lbl) desc)
                                   width "…")
                                  out))))))))
    (append
     (list "" (string-append " " (dim (pk-title pk))) "" qline "")
     (if (> start 0) (list (string-append "     " (dim (string-append "↑ " (number->string start) " more")))) '())
     rows
     (if (< end cnt) (list (string-append "     " (dim (string-append "↓ " (number->string (- cnt end)) " more")))) '())
     (list "" (truncate-to-width (string-append " " (dim "↑↓ move · type to filter · Enter select · Esc cancel")) width "…")))))

;;; ---------------------------------------------------------------------------
;;; ModelPanel (/models, Ctrl+L) & ThinkingPanel (/thinking)
;;; ---------------------------------------------------------------------------

(define-record-type model-panel-state
  (make-model-panel all shown index query
                    cur-prov cur-model saved-prov saved-model saved-thinking
                    cur-thinking chosen-thinking
                    catalog-jobs status-text status-color
                    sort-by used)
  model-panel-state?
  (all             mp-all             mp-all-set!)
  (shown           mp-shown           mp-shown-set!)
  (index           mp-index           mp-index-set!)
  (query           mp-query           mp-query-set!)
  (cur-prov        mp-cur-prov)
  (cur-model       mp-cur-model)
  (saved-prov      mp-saved-prov)
  (saved-model     mp-saved-model)
  (saved-thinking  mp-saved-thinking)
  (cur-thinking    mp-cur-thinking)
  (chosen-thinking mp-chosen-thinking mp-chosen-thinking-set!)
  (catalog-jobs    mp-catalog-jobs    mp-catalog-jobs-set!)
  (status-text     mp-status-text     mp-status-text-set!)
  (status-color    mp-status-color    mp-status-color-set!)
  (sort-by         mp-sort-by         mp-sort-by-set!)       ; 'custom | 'recent | 'name
  (used            mp-used))                                 ; ((provider/id . epoch) ...)

(define (mp-same-model? m prov id)
  (and m (string? prov) (string? id)
       (string=? (me-provider m) prov)
       (string=? (me-id m) id)))

;; Your favourites: the models you starred, in an order of your own. The place of one in
;; that order is its number, and Alt+1 to Alt+9 take the first nine from anywhere.
(define (favourite-slot key)                ; counted from 0, or #f
  (let loop ((fs *favourites*) (i 0))
    (cond ((null? fs) #f)
          ((string=? (car fs) key) i)
          (else (loop (cdr fs) (+ i 1))))))

(define (favourites-set! keys)
  (set! *favourites* keys)
  (handle-exceptions _ #f (save-user-setting! "favourites" keys)))

(define (favourite-toggle! key)
  (favourites-set! (if (favourite-slot key)
                       (filter (lambda (k) (not (string=? k key))) *favourites*)
                       (append *favourites* (list key)))))

(define (favourite-move! key delta)         ; one place up (-1) or down (1)
  (let* ((i (favourite-slot key))
         (j (and i (+ i delta))))
    (when (and j (>= j 0) (< j (length *favourites*)))
      (let ((v (list->vector *favourites*)))
        (vector-set! v i (vector-ref v j))
        (vector-set! v j key)
        (favourites-set! (vector->list v))))))

;; How long ago, in one unit: 5 m, 2 h, 3 d, 9 w.
(define (fmt-ago secs)
  (cond ((< secs 3600)    (string-append (number->string (max 1 (quotient secs 60))) " m"))
        ((< secs 86400)   (string-append (number->string (quotient secs 3600)) " h"))
        ((< secs 1209600) (string-append (number->string (quotient secs 86400)) " d"))
        (else             (string-append (number->string (quotient secs 604800)) " w"))))

;; The order of the list. custom: your favourites in their order, then the rest by when
;; each was last used. recent: all of them by that. name: by name.
(define (mp-order models sort-by used)
  (let* ((key (lambda (m) (model-key (me-provider m) (me-id m))))
         (last-used (lambda (m) (let ((p (assoc (key m) used))) (if p (cdr p) 0))))
         (by-name (lambda (a b)
                    (if (string=? (me-id a) (me-id b))
                        (string<? (me-provider a) (me-provider b))
                        (string<? (me-id a) (me-id b)))))
         (by-recent (lambda (a b)
                      (let ((ua (last-used a)) (ub (last-used b)))
                        (if (= ua ub) (by-name a b) (> ua ub))))))
    (case sort-by
      ((name) (sort models by-name))
      ((recent) (sort models by-recent))
      (else
       (let ((slot (lambda (m) (favourite-slot (key m)))))
         (append (sort (filter slot models) (lambda (a b) (< (slot a) (slot b))))
                 (sort (filter (lambda (m) (not (slot m))) models) by-recent)))))))

(define (mp-refilter! mp #!optional (preferred #f))
  (let* ((q (str-trim (mp-query mp)))
         (all (mp-all mp))
         (sp (mp-saved-prov mp))
         (sm (mp-saved-model mp))
         (filtered
          (if (= (string-length q) 0)
              (mp-order all (mp-sort-by mp) (mp-used mp))
              (let ((scored
                     (filter-map
                      (lambda (m)
                        (let* ((hay (string-append (me-id m) " " (me-provider m) " "
                                                   (me-provider m) "/" (me-id m) " "
                                                   (me-name m)
                                                   (if (mp-same-model? m sp sm) " default" "")))
                               (sc (fuzzy-score q hay)))
                          (and sc (cons sc m))))
                      all)))
                (map cdr (sort scored (lambda (a b) (> (car a) (car b))))))))
         (kept (if preferred
                   (let loop ((xs filtered) (i 0))
                     (cond ((null? xs) -1)
                           ((mp-same-model? (car xs) (me-provider preferred) (me-id preferred)) i)
                           (else (loop (cdr xs) (+ i 1)))))
                   -1)))
    (mp-shown-set! mp filtered)
    (mp-index-set! mp (cond ((>= kept 0) kept)
                            ((> (string-length q) 0) 0)
                            (else (min (mp-index mp) (max 0 (- (length filtered) 1))))))))

(define (mp-selected-model mp)
  (let ((sh (mp-shown mp)))
    (if (null? sh)
        #f
        (list-ref sh (max 0 (min (mp-index mp) (- (length sh) 1)))))))

(define (mp-level-for mp m)
  (if (not m)
      "off"
      (clamp-thinking-level (me-levels m) (or (mp-chosen-thinking mp) (mp-cur-thinking mp) "off"))))

(define (mp-shift-thinking! mp delta)
  (let ((m (mp-selected-model mp)))
    (when m
      (let* ((levels (me-levels m))
             (cur (mp-level-for mp m))
             (idx (let loop ((xs levels) (i 0))
                    (cond ((null? xs) 0)
                          ((string=? (car xs) cur) i)
                          (else (loop (cdr xs) (+ i 1))))))
             (next-idx (max 0 (min (- (length levels) 1) (+ idx delta)))))
        (mp-chosen-thinking-set! mp (list-ref levels next-idx))))))

(define (mp-dispose! mp)
  (when mp
    (for-each catalog-job-abort! (mp-catalog-jobs mp))
    (mp-catalog-jobs-set! mp '())))

(define (mp-slider-moving? mp)
  (and mp
       (let ((m (mp-selected-model mp)))
         (and m (thinking-slider-moving? (mp-level-for mp m))))))

(define (mp-render mp width max-height now-ms-val)
  (let* ((dim (lambda (s) (theme-fg 'dim s)))
         (acc (lambda (s) (theme-fg 'accent s)))
         (inner (max 10 (- width 2)))
         (max-vis (max 1 (min 10 (- max-height 13))))
         (shown (mp-shown mp))
         (cnt (length shown))
         (idx (if (= cnt 0) 0 (max 0 (min (mp-index mp) (- cnt 1)))))
         (start (max 0 (min (- idx (quotient max-vis 2)) (max 0 (- cnt max-vis)))))
         (end (min cnt (+ start max-vis)))
         (vis (take (drop shown start) (max 0 (- end start))))
         (key (lambda (m) (model-key (me-provider m) (me-id m))))
         (id-w (min (max 12 (if (null? vis) 12 (apply max (map (lambda (m) (visible-width (me-id m))) vis))))
                    (max 10 (quotient inner 2))))
         (prov-w (if (null? vis) 4 (apply max (map (lambda (m) (visible-width (me-provider m))) vis))))
         (now-s (now-epoch))
         (ago (lambda (m)
                (cond ((mp-same-model? m (mp-cur-prov mp) (mp-cur-model mp)) "now")
                      ((assoc (key m) (mp-used mp)) => (lambda (p) (fmt-ago (max 0 (- now-s (cdr p))))))
                      (else "—"))))
         (head (string-append
                " " (dim "Models") "   " (dim "sort")
                (apply string-append
                       (map (lambda (s)
                              (string-append "  " ((if (eq? s (mp-sort-by mp)) acc dim) (symbol->string s))))
                            '(custom recent name)))))
         (q (mp-query mp))
         (qline (string-append " " (acc "┃ ")
                               (if (= (string-length q) 0)
                                   (string-append "\x1b[7m \x1b[27m" (dim "type to search"))
                                   (string-append q "\x1b[7m \x1b[27m"))))
         (rows
          (if (= cnt 0)
              (list (string-append "   " (dim "No matching models (try /login or configure config.sexp)")))
              (let loop ((ms vis) (i start) (out '()))
                (if (null? ms)
                    (reverse out)
                    (let* ((m (car ms))
                           (sel? (= i idx))
                           (cur? (mp-same-model? m (mp-cur-prov mp) (mp-cur-model mp)))
                           (def? (mp-same-model? m (mp-saved-prov mp) (mp-saved-model mp)))
                           (slot (favourite-slot (key m)))
                           ;; a star, and the place among the favourites that Alt+number takes
                           (star (cond ((not slot) "     ")
                                       ((< slot 9) (string-append (theme-fg 'change "★") " " (dim (number->string (+ slot 1))) "  "))
                                       (else (string-append (theme-fg 'change "★") "    "))))
                           (id (truncate-to-width (me-id m) id-w "…"))
                           (pad (make-string (max 0 (- id-w (visible-width id))) #\space))
                           (prov (me-provider m))
                           (ppad (make-string (max 0 (- prov-w (visible-width prov))) #\space))
                           (a (ago m))
                           (apad (make-string (max 0 (- 4 (visible-width a))) #\space))
                           (notes (append (if cur? (list (theme-fg 'success "in use")) '())
                                          (if def? (list (dim "default")) '()))))
                      (loop (cdr ms) (+ i 1)
                            (cons (truncate-to-width
                                   (string-append " " (if sel? (acc "› ") "  ") star
                                                  (if sel? (acc (theme-bold id)) id) pad
                                                  "   " (theme-fg 'muted prov) ppad
                                                  "   " apad (dim a)
                                                  (if (null? notes) "" (string-append "   " (str-join notes (dim " · ")))))
                                   width "…")
                                  out)))))))
         (sel-m (mp-selected-model mp))
         (sl-levels (if sel-m (me-levels sel-m) '()))
         (sl-level (and sel-m (mp-level-for mp sel-m)))
         (sl-note (if (and (mp-saved-thinking mp) sl-level
                           (not (string=? (mp-saved-thinking mp) sl-level))
                           (mp-same-model? sel-m (mp-saved-prov mp) (mp-saved-model mp)))
                      (string-append "default: " (mp-saved-thinking mp))
                      "thinking"))
         (slider-rows (map (lambda (r) (truncate-to-width (string-append " " r) width ""))
                           (render-thinking-slider inner sl-levels sl-level sl-note now-ms-val)))
         (status-row (if (mp-status-text mp)
                         (list "" (truncate-to-width
                                   (string-append " " (theme-fg (mp-status-color mp) (mp-status-text mp)))
                                   width "…"))
                         '()))
         (help (list "enter use · ctrl+f favourite · alt+↑↓ its place · alt+1–9 a favourite, from anywhere · ←→ thinking · tab sort"
                     "ctrl+s save as default · alt+r refresh · esc back")))
    (append
     (list "" head "" qline "")
     (if (> start 0) (list (string-append "       " (dim (string-append "↑ " (number->string start) " more")))) '())
     rows
     (if (< end cnt) (list (string-append "       " (dim (string-append "↓ " (number->string (- cnt end)) " more")))) '())
     (list "")
     slider-rows
     status-row
     (cons "" (map (lambda (h) (truncate-to-width (string-append " " (dim h)) width "…")) help)))))

(define-record-type thinking-panel-state
  (make-thinking-panel levels index current saved)
  thinking-panel-state?
  (levels  tp-levels)
  (index   tp-index   tp-index-set!)
  (current tp-current)
  (saved   tp-saved))

(define (tp-selected-level tp)
  (let ((ls (tp-levels tp)))
    (if (null? ls) "off" (list-ref ls (max 0 (min (tp-index tp) (- (length ls) 1)))))))

(define (tp-slider-moving? tp)
  (and tp (thinking-slider-moving? (tp-selected-level tp))))

(define (tp-render tp width now-ms-val)
  (let* ((dim (lambda (s) (theme-fg 'dim s)))
         (inner (max 10 (- width 2)))
         (levels (tp-levels tp))
         (cnt (length levels))
         (lvl (tp-selected-level tp))
         (note (str-join
                (filter identity
                        (list (and (equal? lvl (tp-current tp)) "in use")
                              (and (equal? lvl (tp-saved tp)) "default")))
                " · "))
         (slider-rows (map (lambda (r) (truncate-to-width (string-append " " r) width ""))
                           (render-thinking-slider inner levels lvl note now-ms-val)))
         (help (string-append "←→ adjust · 1–" (number->string (min 9 cnt))
                              " choose · enter select · ctrl+s save as default · esc back")))
    (append
     (list "" (string-append " " (dim "Thinking")) "")
     slider-rows
     (list "" (truncate-to-width (string-append " " (dim help)) width "…")))))

;;; ---------------------------------------------------------------------------
;;; Multiline ┃ rail prompt editor
;;; ---------------------------------------------------------------------------

(define-record-type editor-state
  (make-editor-state text cursor history hist-idx saved-draft scroll-top)
  editor-state?
  (text        ed-text        ed-text-set!)
  (cursor      ed-cursor      ed-cursor-set!)
  (history     ed-history     ed-history-set!)
  (hist-idx    ed-hist-idx    ed-hist-idx-set!)
  (saved-draft ed-saved-draft ed-saved-draft-set!)
  (scroll-top  ed-scroll-top  ed-scroll-top-set!))

(define (editor-new)
  (make-editor-state "" 0 '() -1 "" 0))

(define (editor-insert! ed s)
  (let* ((t (ed-text ed))
         (c (ed-cursor ed)))
    (ed-text-set! ed (string-append (substring t 0 c) s (substring t c)))
    (ed-cursor-set! ed (+ c (string-length s)))))

(define (editor-backspace! ed)
  (let ((c (ed-cursor ed)))
    (when (> c 0)
      (let* ((t (ed-text ed))
             (prev (utf8-prev-index t c)))
        (ed-text-set! ed (string-append (substring t 0 prev) (substring t c)))
        (ed-cursor-set! ed prev)))))

(define (editor-delete-fwd! ed)
  (let* ((t (ed-text ed))
         (c (ed-cursor ed)))
    (when (< c (string-length t))
      (receive (_ next) (utf8-decode-at t c)
        (ed-text-set! ed (string-append (substring t 0 c) (substring t next)))))))

(define (editor-word-char? ch)
  (or (char-alphabetic? ch) (char-numeric? ch) (char=? ch #\_) (char=? ch #\-)))

(define (editor-move-word-left! ed)
  (let ((t (ed-text ed)))
    (let loop ((i (ed-cursor ed)))
      (if (<= i 0)
          (ed-cursor-set! ed 0)
          (let ((p (utf8-prev-index t i)))
            (if (not (editor-word-char? (string-ref t p)))
                (loop p)
                (let scan ((j p))
                  (if (<= j 0)
                      (ed-cursor-set! ed 0)
                      (let ((q (utf8-prev-index t j)))
                        (if (editor-word-char? (string-ref t q))
                            (scan q)
                            (ed-cursor-set! ed j)))))))))))

(define (editor-move-word-right! ed)
  (let* ((t (ed-text ed))
         (len (string-length t)))
    (let loop ((i (ed-cursor ed)))
      (if (>= i len)
          (ed-cursor-set! ed len)
          (if (not (editor-word-char? (string-ref t i)))
              (loop (+ i 1))
              (let scan ((j i))
                (if (or (>= j len) (not (editor-word-char? (string-ref t j))))
                    (ed-cursor-set! ed j)
                    (scan (+ j 1)))))))))

(define (editor-delete-word-back! ed)
  (let ((end (ed-cursor ed)))
    (editor-move-word-left! ed)
    (let ((start (ed-cursor ed))
          (t (ed-text ed)))
      (when (< start end)
        (ed-text-set! ed (string-append (substring t 0 start) (substring t end)))))))

(define (editor-delete-word-fwd! ed)
  (let ((start (ed-cursor ed)))
    (editor-move-word-right! ed)
    (let ((end (ed-cursor ed))
          (t (ed-text ed)))
      (ed-cursor-set! ed start)
      (when (< start end)
        (ed-text-set! ed (string-append (substring t 0 start) (substring t end)))))))

(define (editor-line-start ed)
  (let ((t (ed-text ed)))
    (let loop ((i (ed-cursor ed)))
      (cond ((<= i 0) 0)
            ((char=? (string-ref t (- i 1)) #\newline) i)
            (else (loop (- i 1)))))))

(define (editor-line-end ed)
  (let* ((t (ed-text ed))
         (len (string-length t)))
    (let loop ((i (ed-cursor ed)))
      (cond ((>= i len) len)
            ((char=? (string-ref t i) #\newline) i)
            (else (loop (+ i 1)))))))

(define (editor-history-prev! ed)
  (let ((hist (ed-history ed)))
    (when (pair? hist)
      (when (= (ed-hist-idx ed) -1)
        (ed-saved-draft-set! ed (ed-text ed)))
      (let ((next (min (- (length hist) 1) (+ (ed-hist-idx ed) 1))))
        (ed-hist-idx-set! ed next)
        (let ((txt (list-ref hist next)))
          (ed-text-set! ed txt)
          (ed-cursor-set! ed (string-length txt)))))))

(define (editor-history-next! ed)
  (when (>= (ed-hist-idx ed) 0)
    (let ((next (- (ed-hist-idx ed) 1)))
      (ed-hist-idx-set! ed next)
      (let ((txt (if (< next 0) (ed-saved-draft ed) (list-ref (ed-history ed) next))))
        (ed-text-set! ed txt)
        (ed-cursor-set! ed (string-length txt))))))

;; Queued messages, as dim rail rows above the prompt. At the right end of each: when
;; it will be delivered (matching ../pi-agent/extensions/rail/index.ts for the rest).
(define (render-queued-rail-rows steer-q followup-q width max-rows)
  (let ((entries (append (map (lambda (s) (cons "after this command" s)) steer-q)
                         (map (lambda (s) (cons "when it is done" s)) followup-q))))
    (if (null? entries)
        '()
        (let* ((n (length entries))
               (per-limit (max 1 (min 6 (quotient (max 3 max-rows) n))))
               (dim (lambda (s) (theme-fg 'dim s))))
          (append
           (append-map
            (lambda (e)
              (let* ((tag (if (>= width 60) (car e) ""))
                     (tag-w (if (string=? tag "") 0 (+ 2 (visible-width tag))))
                     (inner (max 4 (- width (gutter-width) 1 tag-w)))
                     (raw-lines (str-split-lines (cdr e)))
                     (wrapped (append-map (lambda (l) (wrap-text-with-ansi l inner)) raw-lines))
                     (clipped
                      (if (<= (length wrapped) per-limit)
                          wrapped
                          (let* ((shown (max 1 (- per-limit 1)))
                                 (hidden (- (length wrapped) shown))
                                 (note (string-append "… +" (number->string hidden)
                                                      (if (= hidden 1) " line" " lines"))))
                            (if (= per-limit 1)
                                (list (string-append (truncate-to-width (car wrapped) (max 0 (- inner (visible-width note) 1)) "")
                                                     " " note))
                                (append (take wrapped shown) (list note)))))))
                (let loop ((ls clipped) (first? #t) (acc '()))
                  (if (null? ls)
                      (reverse acc)
                      (let* ((row (string-append (gutter 'queued) (dim (car ls))))
                             (row (if (and first? (> tag-w 0))
                                      (string-append row
                                                     (make-string (max 2 (- width 1 (visible-width tag) (visible-width row))) #\space)
                                                     (dim tag))
                                      row)))
                        (loop (cdr ls) #f (cons (truncate-to-width row width "") acc)))))))
            entries)
           (list ""))))))

;; Render rail editor rows + cursor screen offset.
;; Returns (values rendered-lines-list cursor-row-in-editor cursor-col-in-editor).
(define (editor-render ed width busy? show-hw-cursor? #!optional (thinking "off") (login-active? #f) (shell-mode #f))
  (let* ((rail-col (cond
                     (busy? 'dim)
                     ((and (string? thinking) (not (string=? thinking "off")))
                      (thinking-level-slot thinking))
                     (else 'accent)))
         ;; In shell mode the gutter is the mark the row will carry: ! or !!
         (prefix (cond ((eq? shell-mode 'private) (gutter 'private))
                       (shell-mode (gutter 'shared))
                       (else (gutter 'you rail-col))))
         (inner (max 4 (- width (gutter-width))))
         (text (ed-text ed))
         (cur (ed-cursor ed))
         (placeholder (cond
                        (login-active? "waiting for the browser · or paste the callback url or a key · esc cancels")
                        ((eq? shell-mode 'private) "your shell · the model does not see this")
                        (shell-mode "your shell · the model gets the output with your next message")
                        (busy? "enter steers · alt+enter queues · esc cancels")
                        (else "")))
         (max-vis 6))
    (if (= (string-length text) 0)
        (let* ((ph (truncate-to-width placeholder (max 1 (- inner 1)) "…"))
               (cursor-ch (if show-hw-cursor? " " "\x1b[7m \x1b[27m"))
               (line (string-append prefix cursor-ch (theme-fg 'dim ph))))
          (values (list line "") 0 (gutter-width)))
        ;; Split into logical lines and wrap each at `inner` cells, tracking cursor
        (let* ((len (string-length text))
               (rows '())
               (cur-row 0)
               (cur-col 0))
          (let loop ((i 0) (row-str "") (row-w 0) (row-idx 0) (placed? #f))
            (cond
              ((>= i len)
               (let* ((need-cur? (and (not placed?) (= cur len)))
                      (final-row (if (and need-cur? (not show-hw-cursor?))
                                     (string-append row-str "\x1b[7m \x1b[27m")
                                     row-str)))
                 (when need-cur?
                   (set! cur-row row-idx)
                   (set! cur-col row-w))
                 (set! rows (reverse (cons final-row rows)))))
              ((char=? (string-ref text i) #\newline)
               (let* ((at-cur? (= i cur))
                      (final-row (if (and at-cur? (not show-hw-cursor?))
                                     (string-append row-str "\x1b[7m \x1b[27m")
                                     row-str)))
                 (when at-cur?
                   (set! cur-row row-idx)
                   (set! cur-col row-w))
                 (set! rows (cons final-row rows))
                 (loop (+ i 1) "" 0 (+ row-idx 1) (or placed? at-cur?))))
              (else
               (receive (cp next) (utf8-decode-at text i)
                 (let* ((ch (substring text i next))
                        (cw (max 1 (char-wcwidth cp)))
                        (at-cur? (= i cur))
                        (disp (if (and at-cur? (not show-hw-cursor?))
                                  (string-append "\x1b[7m" ch "\x1b[27m")
                                  ch)))
                   (if (and (> (+ row-w cw) inner) (> row-w 0))
                       (begin
                         (set! rows (cons row-str rows))
                         (when at-cur?
                           (set! cur-row (+ row-idx 1))
                           (set! cur-col 0))
                         (loop next disp cw (+ row-idx 1) (or placed? at-cur?)))
                       (begin
                         (when at-cur?
                           (set! cur-row row-idx)
                           (set! cur-col row-w))
                         (loop next (string-append row-str disp) (+ row-w cw) row-idx (or placed? at-cur?)))))))))
          (let* ((tot (length rows))
                 (st (max 0 (min (ed-scroll-top ed) (max 0 (- tot max-vis)))))
                 (st2 (cond ((< cur-row st) cur-row)
                            ((>= cur-row (+ st max-vis)) (+ (- cur-row max-vis) 1))
                            (else st)))
                 (vis (take (drop rows st2) (min max-vis (- tot st2))))
                 (top-more (if (> st2 0)
                               (list (string-append (gutter-pad) (theme-fg 'dim (string-append "↑ " (number->string st2) " more"))))
                               '()))
                 (bot-rem (- tot (+ st2 (length vis))))
                 (bot-more (if (> bot-rem 0)
                               (list (string-append (gutter-pad) (theme-fg 'dim (string-append "↓ " (number->string bot-rem) " more"))))
                               '())))
            (ed-scroll-top-set! ed st2)
            (values (append top-more
                            (map (lambda (r) (string-append prefix r)) vis)
                            bot-more
                            (list ""))
                    (+ (length top-more) (- cur-row st2))
                    (+ (gutter-width) cur-col)))))))

;;; ---------------------------------------------------------------------------
;;; Main TUI state record
;;; ---------------------------------------------------------------------------

(define-record-type tui-state
  (make-tui-state cfg cols rows branch
                  items flips
                  scroll-top follow-end? content-vec
                  sel-anchor sel-focus sel-gran sel-init-range
                  sel-press? sel-dragged? sel-autoscroll-dir sel-drag-x sel-drag-y
                  last-click-ms last-click-row last-click-col last-click-count
                  sb-drag? sb-grab-off sb-hover?
                  editor picker model-panel thinking-panel login-session
                  steer-queue followup-queue
                  flash-msg flash-until-ms
                  ctrl-c-ms
                  ;; Agent runtime state
                  session phase stream pending-tcs tool-job tool-results tool-edit-note
                  reverted-once?
                  ;; Spinner state
                  sp-name sp-interval sp-frames sp-frame-idx sp-next-ms sp-label turn-start-ms
                  ;; Input decoder state
                  in-buf paste-mode? paste-buf esc-pending-ms
                  ;; Render cache
                  prev-screen prev-cols prev-rows dirty? quit?
                  ;; The prompt as a shell, command completion, the run in progress, jobs, change tracking
                  shell-mode comp run jobs vcs snap
                  ;; The jobs panel, and long pastes standing folded in the prompt
                  jobs-panel pastes images secret settings away)
  tui-state?
  (cfg                ts-cfg)
  (cols               ts-cols               ts-cols-set!)
  (rows               ts-rows               ts-rows-set!)
  (branch             ts-branch             ts-branch-set!)
  (items              ts-items              ts-items-set!)
  (flips              ts-flips              ts-flips-set!)        ;; ((kind . item) ...): what a click has turned the other way
  (scroll-top         ts-scroll-top         ts-scroll-top-set!)
  (follow-end?        ts-follow-end?        ts-follow-end?-set!)
  (content-vec        ts-content-vec        ts-content-vec-set!)
  (sel-anchor         ts-sel-anchor         ts-sel-anchor-set!)
  (sel-focus          ts-sel-focus          ts-sel-focus-set!)
  (sel-gran           ts-sel-gran           ts-sel-gran-set!)
  (sel-init-range     ts-sel-init-range     ts-sel-init-range-set!)
  (sel-press?         ts-sel-press?         ts-sel-press?-set!)
  (sel-dragged?       ts-sel-dragged?       ts-sel-dragged?-set!)
  (sel-autoscroll-dir ts-sel-autoscroll-dir ts-sel-autoscroll-dir-set!)
  (sel-drag-x         ts-sel-drag-x         ts-sel-drag-x-set!)
  (sel-drag-y         ts-sel-drag-y         ts-sel-drag-y-set!)
  (last-click-ms      ts-last-click-ms      ts-last-click-ms-set!)
  (last-click-row     ts-last-click-row     ts-last-click-row-set!)
  (last-click-col     ts-last-click-col     ts-last-click-col-set!)
  (last-click-count   ts-last-click-count   ts-last-click-count-set!)
  (sb-drag?           ts-sb-drag?           ts-sb-drag?-set!)
  (sb-grab-off        ts-sb-grab-off        ts-sb-grab-off-set!)
  (sb-hover?          ts-sb-hover?          ts-sb-hover?-set!)
  (editor             ts-editor)
  (picker             ts-picker             ts-picker-set!)
  (model-panel        ts-model-panel        ts-model-panel-set!)
  (thinking-panel     ts-thinking-panel     ts-thinking-panel-set!)
  (login-session      ts-login-session      ts-login-session-set!)
  (steer-queue        ts-steer-queue        ts-steer-queue-set!)
  (followup-queue     ts-followup-queue     ts-followup-queue-set!)
  (flash-msg          ts-flash-msg          ts-flash-msg-set!)
  (flash-until-ms     ts-flash-until-ms     ts-flash-until-ms-set!)
  (ctrl-c-ms          ts-ctrl-c-ms          ts-ctrl-c-ms-set!)
  (session            ts-session            ts-session-set!)
  (phase              ts-phase              ts-phase-set!) ;; 'idle | 'streaming | 'tool | 'shell
  (stream             ts-stream             ts-stream-set!)
  (pending-tcs        ts-pending-tcs        ts-pending-tcs-set!)
  (tool-job           ts-tool-job           ts-tool-job-set!)
  (tool-results       ts-tool-results       ts-tool-results-set!)
  (tool-edit-note     ts-tool-edit-note     ts-tool-edit-note-set!)
  (reverted-once?     ts-reverted-once?     ts-reverted-once?-set!)
  (sp-name            ts-sp-name            ts-sp-name-set!)
  (sp-interval        ts-sp-interval        ts-sp-interval-set!)
  (sp-frames          ts-sp-frames          ts-sp-frames-set!)
  (sp-frame-idx       ts-sp-frame-idx       ts-sp-frame-idx-set!)
  (sp-next-ms         ts-sp-next-ms         ts-sp-next-ms-set!)
  (sp-label           ts-sp-label           ts-sp-label-set!)
  (turn-start-ms      ts-turn-start-ms      ts-turn-start-ms-set!)
  (in-buf             ts-in-buf             ts-in-buf-set!)
  (paste-mode?        ts-paste-mode?        ts-paste-mode?-set!)
  (paste-buf          ts-paste-buf          ts-paste-buf-set!)
  (esc-pending-ms     ts-esc-pending-ms     ts-esc-pending-ms-set!)
  (prev-screen        ts-prev-screen        ts-prev-screen-set!)
  (prev-cols          ts-prev-cols          ts-prev-cols-set!)
  (prev-rows          ts-prev-rows          ts-prev-rows-set!)
  (dirty?             ts-dirty?             ts-dirty?-set!)
  (quit?              ts-quit?              ts-quit?-set!)
  (shell-mode         ts-shell-mode         ts-shell-mode-set!)   ;; #f | 'shared (!) | 'private (!!)
  (comp               ts-comp               ts-comp-set!)         ;; #f | (text . index); index -1: dismissed
  (run                ts-run                ts-run-set!)          ;; #f | #(start-ms up down stream-ms stream-chars stream-start)
  (jobs               ts-jobs               ts-jobs-set!)         ;; (checked-ms . running)
  (vcs                ts-vcs                ts-vcs-set!)          ;; 'unknown | #f | 'jj | 'git
  (snap               ts-snap               ts-snap-set!)         ;; #(base job kind item ids) while changes are tracked
  (jobs-panel         ts-jobs-panel         ts-jobs-panel-set!)   ;; #f | #(index tall?)
  (pastes             ts-pastes             ts-pastes-set!)       ;; ((note . text) ...), newest first
  (images             ts-images             ts-images-set!)       ;; (count . (#(marker path label media) ...)) not yet sent
  (secret             ts-secret             ts-secret-set!)       ;; #f | #(name why request-path typed) while you are asked
  (settings           ts-settings           ts-settings-set!)     ;; #f | the row the settings panel is on
  (away               ts-away               ts-away-set!))        ;; #f | (pid . k): a program that has the terminal

(define (tui-state-new cfg cols rows branch)
  (make-tui-state cfg cols rows branch
                  '() '()
                  0 #t (vector)
                  #f #f 'char #f #f #f 0 0 0
                  #f 0 0 0
                  #f 0 #f
                  (editor-new) #f #f #f #f
                  '() '()
                  #f 0
                  #f
                  #f 'idle #f '() #f '() #f #f
                  "dots2" 80 #("⣾" "⣽" "⣻" "⢿" "⡿" "⣟" "⣯" "⣷") 0 0 "Thinking..." (now-ms)
                  "" #f "" #f
                  #f 0 0 #t #f
                  #f #f #f (cons 0 0) 'unknown #f
                  #f '() (cons 0 '()) #f #f #f))

;; Notes: a few words at the bottom right of the transcript, on no ground of their own,
;; that go away by themselves. The newest is the lowest. flash-msg holds them as
;; (#(until-ms text bad?) ...), newest first, or #f; flash-until-ms is when the next one goes.
(define (tui-flash-settle! ts)
  (let* ((now (now-ms))
         (all (or (ts-flash-msg ts) '()))
         (live (filter (lambda (n) (> (vector-ref n 0) now)) all)))
    (unless (= (length live) (length all)) (ts-dirty?-set! ts #t))
    (ts-flash-msg-set! ts (and (pair? live) live))
    (ts-flash-until-ms-set! ts (and (pair? live) (apply min (map (lambda (n) (vector-ref n 0)) live))))))

(define (tui-flash! ts msg #!optional (dur-ms 1600) (bad? #f))
  (ts-flash-msg-set! ts (cons (vector (+ (now-ms) dur-ms) msg bad?)
                              (filter (lambda (n) (not (string=? (vector-ref n 1) msg)))
                                      (or (ts-flash-msg ts) '()))))
  (tui-flash-settle! ts)
  (ts-dirty?-set! ts #t))

;; What a note is about in the accent colour, the rest in green; a failure in red.
(define (render-note text bad? max-w)
  (let* ((t (truncate-to-width text max-w "…"))
         (i (str-index-of t " · ")))
    (cond (bad? (theme-fg 'error t))
          (i (string-append (theme-fg 'accent (substring t 0 i)) " " (theme-fg 'success (substring t (+ i 4)))))
          (else (theme-fg 'success t)))))

(define (tui-clear-selection! ts)
  (ts-sel-anchor-set! ts #f)
  (ts-sel-focus-set! ts #f)
  (ts-sel-gran-set! ts 'char)
  (ts-sel-init-range-set! ts #f)
  (ts-sel-press?-set! ts #f)
  (ts-sel-dragged?-set! ts #f)
  (ts-sel-autoscroll-dir-set! ts 0))

(define (tui-append-item! ts item)
  (ts-items-set! ts (append (ts-items ts) (list item)))
  (ts-dirty?-set! ts #t))

(define (tui-rotate-spinner! ts)
  (receive (name iv frames lbl) (spinner-rotate (ts-cfg ts))
    (ts-sp-name-set! ts name)
    (ts-sp-interval-set! ts iv)
    (ts-sp-frames-set! ts frames)
    (ts-sp-frame-idx-set! ts 0)
    (ts-sp-next-ms-set! ts (+ (now-ms) iv))
    (ts-sp-label-set! ts lbl)))

;;; Word selection helper (iTerm2 joiner set from tui-alt-screen.js)
(define (word-sel-char? ch)
  (or (char-alphabetic? ch) (char-numeric? ch)
      (memv ch '(#\/ #\- #\+ #\\ #\~ #\_ #\.))))

(define (tui-word-selection ts row col)
  (let* ((cv (ts-content-vec ts))
         (line (if (and (>= row 0) (< row (vector-length cv)))
                   (strip-terminal-sequences (vector-ref cv row))
                   ""))
         (len (string-length line)))
    (if (= len 0)
        #f
        ;; Build list of (start-col end-col selectable?) per character
        (let* ((spans
                (let loop ((i 0) (c 0) (acc '()))
                  (if (>= i len)
                      (list->vector (reverse acc))
                      (receive (cp next) (utf8-decode-at line i)
                        (let ((cw (max 1 (char-wcwidth cp)))
                              (sel? (and (< cp 128) (word-sel-char? (integer->char cp)))))
                          (loop next (+ c cw) (cons (vector c (+ c cw) sel?) acc)))))))
               (ns (vector-length spans))
               (hit (let loop ((i 0))
                      (cond ((>= i ns) #f)
                            ((and (>= col (vector-ref (vector-ref spans i) 0))
                                  (< col (vector-ref (vector-ref spans i) 1)))
                             i)
                            (else (loop (+ i 1)))))))
          (if (not hit)
              #f
              (let* ((target-sel? (vector-ref (vector-ref spans hit) 2))
                     (l (let loop ((i hit))
                          (if (and (> i 0) (eq? (vector-ref (vector-ref spans (- i 1)) 2) target-sel?))
                              (loop (- i 1))
                              (vector-ref (vector-ref spans i) 0))))
                     (r (let loop ((i hit))
                          (if (and (< (+ i 1) ns) (eq? (vector-ref (vector-ref spans (+ i 1)) 2) target-sel?))
                              (loop (+ i 1))
                              (vector-ref (vector-ref spans i) 1)))))
                (cons (sel-pt row l #f) (sel-pt row r #t))))))))

(define (tui-line-selection ts row)
  (let* ((cv (ts-content-vec ts))
         (lw (if (and (>= row 0) (< row (vector-length cv)))
                 (visible-width (vector-ref cv row))
                 0)))
    (cons (sel-pt row 0 #f) (sel-pt row lw #t))))

;;; ---------------------------------------------------------------------------
;;; Agent loop actions inside TUI
;;; ---------------------------------------------------------------------------

;;; Rebuild what the screen showed from a stored transcript (-c, --resume, /resume).

;; A stored tool result is the output, then "[exit N]", then sometimes the meter line.
(define (tool-result->display body)
  (let* ((mi (str-index-of body "\n[harness] turn "))
         (b (if mi (substring body 0 mi) body))
         (ti (str-last-index-of b "\n[timed out"))
         (ei (or ti (str-last-index-of b "\n[exit ")))
         (code (and ei (not ti)
                    (let* ((rest (substring b (+ ei 7))) (cb (str-index-of rest "]")))
                      (and cb (string->number (substring rest 0 cb)))))))
    (values (if ei (substring b 0 ei) b)
            (or (and ti #t) (and code (not (= code 0))))
            (if ti 'timeout code))))

(define (transcript->display-items items shell-name)
  (let ((out '()) (tools (make-hash-table equal?)))
    (define (push! it) (set! out (cons it out)))
    (define (add-tool! id args)
      (let* ((a (if (string? args) (or (json-parse-safe args) '()) args))
             (cmd (and (pair? a) (json-alist-ref a "command" #f)))
             (to (and (pair? a) (json-alist-ref a "timeout_s" #f)))
             (it (make-tool-item id shell-name (if (string? cmd) cmd "") (if (number? to) to 120) 'pending "" #f #f)))
        (hash-table-set! tools id it)
        (push! it)))
    (define (set-result! id body)
      (let ((it (hash-table-ref/default tools id #f)))
        (when (and it (string? body))
          (receive (txt err? end) (tool-result->display body)
            (vector-set! it 5 (if err? 'error 'success))
            (vector-set! it 6 (display-safe-text txt))
            (vector-set! it 7 err?)
            (vector-set! it 10 end)))))
    (define (text-of content)
      (cond ((string? content) content)
            ((vector? content)
             (str-join (filter-map (lambda (b)
                                     (and (pair? b)
                                          (let ((t (json-alist-ref b "type" "")) (x (json-alist-ref b "text" #f)))
                                            (and (string? x) (member t '("text" "input_text" "output_text")) x))))
                                   (vector->list content))
                       "\n"))
            (else "")))
    (define (blocks content type) (if (vector? content)
                                      (filter (lambda (b) (and (pair? b) (equal? (json-alist-ref b "type" "") type))) (vector->list content))
                                      '()))
    (do ((i 0 (+ i 1))) ((= i (vector-length items)))
      (let ((it (vector-ref items i)))
        (when (pair? it)
          (let ((role (json-alist-ref it "role" #f)) (type (json-alist-ref it "type" #f)) (content (json-alist-ref it "content" #f)))
            (cond
              ((equal? type "function_call") (add-tool! (json-alist-ref it "call_id" "") (json-alist-ref it "arguments" "{}")))
              ((equal? type "function_call_output") (set-result! (json-alist-ref it "call_id" "") (json-alist-ref it "output" "")))
              ((equal? role "tool") (set-result! (json-alist-ref it "tool_call_id" "") content))
              ((equal? role "user")
               (for-each (lambda (b) (set-result! (json-alist-ref b "tool_use_id" "")
                                                  (let ((c (json-alist-ref b "content" ""))) (if (string? c) c (text-of c)))))
                         (blocks content "tool_result"))
               (let ((t (text-of content))) (when (> (string-length (str-trim t)) 0) (push! (vector 'user t #f)))))
              ((equal? role "assistant")
               (let ((t (text-of content))) (when (> (string-length (str-trim t)) 0) (push! (vector 'assistant t "" ""))))
               (for-each (lambda (b) (add-tool! (json-alist-ref b "id" "") (json-alist-ref b "input" '()))) (blocks content "tool_use"))
               (let ((tcs (json-alist-ref it "tool_calls" #f)))
                 (when (vector? tcs)
                   (for-each (lambda (tc)
                               (when (pair? tc)
                                 (let ((f (json-alist-ref tc "function" '())))
                                   (add-tool! (json-alist-ref tc "id" "") (if (pair? f) (json-alist-ref f "arguments" "{}") "{}")))))
                             (vector->list tcs))))))))))
    (reverse out)))

(define (tui-resume! ts dir)
  (let ((ss (handle-exceptions _ #f (session-load! (ts-cfg ts) dir #t))))
    (if (not ss)
        (tui-append-item! ts (vector 'notice "Could not open that session." #t))
        (begin
          (tui-cancel-active! ts)
          (ts-steer-queue-set! ts '())
          (ts-followup-queue-set! ts '())
          (ts-session-set! ts ss)
          (ts-items-set! ts (transcript->display-items (ss-items-vec ss) (ss-shell-name ss)))
          (tui-clear-selection! ts)
          (ts-follow-end?-set! ts #t)
          (ts-dirty?-set! ts #t)))))

(define (tui-open-resume-picker! ts)
  (tui-close-panels! ts)
  (let* ((now (now-epoch))
         (choices (map (lambda (e)
                         (let* ((m (cdr e)) (nm (meta-str m "name")))
                           (vector (car e)
                                   (if (> (string-length nm) 0) nm (meta-str m "id"))
                                   (string-append (age-string (- now (meta-int m "updated" now))) " · "
                                                  (number->string (meta-int m "turns" 0)) " turns · "
                                                  (shorten-home (meta-str m "cwd")))
                                   #f)))
                       (sessions-list))))
    (if (null? choices)
        (tui-append-item! ts (vector 'notice "No sessions yet." #f))
        (ts-picker-set! ts (picker-open "sessions" choices #f
                                        (lambda (val)
                                          (ts-picker-set! ts #f)
                                          (when val (tui-resume! ts val))
                                          (ts-dirty?-set! ts #t)))))))

(define (tui-ensure-session! ts)
  (or (ts-session ts)
      (let ((ss (session-create! (ts-cfg ts) #t)))
        (ts-session-set! ts ss)
        ss)))

(define (tui-any-panel-open? ts)
  (or (ts-picker ts) (ts-model-panel ts) (ts-thinking-panel ts) (ts-jobs-panel ts) (ts-settings ts)))

(define (tui-close-panels! ts)
  (when (ts-model-panel ts)
    (mp-dispose! (ts-model-panel ts))
    (ts-model-panel-set! ts #f))
  (ts-thinking-panel-set! ts #f)
  (ts-jobs-panel-set! ts #f)
  (ts-settings-set! ts #f)
  (ts-picker-set! ts #f))

(define (tui-has-queued? ts)
  (or (pair? (ts-steer-queue ts)) (pair? (ts-followup-queue ts))))

;; Pull queued messages back into the editor for editing (Up in empty editor / Alt+Up / Esc).
(define (tui-dequeue-to-editor! ts)
  (when (tui-has-queued? ts)
    (let* ((ed (ts-editor ts))
           (all (append (ts-steer-queue ts) (ts-followup-queue ts)))
           (joined (str-join all "\n"))
           (cur (ed-text ed))
           (combined (if (> (string-length (str-trim cur)) 0)
                         (string-append joined "\n" cur)
                         joined)))
      (ts-steer-queue-set! ts '())
      (ts-followup-queue-set! ts '())
      (ed-text-set! ed combined)
      (ed-cursor-set! ed (string-length combined))
      (ts-dirty?-set! ts #t))))

;;; ---------------------------------------------------------------------------
;;; The run in progress: how long, how many tokens, how fast
;;; ---------------------------------------------------------------------------

;; A run lasts from your message until the model stops calling its tool. Tokens are
;; summed over every call of the run. Speed is output tokens over the time spent
;; streaming; while a call still streams it is estimated at four characters a token.
(define (tui-run-begin! ts)
  (unless (ts-run ts)
    (ts-run-set! ts (vector (now-ms) 0 0 0 0 #f))))

(define (tui-run-delta! ts text)
  (let ((r (ts-run ts)))
    (when r
      (unless (vector-ref r 5) (vector-set! r 5 (now-ms)))
      (vector-set! r 4 (+ (vector-ref r 4) (string-length text))))))

(define (tui-run-call-end! ts usage)
  (let ((r (ts-run ts)))
    (when r
      (when (vector-ref r 5)
        (vector-set! r 3 (+ (vector-ref r 3) (- (now-ms) (vector-ref r 5)))))
      (vector-set! r 5 #f)
      (vector-set! r 4 0)
      (when usage
        (vector-set! r 1 (+ (vector-ref r 1) (vector-ref usage 0)))
        (vector-set! r 2 (+ (vector-ref r 2) (vector-ref usage 2)))))))

(define (tok-per-second tokens ms)
  (and (> tokens 0) (>= ms 250) (/ tokens (/ ms 1000.0))))

;; For the working row: 12s · ↑14.2K ↓40 · ~85 tok/s
(define (tui-run-live-text ts now)
  (let ((r (ts-run ts)))
    (if (not r)
        (fmt-duration (quotient (max 0 (- now (ts-turn-start-ms ts))) 1000))
        (let* ((live? (and (vector-ref r 5) #t))
               (ms (+ (vector-ref r 3) (if live? (- now (vector-ref r 5)) 0)))
               (tps (tok-per-second (+ (vector-ref r 2) (/ (vector-ref r 4) 4.0)) ms)))
          (string-append
           (run-metrics-text (quotient (max 0 (- now (vector-ref r 0))) 1000) (vector-ref r 1) (vector-ref r 2) #f)
           (if tps
               (string-append " · " (if live? "~" "") (number->string (inexact->exact (round tps))) " tok/s")
               ""))))))

(define (tui-run-end! ts interrupted?)
  (let ((r (ts-run ts)))
    (when r
      (tui-run-call-end! ts #f)
      (ts-run-set! ts #f)
      (tui-append-item! ts (vector 'metrics
                                   (quotient (+ 500 (max 0 (- (now-ms) (vector-ref r 0)))) 1000)
                                   (vector-ref r 1) (vector-ref r 2)
                                   (tok-per-second (vector-ref r 2) (vector-ref r 3))
                                   interrupted?)))))

;;; ---------------------------------------------------------------------------
;;; Shell mode: the prompt as your own shell
;;; ---------------------------------------------------------------------------

;; "!" at the very start of the prompt is not text, it is a mode: the line is a command
;; for your shell, and the model gets the command and its output with your next message.
;; A second "!" keeps both from the model. A blank after the mark says nothing and is
;; not kept, so "! ls" and "!ls" are the same line. Typing, pasting and recalling
;; history all pass through here, so they agree.
(define (tui-absorb-shell-prefix! ts)
  (let ((ed (ts-editor ts)))
    (unless (ts-login-session ts)
      (let loop ()
        (let ((t (ed-text ed)) (mode (ts-shell-mode ts)))
          (when (> (string-length t) 0)
            (let ((c (string-ref t 0)))
              (when (or (and (char=? c #\!) (not (eq? mode 'private)))
                        (and mode (or (char=? c #\space) (char=? c #\tab))))
                (when (char=? c #\!)
                  (ts-shell-mode-set! ts (if mode 'private 'shared)))
                (ed-text-set! ed (substring t 1))
                (ed-cursor-set! ed (max 0 (- (ed-cursor ed) 1)))
                (loop)))))))))

;; Backspace at the start of a shell prompt takes the mark back: !! -> ! -> a message.
(define (tui-shell-mode-step-out! ts)
  (ts-shell-mode-set! ts (if (eq? (ts-shell-mode ts) 'private) 'shared #f))
  (ts-dirty?-set! ts #t))

;; History keeps a command with its mark, so an old command comes back as a command and
;; a draft comes back as the draft it was.
(define (tui-history! ts step!)
  (let ((ed (ts-editor ts)) (mode (ts-shell-mode ts)))
    (when mode
      (ed-text-set! ed (string-append (if (eq? mode 'private) "!!" "!") (ed-text ed)))
      (ts-shell-mode-set! ts #f))
    (step! ed)
    (tui-absorb-shell-prefix! ts)
    (ts-dirty?-set! ts #t)))

;;; ---------------------------------------------------------------------------
;;; Commands: one table, for completion, for /help and for the dispatcher's names
;;; ---------------------------------------------------------------------------

(define *slash-commands*
  '(("/models"     "[filter]"   "choose a model")
    ("/thinking"   "[level]"    "how hard it thinks")
    ("/login"      "[provider]" "sign in")
    ("/logout"     "[provider]" "sign out")
    ("/resume"     "[id]"       "open another session")
    ("/name"       "[text]"     "name this session")
    ("/clear"      ""           "start a new session")
    ("/jobs"       ""           "what runs in the background")
    ("/settings"   ""           "what config.sexp holds")
    ("/transcript" ""           "where the model's memory is, and the meter")
    ("/spinner"    "[name]"     "the working spinner")
    ("/label"      "[text]"     "and its label")
    ("/kb"         "[...]"      "facts and rules")
    ("/help"       ""           "keys and commands")
    ("/quit"       ""           "leave")))

;; The commands the prompt could still become: its text is "/" and the start of a name.
(define (tui-completions ts)
  (let ((t (ed-text (ts-editor ts))) (c (ts-comp ts)))
    (if (and (not (ts-shell-mode ts)) (not (ts-login-session ts))
             (> (string-length t) 0) (char=? (string-ref t 0) #\/)
             (not (str-index-of t " ")) (not (str-index-of t "\n"))
             (not (and c (string=? (car c) t) (< (cdr c) 0))))
        (filter (lambda (e) (str-prefix? t (car e))) *slash-commands*)
        '())))

(define (tui-completion-index ts matches)
  (let ((c (ts-comp ts)) (t (ed-text (ts-editor ts))))
    (if (and c (string=? (car c) t) (pair? matches))
        (max 0 (min (cdr c) (- (length matches) 1)))
        0)))

(define (tui-completion-move! ts matches delta)
  (ts-comp-set! ts (cons (ed-text (ts-editor ts))
                         (modulo (+ (tui-completion-index ts matches) delta) (length matches))))
  (ts-dirty?-set! ts #t))

(define (render-completion-rows matches idx width max-rows)
  (let* ((n (length matches))
         (vis (max 1 (min n max-rows)))
         (start (max 0 (min (- idx (quotient vis 2)) (- n vis))))
         (label (lambda (e) (if (string=? (cadr e) "") (car e) (string-append (car e) " " (cadr e)))))
         (name-w (apply max (map (lambda (e) (string-length (label e))) matches))))
    (let loop ((es (take (drop matches start) vis)) (i start) (acc '()))
      (if (null? es)
          (reverse acc)
          (let* ((e (car es))
                 (sel? (= i idx))
                 (pad (make-string (max 0 (- name-w (string-length (label e)))) #\space)))
            (loop (cdr es) (+ i 1)
                  (cons (truncate-to-width
                         (string-append " " (if sel? (theme-fg 'accent "›") " ")
                                        (make-string (- (gutter-width) 2) #\space)
                                        (theme-fg (if sel? 'accent 'text) (car e))
                                        (if (string=? (cadr e) "") "" (theme-fg 'dim (string-append " " (cadr e))))
                                        pad "   " (theme-fg 'dim (caddr e)))
                         width "…")
                        acc)))))))

;;; ---------------------------------------------------------------------------
;;; Background jobs, as far as the screen is concerned
;;; ---------------------------------------------------------------------------

(define (tui-jobs-session ts)
  (and (ts-session ts) (ss-dir (ts-session ts))))

;; A command may have started a job as its last act, and after it the interface may sit
;; still with nothing to wake it: look when a command ends, not a second later.
(define (tui-jobs-look-now! ts)
  (ts-jobs-set! ts (cons 0 (cdr (ts-jobs ts)))))

;; Once a second: how many of this session's jobs run, and a row for each that ended.
(define (tui-jobs-tick! ts now)
  (let ((session (tui-jobs-session ts)))
    (when (and session (>= (- now (car (ts-jobs ts))) 1000))
      (let ((st (handle-exceptions _ (cons 0 '()) (jobs-status session 'screen))))
        (unless (= (car st) (cdr (ts-jobs ts))) (ts-dirty?-set! ts #t))
        (ts-jobs-set! ts (cons now (car st)))
        (for-each
         (lambda (j)
           (tui-append-item! ts (vector 'notice
                                        (string-append "job " (number->string (job-id j)) " · " (job-state-string j)
                                                       " · `" (one-line-summary (job-command j) 60) "`")
                                        (not (eqv? (job-rc j) 0)))))
         (cdr st))))))

;;; ---------------------------------------------------------------------------
;;; The jobs panel: the session's jobs, and the end of the picked one's log
;;; ---------------------------------------------------------------------------

(define (tui-jobs-list ts)
  (handle-exceptions _ '() (jobs-list (tui-jobs-session ts))))

(define (tui-open-jobs-panel! ts)
  (let ((js (tui-jobs-list ts)))
    (tui-close-panels! ts)
    (if (null? js)
        (tui-append-item! ts (vector 'notice "No jobs." #f))
        (ts-jobs-panel-set! ts (vector (- (length js) 1) #f)))
    (ts-dirty?-set! ts #t)))

(define (jp-render ts width max-height)
  (let* ((jp (ts-jobs-panel ts))
         (js (tui-jobs-list ts))
         (n (length js))
         (idx (max 0 (min (vector-ref jp 0) (- n 1))))
         (now (now-epoch))
         (dim (lambda (s) (theme-fg 'dim s)))
         (max-list (max 1 (min 6 n)))
         (start (max 0 (min (- idx (quotient max-list 2)) (- n max-list))))
         (rows
          (let loop ((xs (take (drop js start) (min max-list (- n start)))) (i start) (acc '()))
            (if (null? xs)
                (reverse acc)
                (let* ((j (car xs))
                       (st (job-state j))
                       (state (theme-fg (cond ((eq? st 'running) 'teal)
                                              ((eqv? (job-rc j) 0) 'dim)
                                              (else 'error))
                                        (job-state-string j))))
                  (loop (cdr xs) (+ i 1)
                        (cons (truncate-to-width
                               (string-append " " (if (= i idx) (theme-fg 'accent "›") " ") " "
                                              (theme-fg 'strong (number->string (job-id j))) "  " state "  "
                                              (theme-fg 'muted (age-string (job-seconds j now))) "  "
                                              (one-line-summary (job-command j) (max 8 (- width 30))))
                               width "…")
                              acc))))))
         (sel (and (> n 0) (list-ref js idx)))
         (log-n (if (vector-ref jp 1) (max 6 (- max-height (+ (length rows) 7))) 6))
         (text (and sel (file-tail (job-path (job-id sel) "log") 16384)))
         (lines (if text
                    (let ((ls (str-split-lines (drop-trailing-blank (display-safe-text text)))))
                      (if (equal? ls '("")) '() ls))
                    '()))
         (shown (if (> (length lines) log-n) (drop lines (- (length lines) log-n)) lines))
         (rail (string-append " " (dim "│") " ")))
    (append
     (list "" (string-append "   " (dim "Jobs")) "")
     rows
     (list "")
     (if (null? shown)
         (list (string-append rail (dim "(nothing printed yet)")))
         (map (lambda (l) (truncate-to-width (string-append rail (theme-fg 'tool-out (close-sgr l))) width "…")) shown))
     (list "" (truncate-to-width
               (string-append "   " (dim "↑↓ move · enter more of the log · k kill · esc back"))
               width "…")))))

(define (tui-handle-jobs-panel-key! ts key)
  (let* ((jp (ts-jobs-panel ts))
         (js (tui-jobs-list ts))
         (n (length js))
         (idx (max 0 (min (vector-ref jp 0) (- n 1)))))
    (cond
      ((or (eq? key 'esc) (eq? key 'ctrl-c) (= n 0))
       (ts-jobs-panel-set! ts #f))
      ((eq? key 'up) (vector-set! jp 0 (max 0 (- idx 1))))
      ((eq? key 'down) (vector-set! jp 0 (min (- n 1) (+ idx 1))))
      ((eq? key 'enter) (vector-set! jp 1 (not (vector-ref jp 1))))
      ((equal? key "k")
       (let ((j (list-ref js idx)))
         (when (and (eq? (job-state j) 'running) (job-pid j))
           (proc-kill-group! (job-pid j) SIGTERM)))))
    (ts-dirty?-set! ts #t)))

;;; ---------------------------------------------------------------------------
;;; A long paste is one row in the prompt
;;; ---------------------------------------------------------------------------

;; Ten lines or a thousand characters pasted at once become a note that stands for
;; them. The prompt and the transcript show the note; the model gets the text.
(define (tui-fold-paste! ts text)
  (let ((lines (length (str-split-lines text))))
    (if (or (ts-shell-mode ts) (ts-login-session ts)
            (and (< lines 10) (< (string-length text) 1000)))
        text
        (let* ((seen (ts-pastes ts))
               (note (string-append "[pasted #" (number->string (+ 1 (length seen))) " · "
                                    (number->string lines) (if (= lines 1) " line]" " lines]"))))
          (ts-pastes-set! ts (cons (cons note text) (if (> (length seen) 63) (take seen 63) seen)))
          note))))

(define (tui-unfold-pastes ts text)
  (let loop ((ps (ts-pastes ts)) (t text))
    (if (null? ps)
        t
        (loop (cdr ps) (str-replace-all t (caar ps) (cdar ps))))))

;;; ---------------------------------------------------------------------------
;;; Settings: what config.sexp holds, one row each
;;; ---------------------------------------------------------------------------

(define *timeout-steps* '(30 60 120 300 600 1800 3600))

;; Each row: #(label value-thunk act!). act! gets ts and a direction (-1, 0 for Enter, 1).
(define (settings-rows)
  (let ((toggle (lambda (label key get set!)
                  (vector label
                          (lambda (cfg) (if (get cfg) "on" "off"))
                          (lambda (ts dir)
                            (let ((cfg (ts-cfg ts)))
                              (set! cfg (not (get cfg)))
                              (handle-exceptions _ #f (save-user-setting! key (get cfg)))))))))
    (list
     (vector "style"
             (lambda (cfg) (symbol->string *style*))
             (lambda (ts dir)
               (set-style! (if (eq? *style* 'tags) 'rail 'tags))
               (ts-prev-screen-set! ts #f)
               (handle-exceptions _ #f (save-user-setting! "style" (symbol->string *style*)))))
     (vector "model"
             (lambda (cfg) (let ((mp (cfg-display-model-provider cfg))) (string-append (car mp) " · " (cdr mp))))
             (lambda (ts dir) (tui-open-models-panel! ts "")))
     (vector "thinking"
             (lambda (cfg) (or (cfg-thinking cfg) "off"))
             (lambda (ts dir) (tui-open-thinking-panel! ts)))
     (vector "spinner"
             (lambda (cfg) (or (cfg-spinner cfg) "random"))
             (lambda (ts dir) (tui-open-spinner-picker! ts)))
     (vector "label"
             (lambda (cfg) (or (cfg-spinner-label cfg) "random"))
             (lambda (ts dir) (tui-open-label-picker! ts)))
     (toggle "labels of the bolder kind" "nsfw" cfg-nsfw cfg-nsfw-set!)
     (toggle "copy what the mouse selects" "copyOnSelect" cfg-copy-on-select cfg-copy-on-select-set!)
     (toggle "the terminal's own cursor" "showHardwareCursor" cfg-show-hardware-cursor cfg-show-hardware-cursor-set!)
     (vector "a command may run for"
             (lambda (cfg) (fmt-duration (cfg-default-timeout-s cfg)))
             (lambda (ts dir)
               (let* ((cfg (ts-cfg ts))
                      (cur (cfg-default-timeout-s cfg))
                      (n (length *timeout-steps*))
                      (at (let loop ((xs *timeout-steps*) (i 0))
                            (cond ((null? xs) 2) ((>= (car xs) cur) i) (else (loop (cdr xs) (+ i 1))))))
                      (next (list-ref *timeout-steps* (modulo (+ at (if (< dir 0) -1 1)) n))))
                 (cfg-default-timeout-s-set! cfg next)
                 (handle-exceptions _ #f (save-user-setting! "defaultTimeoutS" next)))))
     (vector "commands are"
             (lambda (cfg) (vector-ref #("counted" "shown" "shown with their output") *detail*))
             (lambda (ts dir)
               (tui-set-detail! ts (+ *detail* (if (< dir 0) -1 1)))
               (handle-exceptions _ #f (save-user-setting! "detail" (list-ref *detail-names* *detail*)))))
     (vector "thoughts are"
             (lambda (cfg) (if *show-thoughts?* "shown" "folded"))
             (lambda (ts dir)
               (tui-set-show-thoughts! ts (not *show-thoughts?*))
               (handle-exceptions _ #f (save-user-setting! "showThoughts" *show-thoughts?*))))
     (vector "a diff is drawn by"
             (lambda (cfg) (cond ((not (difft-available?)) "jj or git (difft is not on PATH)")
                                 (*diff-by-difft?* "difftastic")
                                 (else "jj or git")))
             (lambda (ts dir)
               (when (difft-available?)
                 (set! *diff-by-difft?* (not *diff-by-difft?*))
                 (handle-exceptions _ #f (save-user-setting! "diff" (if *diff-by-difft?* "difftastic" "own"))))))
     (vector "text is"
             (lambda (cfg) (if *measure*
                               (string-append "at most " (number->string *measure*) " columns wide")
                               "as wide as the terminal"))
             (lambda (ts dir)
               (let* ((steps '(#f 80 100 120))
                      (at (let loop ((xs steps) (i 0))
                            (cond ((null? xs) 0) ((eqv? (car xs) *measure*) i) (else (loop (cdr xs) (+ i 1))))))
                      (next (list-ref steps (modulo (+ at (if (< dir 0) -1 1)) (length steps)))))
                 (set! *measure* next)
                 (ts-prev-screen-set! ts #f)
                 (handle-exceptions _ #f (save-user-setting! "width" (or next 0)))))))))

(define (tui-open-settings! ts)
  (tui-close-panels! ts)
  (ts-settings-set! ts 0)
  (ts-dirty?-set! ts #t))

(define (settings-render ts width)
  (let* ((rows (settings-rows))
         (idx (max 0 (min (ts-settings ts) (- (length rows) 1))))
         (dim (lambda (s) (theme-fg 'dim s)))
         (label-w (apply max (map (lambda (r) (string-length (vector-ref r 0))) rows))))
    (map (lambda (l) (truncate-to-width l width "…"))
         (append
          (list "" (string-append "   " (dim "Settings")) "")
          (let loop ((rs rows) (i 0) (acc '()))
            (if (null? rs)
                (reverse acc)
                (let* ((r (car rs)) (sel? (= i idx)) (label (vector-ref r 0)))
                  (loop (cdr rs) (+ i 1)
                        (cons (string-append " " (if sel? (theme-fg 'accent "›") " ") " "
                                             (theme-fg (if sel? 'accent 'text) label)
                                             (make-string (+ 3 (- label-w (string-length label))) #\space)
                                             (theme-fg 'muted ((vector-ref r 1) (ts-cfg ts))))
                              acc)))))
          (list "" (string-append "   " (dim "↑↓ move · enter or ←→ change · esc back · kept in config.sexp")))))))

(define (tui-handle-settings-key! ts key)
  (let* ((rows (settings-rows))
         (n (length rows))
         (idx (max 0 (min (ts-settings ts) (- n 1))))
         (act! (vector-ref (list-ref rows idx) 2)))
    (cond
      ((or (eq? key 'esc) (eq? key 'ctrl-c)) (ts-settings-set! ts #f))
      ((eq? key 'up) (ts-settings-set! ts (modulo (- idx 1) n)))
      ((eq? key 'down) (ts-settings-set! ts (modulo (+ idx 1) n)))
      ((eq? key 'left) (act! ts -1))
      ((or (eq? key 'right) (eq? key 'enter) (equal? key " ")) (act! ts (if (eq? key 'enter) 0 1))))
    (ts-dirty?-set! ts #t)))

;;; ---------------------------------------------------------------------------
;;; A secret a command asked for (secret.scm is the command's side)
;;; ---------------------------------------------------------------------------

;; What a command printed, as the screen shows it: safe to draw, and without the
;; session's secrets.
(define (tui-shown-output ts sj)
  (let ((ss (ts-session ts)) (raw (shell-job-output-string sj)))
    (display-safe-text (if ss (secrets-redact raw (secrets-read (ss-dir ss))) raw))))

(define *asks-scanned-ms* 0)

(define (tui-secret-answer! req-path answer)
  (handle-exceptions _ #f (delete-file req-path))
  (handle-exceptions _ #f
    (write-file-atomic! (string-append (substring req-path 0 (- (string-length req-path) 4)) ".done")
                        (string-append answer "\n") #o600)))

;; A running command of this session may be waiting for a secret: look four times a
;; second. When the command is gone, so is the question.
(define (tui-asks-tick! ts now)
  (let ((ss (ts-session ts)) (sc (ts-secret ts)))
    (cond
      ((and sc (not (ts-tool-job ts)))
       (tui-secret-answer! (vector-ref sc 2) "refused")
       (ts-secret-set! ts #f)
       (ts-dirty?-set! ts #t))
      ((and ss (not sc) (ts-tool-job ts) (>= (- now *asks-scanned-ms*) 250))
       (set! *asks-scanned-ms* now)
       (let* ((dir (asks-dir (ss-dir ss)))
              (reqs (if (directory-exists? dir)
                        (filter (lambda (f) (str-suffix? ".req" f)) (handle-exceptions _ '() (directory dir)))
                        '())))
         (when (pair? reqs)
           (let* ((path (make-pathname dir (car reqs)))
                  (lines (str-split-lines (or (handle-exceptions _ #f (read-file-string path)) "")))
                  (name (if (pair? lines) (str-trim (car lines)) ""))
                  (why (if (and (pair? lines) (pair? (cdr lines)))
                           (one-line-summary (display-safe-text (cadr lines)) 160)
                           "")))
             (if (secret-allowed-name? name)
                 (begin (ts-secret-set! ts (vector name why path ""))
                        (ts-dirty?-set! ts #t))
                 (tui-secret-answer! path "refused")))))))))

(define (secret-render ts width)
  (let* ((sc (ts-secret ts))
         (dim (lambda (s) (theme-fg 'dim s)))
         (typed (vector-ref sc 3))
         (dots (let loop ((i 0) (n 0))
                 (if (>= i (string-length typed))
                     (str-repeat "•" n)
                     (receive (_ next) (utf8-decode-at typed i) (loop next (+ n 1)))))))
    (map (lambda (l) (truncate-to-width l width "…"))
         (append
          (list ""
                (string-append "   " (dim "Secret · ") (theme-fg 'strong (vector-ref sc 0))))
          (if (string=? (vector-ref sc 1) "") '() (list (string-append "   " (theme-fg 'muted (vector-ref sc 1)))))
          (list (string-append "   " (dim "A command asked for it. The model gets the name, never what you type."))
                ""
                (string-append " " (theme-fg 'change "┃") " " dots "\x1b[7m \x1b[27m")
                ""
                (string-append "   " (dim "enter store · esc refuse")))))))

(define (tui-handle-secret-key! ts key)
  (let* ((sc (ts-secret ts))
         (typed (vector-ref sc 3)))
    (cond
      ((or (eq? key 'esc) (eq? key 'ctrl-c))
       (tui-secret-answer! (vector-ref sc 2) "refused")
       (ts-secret-set! ts #f))
      ((eq? key 'enter)
       (when (> (string-length typed) 0)
         (tui-secret-answer! (vector-ref sc 2)
                             (if (secret-store! (ss-dir (ts-session ts)) (vector-ref sc 0) typed) "ok" "refused"))
         (ts-secret-set! ts #f)))
      ((eq? key 'backspace)
       (when (> (string-length typed) 0)
         (vector-set! sc 3 (substring typed 0 (utf8-prev-index typed (string-length typed))))))
      ((eq? key 'ctrl-u) (vector-set! sc 3 ""))
      ((string? key) (vector-set! sc 3 (string-append typed key))))
    (ts-dirty?-set! ts #t)))

;;; ---------------------------------------------------------------------------
;;; Images in the prompt
;;; ---------------------------------------------------------------------------

;; An image stands in the prompt as a marker, [Image #1], with a row above the prompt
;; that says what it is. It goes with the message if its marker is still in the text
;; when the message is sent.
(define (tui-attach-image! ts path)
  (let ((size (handle-exceptions _ #f (file-size path)))
        (media (image-media-type path)))
    (cond
      ((not (and size media))
       (tui-flash! ts "not an image" 1400))
      ((> size *image-max-bytes*)
       (tui-append-item! ts (vector 'notice
                                    (string-append "`" (pathname-strip-directory path) "` is " (fmt-bytes size)
                                                   "; an image may be 5 MB at most.")
                                    #t)))
      (else
       (let* ((n (+ 1 (car (ts-images ts))))
              (marker (string-append "[Image #" (number->string n) "]"))
              (dims (image-dimensions (or (file-head path 65536) "")))
              (label (string-append (pathname-strip-directory path) " · " (fmt-bytes size)
                                    (if dims
                                        (string-append " · " (number->string (car dims)) "×" (number->string (cdr dims)))
                                        ""))))
         (ts-images-set! ts (cons n (cons (vector marker path label media) (cdr (ts-images ts)))))
         (editor-insert! (ts-editor ts) marker)
         (ts-dirty?-set! ts #t))))))

(define (render-image-rows ts width)
  (let ((text (ed-text (ts-editor ts))))
    (filter-map (lambda (im)
                  (and (str-contains? text (vector-ref im 0))
                       (truncate-to-width
                        (string-append (gutter-pad) (theme-fg 'accent "▣") " " (theme-fg 'muted (vector-ref im 0))
                                       " " (theme-fg 'dim (vector-ref im 2)))
                        width "…")))
                (reverse (cdr (ts-images ts))))))

;; Ctrl+V: the image on the clipboard, if there is one, becomes a file and is attached.
(define (tui-paste-clipboard-image! ts)
  (let* ((wl (get-environment-variable "WAYLAND_DISPLAY"))
         (tool (cond ((and wl (> (string-length wl) 0) (find-in-path "wl-paste")) "wl-paste --type image/png")
                     ((find-in-path "xclip") "xclip -selection clipboard -t image/png -o")
                     (else #f)))
         (dir (make-pathname (if (ts-session ts) (ss-dir (ts-session ts)) (collar-state-dir)) "images"))
         (path (make-pathname dir (string-append "clipboard-" (number->string (now-ms)) ".png"))))
    (cond
      ((not tool)
       (tui-flash! ts "no wl-paste or xclip to read the clipboard with" 2000))
      ((not (mkdir-p-mode! dir #o700))
       (tui-flash! ts "nowhere to keep the image" 1600))
      (else
       (let ((sj (shell-job-start! "clipboard" "sh" (string-append tool " > \"$COLLAR_CLIPBOARD_FILE\" 2>/dev/null") 3
                                   `(("COLLAR_CLIPBOARD_FILE" . ,path)))))
         (let wait () (unless (shell-job-pump! sj) (sleep-ms 15) (wait)))
         (if (and (eqv? (sj-exit-code sj) 0)
                  (> (or (handle-exceptions _ 0 (file-size path)) 0) 0))
             (tui-attach-image! ts path)
             (begin
               (handle-exceptions _ #f (delete-file path))
               (tui-flash! ts "no image on the clipboard" 1400))))))))

;; The images whose markers are in this message, read and encoded. They stop pending.
(define (tui-take-images! ts ss text)
  (let* ((pending (cdr (ts-images ts)))
         (mine (filter (lambda (im) (str-contains? text (vector-ref im 0))) pending)))
    (ts-images-set! ts (cons (car (ts-images ts)) (filter (lambda (im) (not (memq im mine))) pending)))
    (cond
      ((null? mine) '())
      ((eq? (ss-proto ss) 'claude-code)
       (tui-append-item! ts (vector 'notice "Images do not travel through the claude-code relay; the message went without them." #t))
       '())
      (else
       (filter-map (lambda (im)
                     (let ((bytes (handle-exceptions _ #f (read-file-string (vector-ref im 1)))))
                       (if bytes
                           (cons (vector-ref im 3) (base64-encode bytes))
                           (begin
                             (tui-append-item! ts (vector 'notice (string-append "Could not read `" (vector-ref im 1) "`.") #t))
                             #f))))
                   (reverse mine))))))

;; Your message: shown as you see it, sent with its pastes in full and its images.
;; The transcript is a file, and you may edit it as the model may: with !, or from
;; another terminal. What is on disk when you next say something is what collar goes on
;; with. An edit that is not a transcript is put back, and you are told.
(define (tui-take-up-edit! ts ss)
  (let ((st (handle-exceptions _ #f (session-check-transcript-edit! ss))))
    (cond ((eq? st 'adopted) (tui-flash! ts "transcript · your edit is taken up" 2200))
          ((string? st) (tui-append-item! ts (vector 'notice st #t))))))

;; A provider has refused the conversation as too long: it is kept as a file, starts over
;; from a pointer to that file, and you are told. -> #f when it cannot start over
(define (tui-start-over-and-say! ts ss)
  (let ((record (session-start-over! ss)))
    (and record
         (begin
           (tui-append-item! ts (vector 'notice
                                        (string-append "The context was full. The conversation so far is kept in `"
                                                       (pathname-strip-directory record)
                                                       "`, beside the transcript, and the model goes on from a pointer to it.")
                                        #f))
           #t))))

(define (tui-send-user! ts ss text)
  (tui-take-up-edit! ts ss)
  (tui-append-item! ts (vector 'user text #f))
  (session-append-user! ss (tui-unfold-pastes ts text) #t (tui-take-images! ts ss text)))

;;; ---------------------------------------------------------------------------
;;; The prompt in your editor
;;; ---------------------------------------------------------------------------

;; Another program gets the terminal: an editor, a pager. collar leaves the screen and
;; stops reading keys, and goes on with everything else, so a run continues behind it.
;; When the program ends the screen comes back and `k` gets its exit status.
(define (tui-take-terminal-back! ts)
  (tty-signals-ignore! #f)
  (tty-enter-raw!)
  (tty-set-alt-active! #t)
  (tty-write-all (string-append TERM-ENTER-ALT TERM-NO-AUTOWRAP TERM-BRACKET-ON
                                TERM-FOCUS-ON (tui-mouse-enable-seq)
                                "\x1b[2J\x1b[H" TERM-CURSOR-HIDE))
  (let ((sz (tty-size)))
    (ts-cols-set! ts (car sz))
    (ts-rows-set! ts (cdr sz)))
  (ts-prev-screen-set! ts #f)
  (ts-in-buf-set! ts "")
  (ts-away-set! ts #f)
  (ts-dirty?-set! ts #t))

(define (tui-lend-terminal! ts argv k)
  (tty-leave-raw!)
  (tty-signals-ignore! #t)
  (let ((pid (proc-spawn-fg argv)))
    (if pid
        (ts-away-set! ts (cons pid k))
        (begin (tui-take-terminal-back! ts)
               (k 127)))))

(define (tui-away-tick! ts)
  (let ((away (ts-away ts)))
    (when away
      (let ((status (proc-wait-nb (car away))))
        (when status
          (tui-take-terminal-back! ts)
          ((cdr away) status))))))

;; Ctrl+G: what is in the prompt goes to $VISUAL or $EDITOR, and what the editor leaves
;; comes back.
(define (tui-edit-prompt-externally! ts)
  (let* ((ed (ts-editor ts))
         (dir (collar-state-dir))
         (path (make-pathname dir (string-append "prompt-" (number->string (sys-getpid)) ".md"))))
    (if (not (and (mkdir-p-mode! dir #o700)
                  (handle-exceptions _ #f (begin (write-file-atomic! path (ed-text ed) #o600) #t))))
        (tui-append-item! ts (vector 'notice "Could not write the prompt to a file for the editor." #t))
        (tui-lend-terminal!
         ts
         (list "sh" "-c" "exec ${VISUAL:-${EDITOR:-vi}} \"$1\"" "collar" path)
         (lambda (rc)
           (let ((text (handle-exceptions _ #f (read-file-string path))))
             (handle-exceptions _ #f (delete-file path))
             (if (and (= rc 0) text)
                 (let ((t (drop-trailing-blank text)))
                   (ed-text-set! ed t)
                   (ed-cursor-set! ed (string-length t))
                   (tui-absorb-shell-prefix! ts))
                 (tui-append-item! ts (vector 'notice
                                              (string-append "The editor exited " (number->string rc)
                                                             "; the prompt is as it was.")
                                              #t)))))))))

;; What the pager is given: the command, then all it printed.
(define (pager-text item)
  (let ((out (vector-ref item 6)))
    (string-append "$ " (vector-ref item 3) "\n\n" out (if (str-suffix? "\n" out) "" "\n"))))

;; Alt+O: all that the last command printed, in $PAGER. Its row shows three lines of it.
(define (tui-page-last-command! ts)
  (let ((item (let loop ((xs (ts-items ts)) (last #f))
                (cond ((null? xs) last)
                      ((eq? (vector-ref (car xs) 0) 'tool) (loop (cdr xs) (car xs)))
                      (else (loop (cdr xs) last)))))
        (dir (collar-state-dir)))
    (if (not item)
        (tui-flash! ts "no command yet" 1400)
        (let ((path (make-pathname dir (string-append "output-" (number->string (sys-getpid)) ".txt"))))
          (if (not (and (mkdir-p-mode! dir #o700)
                        (handle-exceptions _ #f (begin (write-file-atomic! path (pager-text item) #o600) #t))))
              (tui-append-item! ts (vector 'notice "Could not write the output to a file for the pager." #t))
              (tui-lend-terminal!
               ts
               (list "sh" "-c" "export LESS=\"${LESS:--R}\"; exec ${PAGER:-less} \"$1\"" "collar" path)
               (lambda (rc) (handle-exceptions _ #f (delete-file path)))))))))

;; The newest command you ran with ! that starts with what is typed, for Tab.
(define (tui-shell-history-match ts typed)
  (let loop ((hs (ed-history (ts-editor ts))))
    (cond
      ((null? hs) #f)
      ((str-prefix? "!" (car hs))
       (let ((c (str-trim (substring (car hs) (if (str-prefix? "!!" (car hs)) 2 1)))))
         (if (and (str-prefix? typed c) (not (string=? typed c)))
             c
             (loop (cdr hs)))))
      (else (loop (cdr hs))))))

;;; ---------------------------------------------------------------------------
;;; What a command changed (changes.scm builds the commands; this runs them)
;;; ---------------------------------------------------------------------------

;; ts-snap: #(base job kind item ids). `base` is the id of the working copy before the
;; next command. `job` is the question being asked now: 'base and 'after take a
;; snapshot, 'names and 'diff ask what lies between two of them, for `item`.
(define *difft-path* 'unknown)

(define (difft-available?)
  (when (eq? *difft-path* 'unknown)
    (set! *difft-path* (find-in-path "difft")))
  (and *difft-path* #t))

(define (tui-changes-on? ts)
  (when (eq? (ts-vcs ts) 'unknown)
    (ts-vcs-set! ts (handle-exceptions _ #f (vcs-detect (current-directory))))
    (ts-snap-set! ts (vector #f #f #f #f #f)))
  (and (ts-vcs ts) #t))

(define (tui-snap-busy? ts)
  (and (ts-snap ts) (vector-ref (ts-snap ts) 1) #t))

(define (tui-snap-start! ts kind item command)
  (let ((sn (ts-snap ts)))
    (vector-set! sn 1 (shell-job-start! "changes" "sh" command 10 '()))
    (vector-set! sn 2 kind)
    (vector-set! sn 3 item)))

;; Forget the base, so the next command begins by taking one: you may have edited since.
(define (tui-changes-forget! ts abort?)
  (let ((sn (ts-snap ts)))
    (when sn
      (when (and abort? (vector-ref sn 1))
        (shell-job-abort! (vector-ref sn 1))
        (vector-set! sn 1 #f))
      (unless (vector-ref sn 1)
        (vector-set! sn 0 #f)))))

(define (tui-changes-off! ts why)
  (tui-changes-forget! ts #t)
  (ts-vcs-set! ts #f)
  (tui-append-item! ts (vector 'notice (string-append "Not showing what commands change: " why ".") #f)))

(define (tui-changes-tick! ts)
  (let ((sn (ts-snap ts)))
    (when (and sn (vector-ref sn 1) (shell-job-pump! (vector-ref sn 1)))
      (let* ((sj (vector-ref sn 1))
             (kind (vector-ref sn 2))
             (item (vector-ref sn 3))
             (out (shell-job-output-string sj))
             (ok? (and (eqv? (sj-exit-code sj) 0) (not (sj-timed-out? sj))))
             (id (str-trim out))
             (vcs (ts-vcs ts)))
        (vector-set! sn 1 #f)
        (cond
          ((and (memq kind '(base after)) (not (and ok? (vcs-id? id))))
           (tui-changes-off! ts (if (sj-timed-out? sj) "the snapshot took too long" "the snapshot failed")))
          ((eq? kind 'base)
           (vector-set! sn 0 id))
          ((eq? kind 'after)
           (let ((from (vector-ref sn 0)))
             (vector-set! sn 0 id)
             (when (and from (not (string=? from id)))
               (vector-set! sn 4 (cons from id))
               (tui-snap-start! ts 'names item (vcs-names-command vcs from id)))))
          ((not ok?) #f)                           ; a diff that failed is a diff not shown
          ((eq? kind 'names)
           (let ((names (map vcs-name-line
                             (filter (lambda (l) (> (string-length l) 0)) (map str-trim (str-split-lines out))))))
             (when (pair? names)
               (vector-set! item 11 (if (> (length names) 12)
                                        (append (take names 12)
                                                (list (cons "" (string-append "and " (number->string (- (length names) 12)) " more"))))
                                        names))
               (tui-snap-start! ts 'diff item
                                (vcs-diff-command vcs (car (vector-ref sn 4)) (cdr (vector-ref sn 4))
                                                  (and *diff-by-difft?* (difft-available?)))))))
          ((eq? kind 'diff)
           (vector-set! item 12 (diff-without-its-title (display-safe-text out) (vector-ref item 11)))))
        (ts-dirty?-set! ts #t)
        ;; a command that waited for the snapshot starts now
        (when (and (not (tui-snap-busy? ts)) (eq? (ts-phase ts) 'tool) (not (ts-tool-job ts)))
          (tui-start-next-tool! ts))))))

(define (tui-start-llm-turn! ts)
  (unless (ts-run ts) (tui-changes-forget! ts #f))
  (tui-run-begin! ts)
  (let ((ss (tui-ensure-session! ts)))
    ;; Refresh Codex OAuth token lazily if expired before sending
    (when (eq? (ss-proto ss) 'codex)
      (session-refresh-endpoint! ss (ts-cfg ts)))
    (tui-rotate-spinner! ts)
    (ts-turn-start-ms-set! ts (now-ms))
    (model-used! (ss-provider ss) (ss-model ss))
    ;; Add streaming assistant placeholder item
    (let* ((asst (vector 'assistant "" "" (ts-sp-label ts)))
           (sys-p (build-system-prompt (ss-shell-name ss) (ss-transcript-path ss) (ss-proto ss) #t))
           (req (prov-build-request (ss-proto ss) (ss-model ss) sys-p
                                    (ss-items-vec ss) (ss-shell-name ss)
                                    stream?: #t include-tool?: #t
                                    provider: (ss-provider ss)
                                    thinking: (ss-thinking ss))))
      (tui-append-item! ts asst)
      (let ((ps (handle-exceptions exn
                  (begin
                    (tui-append-item! ts (vector 'notice (string-append "Request error: " (format "~A" exn)) #t))
                    (ts-phase-set! ts 'idle)
                    #f)
                  (prov-start-stream!
                   (ss-proto ss) (ss-base-url ss) (ss-api-key ss) req (ss-dir ss)
                   extra-headers: (ss-extra-headers ss)
                   on-text: (lambda (d)
                              (tui-run-delta! ts d)
                              (vector-set! asst 1 (string-append (vector-ref asst 1) d))
                              (ts-dirty?-set! ts #t))
                   on-thinking: (lambda (d)
                                  (tui-run-delta! ts d)
                                  (vector-set! asst 2 (string-append (vector-ref asst 2) d))
                                  (ts-dirty?-set! ts #t))))))
        (when ps
          (ts-stream-set! ts ps)
          (ts-phase-set! ts 'streaming))))))

(define (tui-deliver-steering! ts)
  (let ((ss (tui-ensure-session! ts))
        (sq (ts-steer-queue ts)))
    (ts-steer-queue-set! ts '())
    (for-each (lambda (msg)
                (tui-send-user! ts ss msg))
              sq)
    (tui-start-llm-turn! ts)))

(define (tui-start-next-tool! ts)
  (let ((tcs (ts-pending-tcs ts))
        (ss (ts-session ts)))
    (cond
      ;; Steering arrived while running tools: skip remaining unexecuted tool calls cleanly
      ((pair? (ts-steer-queue ts))
       (when (pair? tcs)
         (for-each (lambda (tc)
                     (let* ((cid (vector-ref tc 0))
                            (args (vector-ref tc 2))
                            (cmd (or (json-alist-ref args "command" #f) ""))
                            (to (json-alist-ref args "timeout_s" (cfg-default-timeout-s (ts-cfg ts))))
                            (t-item (make-tool-item cid (ss-shell-name ss) cmd to 'error "[skipped due to user steering]" #t #f)))
                       (tui-append-item! ts t-item)
                       (ts-tool-results-set! ts (cons (cons cid "[skipped due to user steering]")
                                                      (ts-tool-results ts)))))
                   tcs)
         (ts-pending-tcs-set! ts '()))
       (let ((edit-st (session-check-transcript-edit! ss)))
         (when (eq? edit-st 'adopted)
           (tui-flash! ts "transcript · edited by the model" 1500))
         (when (string? edit-st)
           (tui-append-item! ts (vector 'notice edit-st #t)))
         (when (pair? (ts-tool-results ts))
           (session-append-tool-results! ss (reverse (ts-tool-results ts))
                                         (and (string? edit-st) edit-st))
           (ts-tool-results-set! ts '())))
       (ts-reverted-once?-set! ts #f)
       (tui-deliver-steering! ts))
      ((null? tcs)
       ;; All tool calls in turn finished: check transcript edit & dispatch next LLM turn
       (let ((edit-st (session-check-transcript-edit! ss)))
         (when (eq? edit-st 'adopted)
           (tui-flash! ts "transcript · edited by the model" 1500))
         (when (string? edit-st)
           (tui-append-item! ts (vector 'notice edit-st #t)))
         (session-append-tool-results! ss (reverse (ts-tool-results ts))
                                       (and (string? edit-st) edit-st))
         (ts-tool-results-set! ts '())
         (ts-reverted-once?-set! ts #f)
         (tui-start-llm-turn! ts)))
      ((and (tui-changes-on? ts) (tui-snap-busy? ts))
       (ts-phase-set! ts 'tool))
      ((and (tui-changes-on? ts) (not (vector-ref (ts-snap ts) 0)))
       (tui-snap-start! ts 'base #f (vcs-snapshot-command (ts-vcs ts)))
       (ts-phase-set! ts 'tool))
      (else
       (let* ((tc (car tcs))
              (cid (vector-ref tc 0))
              (args (vector-ref tc 2))
              (cmd (or (json-alist-ref args "command" #f) ""))
              (to (json-alist-ref args "timeout_s" (cfg-default-timeout-s (ts-cfg ts))))
              (sh (ss-shell-name ss))
              (t-item (make-tool-item cid sh cmd to 'pending "" #f)))
         (ts-pending-tcs-set! ts (cdr tcs))
         (ss-cmd-seq-set! ss (+ (ss-cmd-seq ss) 1))
         (tui-append-item! ts t-item)
         (let ((sj (shell-job-start! cid sh cmd to (session-child-env ss))))
           (ts-tool-job-set! ts (cons sj t-item))
           (ts-phase-set! ts 'tool)))))))

(define (tui-cancel-active! ts)
  (when (ts-stream ts)
    (prov-abort! (ts-stream ts))
    (ts-stream-set! ts #f))
  (when (ts-tool-job ts)
    (let ((sj (car (ts-tool-job ts)))
          (it (cdr (ts-tool-job ts))))
      (shell-job-abort! sj)
      (vector-set! it 5 'error)
      (vector-set! it 6 (tui-shown-output ts sj))
      (vector-set! it 7 #t)
      (vector-set! it 9 (- (now-ms) (sj-start-ms sj)))
      (vector-set! it 10 'cancelled))
    (ts-tool-job-set! ts #f))
  (when (ts-login-session ts)
    (login-abort! (ts-login-session ts))
    (ts-login-session-set! ts #f))
  (tui-changes-forget! ts #t)
  (ts-pending-tcs-set! ts '())
  (ts-tool-results-set! ts '())
  (ts-phase-set! ts 'idle)
  (tui-run-end! ts #t)
  (when (tui-has-queued? ts)
    (tui-dequeue-to-editor! ts)))

;;; ---------------------------------------------------------------------------
;;; Slash commands (/models, /thinking, /login, /logout, /spinner, /label, ...)
;;; ---------------------------------------------------------------------------

(define (tui-apply-model! ts prov id thinking save?)
  (let ((cfg (ts-cfg ts)))
    (cfg-provider-set! cfg prov)
    (cfg-model-set! cfg id)
    ;; Clear stale --base-url override when switching to a different provider
    (cfg-base-url-set! cfg #f)
    (when (valid-thinking-level? thinking)
      (cfg-thinking-set! cfg thinking))
    (when (ts-session ts)
      (session-refresh-endpoint! (ts-session ts) cfg))
    (when save?
      (handle-exceptions _ #f (save-user-defaults! prov id (cfg-thinking cfg))))
    (let ((lvl-str (if (and (string? (cfg-thinking cfg)) (not (string=? (cfg-thinking cfg) "off")))
                       (string-append " · " (cfg-thinking cfg))
                       "")))
      (tui-flash! ts
                  (if save?
                      (string-append "default · " prov "/" id lvl-str)
                      (string-append "model · " id lvl-str))
                  2000))))

;; alt-1 ... alt-9 -> 1 ... 9
(define (alt-digit key)
  (and (symbol? key)
       (let ((s (symbol->string key)))
         (and (= (string-length s) 5)
              (str-prefix? "alt-" s)
              (char-numeric? (string-ref s 4))
              (not (char=? (string-ref s 4) #\0))
              (- (char->integer (string-ref s 4)) 48)))))

;; Alt+1 to Alt+9: the favourite in that place, from anywhere.
(define (tui-use-favourite! ts n)
  (let* ((key (and (<= n (length *favourites*)) (list-ref *favourites* (- n 1))))
         (at (and key (str-index-of key "/"))))
    (if (not at)
        (tui-flash! ts (string-append "favourites · none in place " (number->string n)) 1600)
        (let ((prov (substring key 0 at))
              (id (substring key (+ at 1))))
          (when (ts-model-panel ts)
            (mp-dispose! (ts-model-panel ts))
            (ts-model-panel-set! ts #f))
          (tui-apply-model! ts prov id
                            (clamp-thinking-level (model-default-thinking-levels prov id)
                                                  (or (cfg-thinking (ts-cfg ts)) "off"))
                            #f)))))

(define (tui-apply-thinking! ts level save?)
  (let ((cfg (ts-cfg ts)))
    (cfg-thinking-set! cfg level)
    (when (ts-session ts)
      (ss-thinking-set! (ts-session ts) level))
    (when save?
      (handle-exceptions _ #f (save-user-defaults! #f #f level)))
    (tui-flash! ts (if save?
                       (string-append "default thinking · " level)
                       (string-append "thinking · " level))
                1600)))

(define (tui-cycle-thinking! ts)
  (let* ((cfg (ts-cfg ts))
         (ss (ts-session ts))
         (mp (if ss (cons (ss-model ss) (ss-provider ss)) (cfg-display-model-provider cfg)))
         (levels (model-default-thinking-levels (cdr mp) (car mp)))
         (cur (clamp-thinking-level levels (or (cfg-thinking cfg) "off")))
         (idx (let loop ((xs levels) (i 0))
                (cond ((null? xs) 0)
                      ((string=? (car xs) cur) i)
                      (else (loop (cdr xs) (+ i 1))))))
         (next (list-ref levels (modulo (+ idx 1) (length levels)))))
    (tui-apply-thinking! ts next #f)))

(define (tui-open-models-panel! ts #!optional (initial-query ""))
  (tui-close-panels! ts)
  (let* ((cfg (ts-cfg ts))
         (ss (ts-session ts))
         (cur-pair (if ss (cons (ss-model ss) (ss-provider ss)) (cfg-display-model-provider cfg)))
         (cur-model (car cur-pair))
         (cur-prov (cdr cur-pair))
         (saved (user-saved-defaults))
         (saved-prov (vector-ref saved 0))
         (saved-model (vector-ref saved 1))
         (saved-th (vector-ref saved 2))
         (raw-models (collect-available-models cfg cur-prov cur-model))
         ;; when each model was last used; the one in use counts as used now
         (used (cons (cons (model-key cur-prov cur-model) (now-epoch))
                     (handle-exceptions _ '() (models-used-read))))
         ;; Older than five minutes: ask every provider. Otherwise ask only those that
         ;; have no list yet, which is the provider you have just signed in to.
         (jobs (handle-exceptions _ '()
                 (if (catalog-stale?)
                     (begin (catalog-mark!) (catalog-start-refreshes! cfg))
                     (catalog-start-refreshes! cfg #t))))
         (mp (make-model-panel raw-models '() 0 (or initial-query "")
                               cur-prov cur-model saved-prov saved-model saved-th
                               (or (cfg-thinking cfg) "off") #f
                               jobs
                               (if (pair? jobs) "Refreshing model catalogs…" #f)
                               'dim
                               'custom used)))
    (mp-refilter! mp (make-model-entry cur-prov cur-model))
    (ts-model-panel-set! ts mp)
    (ts-dirty?-set! ts #t)))

;; Refetch the model lists: when forced (Alt+R), or when the cache is older than
;; five minutes and nothing is in flight. Never called unless the picker is open.
(define (tui-refresh-catalogs! ts force?)
  (let ((mp (ts-model-panel ts)))
    (when (and mp (or force? (and (null? (mp-catalog-jobs mp)) (catalog-stale?))))
      (for-each catalog-job-abort! (mp-catalog-jobs mp))
      (catalog-mark!)
      (let ((jobs (handle-exceptions _ '() (catalog-start-refreshes! (ts-cfg ts)))))
        (mp-catalog-jobs-set! mp jobs)
        (mp-status-text-set! mp (if (pair? jobs) "Refreshing model catalogs…" #f))
        (mp-status-color-set! mp 'dim)
        (ts-dirty?-set! ts #t)))))

(define (tui-open-thinking-panel! ts)
  (tui-close-panels! ts)
  (let* ((cfg (ts-cfg ts))
         (ss (ts-session ts))
         (mp (if ss (cons (ss-model ss) (ss-provider ss)) (cfg-display-model-provider cfg)))
         (levels (model-default-thinking-levels (cdr mp) (car mp)))
         (cur (clamp-thinking-level levels (or (cfg-thinking cfg) "off")))
         (saved (vector-ref (user-saved-defaults) 2))
         (idx (let loop ((xs levels) (i 0))
                (cond ((null? xs) 0)
                      ((string=? (car xs) cur) i)
                      (else (loop (cdr xs) (+ i 1)))))))
    (ts-thinking-panel-set! ts (make-thinking-panel levels idx cur saved))
    (ts-dirty?-set! ts #t)))

(define (tui-run-claude-login! ts)
  (let ((cbin (auth-find-bin "claude")))
    (if (not cbin)
        (tui-append-item! ts (vector 'notice "Cannot log in to `claude-code`: `claude` CLI not found on PATH." #t))
        (receive (ok? who detail) (claude-auth-status)
          (if ok?
              (begin
                (auth-save! "claude-code" `((type . "claude-cli") (account . ,(or who "claude.ai"))))
                (tui-append-item! ts (vector 'notice
                                             (string-append "Logged in to `claude-code` (" (or who "claude.ai") "). Open `/models` (`Alt+M`) to select a Claude model.")
                                             #f))
                (tui-flash! ts "logged in · claude-code"))
              ;; Suspend alt-screen & raw TTY cleanly, run `claude auth login` interactively, then restore TUI.
              (begin
                (tty-leave-raw!)
                (let ((rc (proc-run-fg (list cbin "auth" "login") (claude-subscription-env-unset))))
                  (tty-enter-raw!)
                  (tty-set-alt-active! #t)
                  (tty-write-all (string-append TERM-ENTER-ALT TERM-NO-AUTOWRAP TERM-BRACKET-ON
                                                TERM-FOCUS-ON (tui-mouse-enable-seq)
                                                "\x1b[2J\x1b[H" TERM-CURSOR-HIDE))
                  (ts-prev-screen-set! ts #f)
                  (ts-dirty?-set! ts #t)
                  (receive (ok2? who2 detail2) (claude-auth-status)
                    (if ok2?
                        (begin
                          (auth-save! "claude-code" `((type . "claude-cli") (account . ,(or who2 "claude.ai"))))
                          (tui-append-item! ts (vector 'notice
                                                       (string-append "Logged in to `claude-code` (" (or who2 "claude.ai") "). Open `/models` (`Alt+M`) to select a Claude model.")
                                                       #f))
                          (tui-flash! ts "logged in · claude-code"))
                        (tui-append-item! ts (vector 'notice
                                                     (string-append "`claude auth login` exited " (number->string rc)
                                                                    " (" detail2 ").")
                                                     #t)))))))))))

(define (tui-start-login! ts prov)
  (when (ts-login-session ts)
    (login-abort! (ts-login-session ts))
    (ts-login-session-set! ts #f))
  (cond
    ((string=? prov "claude-code")
     (tui-run-claude-login! ts))
    ((or (string=? prov "openrouter") (string=? prov "codex"))
     (let ((ls (handle-exceptions exn
                 (begin
                   (tui-append-item! ts (vector 'notice (string-append "Login failed to start: " (format "~A" exn)) #t))
                   #f)
                 (login-start-oauth! prov))))
       (when ls
         (ts-login-session-set! ts ls)
         (tui-append-item!
          ts
          (vector 'notice
                  (string-append
                   "**Login to `" prov "`**\n"
                   (if (>= (ls-listen-fd ls) 0)
                       (string-append "Listening on `" (ls-redirect-uri ls) "`. Open this URL in your browser:\n")
                       (string-append "Port busy for `" (ls-redirect-uri ls) "` — open this URL and paste the final redirect URL here:\n"))
                   "```text\n" (ls-auth-url ls) "\n```\n"
                   (if (string=? prov "openrouter")
                       "Waiting for OAuth callback… (or paste callback URL / `sk-or-...` API key, `Esc` to cancel)"
                       "Waiting for OAuth callback… (or paste callback URL / code, `Esc` to cancel)"))
                  #f))
         (tui-flash! ts (string-append "waiting for " prov " login…") 2500))))
    (else
     (tui-append-item! ts (vector 'notice
                                  (string-append "Unknown login provider: `" prov "` (supported: `openrouter`, `claude-code`, `codex`)")
                                  #t)))))

(define (tui-open-login-picker! ts)
  (tui-close-panels! ts)
  (let* ((logged (auth-logged-in-providers))
         (tag (lambda (p desc)
                (if (member p logged) (string-append "logged in · " desc) desc)))
         (choices (list (vector "openrouter"  "openrouter"  (tag "openrouter"  "OAuth PKCE or API key") #f)
                        (vector "claude-code" "claude-code" (tag "claude-code" "Claude subscription via claude CLI") #f)
                        (vector "codex"       "codex"       (tag "codex"       "ChatGPT Plus/Pro OAuth PKCE") #f))))
    (ts-picker-set!
     ts
     (picker-open "login provider" choices #f
                  (lambda (val)
                    (ts-picker-set! ts #f)
                    (when val (tui-start-login! ts val))
                    (ts-dirty?-set! ts #t))))))

(define (tui-open-logout-picker! ts)
  (tui-close-panels! ts)
  (let ((logged (auth-logged-in-providers)))
    (if (null? logged)
        (tui-append-item! ts (vector 'notice "No logged-in providers in `~/.local/state/collar/auth.sexp`." #f))
        (let ((choices (map (lambda (p) (vector p p "remove stored credentials" #f)) logged)))
          (ts-picker-set!
           ts
           (picker-open "logout provider" choices #f
                        (lambda (val)
                          (ts-picker-set! ts #f)
                          (when val
                            (auth-delete! val)
                            (tui-flash! ts (string-append "logged out · " val)))
                          (ts-dirty?-set! ts #t))))))))

(define (tui-open-spinner-picker! ts)
  (tui-close-panels! ts)
  (let* ((names (spinner-all-names))
         (choices
          (cons (vector "random" "shuffle"
                        (string-append "random from all " (number->string (length names)) " spinners every turn")
                        #f)
                (map (lambda (n)
                       (let ((idx (spinner-find-index n)))
                         (vector n n (spinner-preview idx 5) idx)))
                     names)))
         (cur (or (cfg-spinner (ts-cfg ts)) "random")))
    (ts-picker-set!
     ts
     (picker-open "spinner" choices cur
                  (lambda (val)
                    (ts-picker-set! ts #f)
                    (when val
                      (cfg-spinner-set! (ts-cfg ts) val)
                      (handle-exceptions _ #f (save-user-setting! "spinner" val))
                      (tui-rotate-spinner! ts)
                      (tui-flash! ts (string-append "spinner · " (if (string=? val "random") "shuffle" val))))
                    (ts-dirty?-set! ts #t))))))

(define (tui-open-label-picker! ts)
  (tui-close-panels! ts)
  (let* ((labels (thinking-all-labels (cfg-nsfw (ts-cfg ts))))
         (choices
          (cons (vector "random" "shuffle" "random thinking label every turn" #f)
                (map (lambda (l) (vector l l #f #f)) labels)))
         (cur (or (cfg-spinner-label (ts-cfg ts)) "random")))
    (ts-picker-set!
     ts
     (picker-open "thinking label" choices cur
                  (lambda (val)
                    (ts-picker-set! ts #f)
                    (when val
                      (cfg-spinner-label-set! (ts-cfg ts) val)
                      (handle-exceptions _ #f (save-user-setting! "spinnerLabel" val))
                      (tui-rotate-spinner! ts)
                      (tui-flash! ts (string-append "label · " (if (string=? val "random") "shuffle" val))))
                    (ts-dirty?-set! ts #t))))))

(define (tui-handle-slash! ts line)
  (let* ((trimmed (str-trim line))
         (sp (str-index-of trimmed " "))
         (cmd (if sp (substring trimmed 0 sp) trimmed))
         (arg (if sp (str-trim (substring trimmed (+ sp 1))) "")))
    (cond
      ((or (string=? cmd "/quit") (string=? cmd "/exit") (string=? cmd "/q"))
       (ts-quit?-set! ts #t))
      ((string=? cmd "/help")
       (tui-append-item!
        ts
        (vector 'notice
                (string-append
                 "`enter` send. while it works: steer, lands after the running command\n"
                 "`alt+enter` queue for when it is done · `up` take queued messages back\n"
                 "`esc` cancel · `ctrl+c` twice to leave\n"
                 "`ctrl+o` more of the work: each command, then its output · `ctrl+t` thoughts\n"
                 "a click on a row that starts with ▸ or with a command unfolds it, and folds it again\n"
                 "`ctrl+l` model · `alt+t` effort · `tab` complete a command\n"
                 "`ctrl+g` write the prompt in your editor · `down` in an empty prompt: jobs\n"
                 "`alt+o` all the last command printed, in your pager\n"
                 "`ctrl+v` the image on the clipboard · or paste the path of an image file\n\n"
                 "`!` your shell: the model gets the command and its output with your next message\n"
                 "`!!` your shell, and the model sees none of it\n\n"
                 "`/` lists the commands and what each does: "
                 (str-join (map (lambda (e) (string-append "`" (car e) "`")) *slash-commands*) " "))
                #f)))
      ((string=? cmd "/jobs")
       (tui-open-jobs-panel! ts))
      ((string=? cmd "/settings")
       (tui-open-settings! ts))
      ((string=? cmd "/models")
       (tui-open-models-panel! ts arg))
      ((string=? cmd "/thinking")
       (if (= (string-length arg) 0)
           (tui-open-thinking-panel! ts)
           (if (valid-thinking-level? arg)
               (tui-apply-thinking! ts arg #f)
               (tui-append-item! ts (vector 'notice
                                            (string-append "Unknown thinking level: `" arg "` (valid: `off`, `minimal`, `low`, `medium`, `high`, `xhigh`, `max`)")
                                            #t)))))
      ((string=? cmd "/login")
       (if (= (string-length arg) 0)
           (tui-open-login-picker! ts)
           (tui-start-login! ts arg)))
      ((string=? cmd "/logout")
       (if (= (string-length arg) 0)
           (tui-open-logout-picker! ts)
           (begin
             (auth-delete! arg)
             (tui-flash! ts (string-append "logged out · " arg)))))
      ((string=? cmd "/spinner")
       (if (> (string-length arg) 0)
           (if (or (string=? arg "random") (spinner-find-index arg))
               (begin
                 (cfg-spinner-set! (ts-cfg ts) arg)
                 (handle-exceptions _ #f (save-user-setting! "spinner" arg))
                 (tui-rotate-spinner! ts)
                 (tui-flash! ts (string-append "spinner · " arg)))
               (tui-append-item! ts (vector 'notice (string-append "Unknown spinner: `" arg "`") #t)))
           (tui-open-spinner-picker! ts)))
      ((string=? cmd "/label")
       (if (> (string-length arg) 0)
           (begin
             (cfg-spinner-label-set! (ts-cfg ts) arg)
             (handle-exceptions _ #f (save-user-setting! "spinnerLabel" arg))
             (tui-rotate-spinner! ts)
             (tui-flash! ts (string-append "label · " arg)))
           (tui-open-label-picker! ts)))
      ((string=? cmd "/kb")
       (let ((out (with-output-to-string (lambda () (kb-main (if (= (string-length arg) 0) '("dump") (string-split arg)))))))
         (tui-append-item! ts (vector 'notice (string-append "```text\n" (str-trim-right out) "\n```") #f))))
      ((string=? cmd "/transcript")
       (let ((ss (ts-session ts)))
         (if (not ss)
             (tui-append-item! ts (vector 'notice "No active session yet (created lazily on first prompt)." #f))
             (tui-append-item! ts (vector 'notice
                                          (string-append "`" (ss-transcript-path ss) "`\n" (session-meter-line ss))
                                          #f)))))
      ((string=? cmd "/resume")
       (if (= (string-length arg) 0)
           (tui-open-resume-picker! ts)
           (let ((dir (session-find arg)))
             (if dir
                 (tui-resume! ts dir)
                 (tui-append-item! ts (vector 'notice (string-append "No session matches `" arg "`") #t))))))
      ((string=? cmd "/name")
       (let ((ss (tui-ensure-session! ts)))
         (if (> (string-length arg) 0)
             (begin (ss-name-set! ss arg) (session-write-meta! ss) (ts-dirty?-set! ts #t))
             (tui-append-item! ts (vector 'notice (string-append "`" (session-id ss) "` " (ss-name ss)) #f)))))
      ((string=? cmd "/clear")
       (ts-steer-queue-set! ts '())
       (ts-followup-queue-set! ts '())
       (tui-cancel-active! ts)
       (ts-session-set! ts #f)
       (ts-images-set! ts (cons 0 '()))
       (ts-items-set! ts '())
       (ts-flips-set! ts '())
       (tui-clear-selection! ts)
       (ts-scroll-top-set! ts 0)
       (ts-follow-end?-set! ts #t)
       (ts-dirty?-set! ts #t))
      (else
       (tui-append-item! ts (vector 'notice (string-append "Unknown command: `" cmd "` (try `/help`)") #t))))))

;; Run a command of your own in the session's shell. It starts no turn.
(define (tui-run-user-shell! ts cmd private?)
  (let* ((to (cfg-default-timeout-s (ts-cfg ts)))
         (ss (handle-exceptions _ #f (tui-ensure-session! ts)))
         (it (make-tool-item "user" (if private? "!!" "!") cmd to 'pending "" #f)))
    (tui-append-item! ts it)
    (tui-rotate-spinner! ts)
    (ts-turn-start-ms-set! ts (now-ms))
    (ts-tool-job-set! ts (cons (shell-job-start! "user" (cfg-shell (ts-cfg ts)) cmd to
                                                 (if ss (session-child-env ss) '()))
                               it))
    (ts-phase-set! ts 'shell)))

(define (tui-submit-input! ts #!optional (queue-mode 'steer))
  (let* ((ed (ts-editor ts))
         (mode (ts-shell-mode ts))
         (matches (tui-completions ts))
         (typed (str-trim (ed-text ed)))
         ;; "/lo" and enter is the command the list points at
         (typed (if (and (pair? matches) (not (assoc typed *slash-commands*)))
                    (car (list-ref matches (tui-completion-index ts matches)))
                    typed))
         ;; history keeps a command with its mark
         (text (if mode (string-append (if (eq? mode 'private) "!! " "! ") typed) typed)))
    (cond
      ((= (string-length typed) 0) #f)
      ((and mode (not (eq? (ts-phase ts) 'idle)))
       (tui-flash! ts "a command is running" 1400))
      (else
       (ed-history-set! ed (cons text (take (ed-history ed) (min 99 (length (ed-history ed))))))
       (ed-hist-idx-set! ed -1)
       (ed-text-set! ed "")
       (ed-cursor-set! ed 0)
       (ed-scroll-top-set! ed 0)
       (ts-shell-mode-set! ts #f)
       (ts-comp-set! ts #f)
       (ts-follow-end?-set! ts #t)
       (tui-clear-selection! ts)
       (cond
         (mode
          (tui-run-user-shell! ts typed (eq? mode 'private)))
         ((str-prefix? "/" text)
          (tui-handle-slash! ts text))
         ((ts-login-session ts)
          (let* ((ls (ts-login-session ts))
                 (res (login-submit-manual! ls text)))
            (ts-login-session-set! ts #f)
            (tui-append-item! ts (vector 'notice (cdr res) (eq? (car res) 'error)))
            (when (eq? (car res) 'ok)
              (tui-flash! ts (string-append "logged in · " (ls-provider ls)) 2200))))
         ((not (eq? (ts-phase ts) 'idle))
          (if (eq? queue-mode 'followup)
              (ts-followup-queue-set! ts (append (ts-followup-queue ts) (list text)))
              (ts-steer-queue-set! ts (append (ts-steer-queue ts) (list text))))
          (ts-dirty?-set! ts #t))
         (else
          (let ((ss (tui-ensure-session! ts)))
            (tui-send-user! ts ss text)
            (tui-start-llm-turn! ts))))))))

;;; ---------------------------------------------------------------------------
;;; Frame layout & diffed synchronized rendering
;;; ---------------------------------------------------------------------------

;; How much of the work before an answer is shown (*detail*, Ctrl+O):
;;   0  a run of commands and thoughts is one row that counts them; under it only what
;;      the commands changed, and a command that has been running for a second
;;   1  each command with the end of its output, as under a run you have unfolded
;;   2  each command in full with forty lines of its output
;; A thought is shown in full where it occurs when thoughts are shown (*show-thoughts?*,
;; Ctrl+T); else it is counted with the commands at 0, and is one row at 1 and 2.
;; A click on a first row turns that one thing the other way (ts-flips).
;;
;; Rows are drawn part by part and kept until what a part is drawn from changes: the
;; width, the style, how it is folded, the item itself. A frame then costs what changed,
;; not the length of the session.
(define *row-cache* '())      ; (#(item part key rows handles) ...), in the order drawn
(define *row-handles* '())    ; ((row kind . item) ...): the rows a click acts on

(define (key=? a b)
  (cond ((and (null? a) (null? b)) #t)
        ((or (null? a) (null? b)) #f)
        ((eqv? (car a) (car b)) (key=? (cdr a) (cdr b)))
        (else #f)))

(define (flipped? flips kind it)
  (let loop ((fs flips))
    (and (pair? fs)
         (or (and (eq? (caar fs) kind) (eq? (cdar fs) it))
             (loop (cdr fs))))))

(define (tui-build-transcript-lines ts width)
  (let ((flips (ts-flips ts))
        (now (now-ms))
        (old *row-cache*)
        (kept '())
        (rows '())                ; the rows so far, the last one first
        (n 0)                     ; how many
        (handles '())
        (block '()))              ; the run of work that is open, newest first: ((kind . item) ...)
    (define (row! r) (set! rows (cons r rows)) (set! n (+ n 1)))
    ;; The rows of one part of an item: kept ones when nothing they are drawn from has
    ;; changed, else what `draw` gives (rows, or rows and which of them are handles).
    ;; `kind` is what a click on a handle flips.
    (define (part! it part kind key draw)
      (let* ((key (cons width (cons *style* key)))
             (hit (let scan ((o old))
                    (cond ((null? o) #f)
                          ((and (eq? (vector-ref (car o) 0) it) (eq? (vector-ref (car o) 1) part))
                           (set! old (cdr o))
                           (and (key=? (vector-ref (car o) 2) key) (car o)))
                          (else (scan (cdr o))))))
             (e (or hit
                    (receive (rs . hs) (draw)
                      (vector it part key rs (if (pair? hs) (car hs) '()))))))
        (set! kept (cons e kept))
        (for-each (lambda (i) (set! handles (cons (cons (+ n i) (cons kind it)) handles)))
                  (vector-ref e 4))
        (for-each row! (vector-ref e 3))
        (vector-ref e 3)))
    (define (tool-part! it)
      (let ((mode (cond ((flipped? flips 'tool it) 'all) ((= *detail* 2) 'open) (else 'preview))))
        (part! it 'tool 'tool
               (list mode (vector-ref it 5) (vector-ref it 6) (vector-ref it 9) (vector-ref it 10)
                     (vector-ref it 11) (vector-ref it 12)
                     (and (eq? (vector-ref it 5) 'pending) (quotient now 1000)))
               (lambda () (tool-item-rows it mode width now)))))
    (define (thought-part! it)
      (let ((full? (if (flipped? flips 'thought it) (not *show-thoughts?*) *show-thoughts?*)))
        (part! it 'thought 'thought (list full? (vector-ref it 2))
               (lambda () (values (thought-rows (vector-ref it 2) full? width) '(0))))))
    ;; A part that stands by itself, after a blank row.
    (define (alone! it part key draw)
      (row! "")
      (part! it part #f key draw))
    (define (close-block!)
      (when (pair? block)
        (let* ((parts (reverse block))
               (head (cdar parts))
               (counted? (= *detail* 0))
               (open? (or (not counted?) (flipped? flips 'block head))))
          (set! block '())
          (row! "")
          (when counted?
            (set! handles (cons (cons n (cons 'block head)) handles))
            (row! (block-row parts open? width)))
          (if open?
              ;; one part under the other; one that shows more than its row is set apart from the next
              (let loop ((ps parts) (apart? #f))
                (when (pair? ps)
                  (when apart? (row! ""))
                  (let ((rs (if (eq? (caar ps) 'tool) (tool-part! (cdar ps)) (thought-part! (cdar ps)))))
                    (loop (cdr ps) (and (pair? rs) (pair? (cdr rs)))))))
              ;; counted: only what the commands changed, and the command that runs now
              (for-each
               (lambda (p)
                 (when (eq? (car p) 'tool)
                   (let ((it (cdr p)))
                     (when (pair? (vector-ref it 11))
                       (part! it 'edits #f (list (vector-ref it 11) (vector-ref it 12))
                              (lambda () (tool-edit-rows it width))))
                     ;; a command gets a row of its own once it has run for a second: one
                     ;; that is over sooner would only flash
                     (when (and (eq? (vector-ref it 5) 'pending)
                                (vector-ref it 8)
                                (>= (- now (vector-ref it 8)) 1000))
                       (part! it 'now #f (list (quotient now 1000))
                              (lambda () (receive (head cut?) (tool-head-row it width now) (list head))))))))
               parts)))))
    (if (null? (ts-items ts))
        (for-each row! (render-startup-header (cfg-name (ts-cfg ts)) width))
        (for-each
         (lambda (it)
           (case (vector-ref it 0)
             ((tool)
              (if (tool-mine it)
                  (begin (close-block!) (row! "") (tool-part! it))
                  (set! block (cons (cons 'tool it) block))))
             ((assistant)
              (let ((text (vector-ref it 1))
                    (th (vector-ref it 2)))
                (when (and (string? th) (not (string=? (str-trim th) "")))
                  (if *show-thoughts?*
                      (begin (close-block!) (row! "") (thought-part! it))
                      (set! block (cons (cons 'thought it) block))))
                (when (> (string-length text) 0)
                  (close-block!)
                  ;; in the column where commands start, so the gutter alone says what a row is
                  (alone! it 'answer (list text) (lambda () (render-markdown text width (gutter-width)))))))
             ((user)
              (close-block!)
              (alone! it 'user '() (lambda () (cdr (render-user-item (vector-ref it 1) (vector-ref it 2) width)))))
             ((notice)
              (close-block!)
              (alone! it 'notice '() (lambda () (cdr (render-notice-item (vector-ref it 1) (vector-ref it 2) width)))))
             ((metrics)
              (close-block!)
              (alone! it 'metrics '() (lambda () (cdr (render-metrics-item it width)))))))
         (ts-items ts)))
    (close-block!)
    (when (memq (ts-phase ts) '(streaming tool shell))
      (let* ((frames (ts-sp-frames ts))
             (fr (if (and (vector? frames) (> (vector-length frames) 0))
                     (vector-ref frames (modulo (ts-sp-frame-idx ts) (vector-length frames)))
                     "⠋"))
             (lbl (or (ts-sp-label ts) "Thinking...")))
        (row! "")
        (row! (truncate-to-width
               (string-append " " (theme-fg 'accent fr)
                              (make-string (max 1 (- (gutter-width) 1 (visible-width fr))) #\space)
                              (theme-fg 'muted lbl)
                              (theme-fg 'dim (string-append " (" (tui-run-live-text ts now) ")")))
               width "…"))))
    (set! *row-cache* (reverse kept))
    (set! *row-handles* handles)
    (list->vector (reverse rows))))

;; A click on the first row of a run, a command or a thought turns it the other way. The
;; row stays where it is on the screen and what follows it moves, so the view stops
;; following the end until you are back there.
(define (tui-click-row! ts row)
  (let ((h (assv row *row-handles*)))
    (and h
         (let* ((f (cdr h))
                (same? (lambda (x) (and (eq? (car x) (car f)) (eq? (cdr x) (cdr f))))))
           (ts-flips-set! ts (if (flipped? (ts-flips ts) (car f) (cdr f))
                                 (filter (lambda (x) (not (same? x))) (ts-flips ts))
                                 (cons f (ts-flips ts))))
           (ts-follow-end?-set! ts #f)
           (ts-dirty?-set! ts #t)
           #t))))

;; Ctrl+O and Ctrl+T set how everything is shown, so what a click had turned is forgotten.
(define (tui-set-detail! ts level)
  (set! *detail* (modulo level 3))
  (ts-flips-set! ts (filter (lambda (f) (eq? (car f) 'thought)) (ts-flips ts)))
  (ts-dirty?-set! ts #t))

(define (tui-set-show-thoughts! ts on?)
  (set! *show-thoughts?* on?)
  (ts-flips-set! ts (filter (lambda (f) (not (eq? (car f) 'thought))) (ts-flips ts)))
  (ts-dirty?-set! ts #t))

;; One dim line, and only what you act on. Left: where you are, the session, how full the
;; context is, what it has cost, what still runs. Right: who is answering, and how hard.
;; When it is too narrow for all of that, the session's name goes first and the jobs last.
(define (tui-render-footer ts width)
  (let* ((dim (lambda (s) (theme-fg 'dim s)))
         (dir (shorten-home (current-directory)))
         (loc (if (ts-branch ts) (string-append dir " (" (ts-branch ts) ")") dir))
         (ss (ts-session ts))
         (mp (if ss (cons (ss-model ss) (ss-provider ss)) (cfg-display-model-provider (ts-cfg ts))))
         (model-id (car mp))
         (meter
          (if (not ss)
              '()
              (let* ((win (estimate-context-window model-id))
                     (ctx-tok (ss-context-tokens ss))
                     (pct (if (> win 0) (* (/ ctx-tok win) 100.0) 0.0))
                     (ctx-col (cond ((> pct 90.0) 'error) ((> pct 70.0) 'warning) (else 'dim)))
                     (cost (ss-total-cost ss)))
                (append
                 (if (> ctx-tok 0)
                     (list (vector 1 (string-append "ctx " (fmt-tokens ctx-tok)) (lambda (s) (theme-fg ctx-col s))))
                     '())
                 (if (> cost 0.0) (list (vector 2 (string-append "$" (fmt-fixed cost 2)) dim)) '())))))
         (nm (and ss (> (string-length (ss-name ss)) 0) (truncate-to-width (ss-name ss) 32 "…")))
         (nj (cdr (ts-jobs ts)))
         ;; what still runs is never the part that gives way, and says which key shows it
         (left (append (list (vector 0 loc dim))
                       (if nm (list (vector 4 nm (lambda (s) (theme-fg 'muted s)))) '())
                       meter
                       (if (> nj 0)
                           (list (vector 0 (string-append (number->string nj) (if (= nj 1) " job ↓" " jobs ↓"))
                                         (lambda (s) (theme-fg 'teal s))))
                           '())))
         (th (or (cfg-thinking (ts-cfg ts)) "off"))
         (sh (cfg-shell (ts-cfg ts)))
         (right (dim (str-join (filter identity
                                       (list (and (not (string=? sh "bash")) sh)
                                             model-id
                                             (and (not (string=? th "off")) th)))
                               " · ")))
         (inner (max 10 (- width 2))))
    (string-append " " (format-footer-line left right (dim " · ") inner) " ")))

(define (tui-scrollbar-geom total-lines vp-h scroll-top)
  (if (or (<= total-lines vp-h) (< vp-h 2))
      #f
      (let* ((max-st (- total-lines vp-h))
             (thumb-h (max 1 (inexact->exact (round (* vp-h (/ vp-h total-lines))))))
             (max-off (- vp-h thumb-h))
             (thumb-top (if (= max-st 0)
                            0
                            (inexact->exact (round (* max-off (/ scroll-top max-st)))))))
        (vector thumb-top thumb-h max-st))))

(define (tui-render-dock ts cols rows now)
  (cond
    ((ts-secret ts)
     (values (secret-render ts cols) #f #f))
    ((ts-model-panel ts)
     (values (mp-render (ts-model-panel ts) cols (max 8 (- rows 2)) now) #f #f))
    ((ts-thinking-panel ts)
     (values (tp-render (ts-thinking-panel ts) cols now) #f #f))
    ((ts-jobs-panel ts)
     (values (jp-render ts cols (max 8 (- rows 2))) #f #f))
    ((ts-settings ts)
     (values (settings-render ts cols) #f #f))
    ((ts-picker ts)
     (values (picker-render (ts-picker ts) cols (max 5 (- rows 2)) now) #f #f))
    (else
     (let* ((qrows (render-queued-rail-rows (ts-steer-queue ts) (ts-followup-queue ts)
                                            cols (max 3 (quotient rows 3))))
            (matches (tui-completions ts))
            (crows (if (null? matches)
                       (render-image-rows ts cols)
                       (render-completion-rows matches (tui-completion-index ts matches) cols
                                               (max 3 (min 8 (quotient rows 3)))))))
       (receive (ed-lines cur-r cur-c)
           (editor-render (ts-editor ts) cols
                          (not (eq? (ts-phase ts) 'idle))
                          (cfg-show-hardware-cursor (ts-cfg ts))
                          (or (cfg-thinking (ts-cfg ts)) "off")
                          (and (ts-login-session ts) #t)
                          (ts-shell-mode ts))
         (values (cons "" (append qrows crows ed-lines))
                 (and cur-r (+ 1 (length qrows) (length crows) cur-r))
                 cur-c))))))

;; Text is as wide as the terminal, or as the measure you set if that is less. The scroll
;; bar stays at the terminal's edge.
(define (tui-text-width cols) (if *measure* (min cols *measure*) cols))

(define (tui-render-frame! ts)
  (let* ((cols (max 10 (ts-cols ts)))
         (rows (max 5 (ts-rows ts)))
         (now (now-ms))
         (text-w (tui-text-width cols))
         (footer-line (tui-render-footer ts text-w)))
    (receive (dock-lines ed-cur-r ed-cur-c)
        (tui-render-dock ts text-w rows now)
      (let* ((dock-h (length dock-lines))
             (vp-h (max 1 (- rows dock-h 1)))
             (content-vec (tui-build-transcript-lines ts (max 4 (min text-w (- cols 1)))))
             (tot (vector-length content-vec))
             (max-st (max 0 (- tot vp-h))))
    (ts-content-vec-set! ts content-vec)
    (if (ts-follow-end? ts)
        (ts-scroll-top-set! ts max-st)
        (begin
          (ts-scroll-top-set! ts (max 0 (min (ts-scroll-top ts) max-st)))
          ;; at the end again, whatever brought you there: follow it
          (when (>= (ts-scroll-top ts) max-st) (ts-follow-end?-set! ts #t))))
    (let* ((st (ts-scroll-top ts))
           (sb (tui-scrollbar-geom tot vp-h st))
           (screen (make-vector rows "")))
      ;; Populate transcript viewport [0 .. vp-h - 1]
      (do ((r 0 (+ r 1)))
          ((= r vp-h))
        (let* ((ci (+ st r))
               (raw (if (< ci tot) (vector-ref content-vec ci) ""))
               (clipped (if (> (visible-width raw) (- cols 1))
                            (slice-by-column raw 0 (- cols 1) #t)
                            raw)))
          (vector-set! screen r clipped)))
      ;; Apply mouse selection highlight on viewport (cell-aware for tables!)
      (when (and (ts-sel-anchor ts) (ts-sel-focus ts))
        (let* ((norm (sel-normalize (ts-sel-anchor ts) (ts-sel-focus ts)))
               (ss (car norm))
               (se (cdr norm)))
          (unless (and (= (sel-pt-row ss) (sel-pt-row se))
                       (= (sel-pt-col ss) (sel-pt-col se)))
            (set! screen
                  (apply-selection-to-screen screen content-vec ss se
                                             st 0 0 0 (- vp-h 1) 0 (- cols 1))))))
      ;; Notes, at the bottom right of the transcript: the newest lowest, and all of them
      ;; above the jump-to-bottom mark when that is shown
      (let loop ((ns (or (ts-flash-msg ts) '()))
                 (r (- vp-h (if (and (not (ts-follow-end? ts)) (< st max-st) (>= vp-h 2)) 2 1))))
        (when (and (pair? ns) (>= r 0))
          (if (<= (vector-ref (car ns) 0) now)
              (loop (cdr ns) r)
              (let* ((note (render-note (vector-ref (car ns) 1) (vector-ref (car ns) 2) (max 4 (- cols 4))))
                     (at (max 0 (- cols 1 (visible-width note))))
                     (left-part (slice-by-column (vector-ref screen r) 0 (max 0 (- at 1)) #t)))
                (vector-set! screen r
                             (string-append left-part "\x1b[0m"
                                            (make-string (max 0 (- at (visible-width left-part))) #\space)
                                            note))
                (loop (cdr ns) (- r 1))))))
      ;; Draw right-edge scrollbar if overflowing
      (when sb
        (let ((ttop (vector-ref sb 0))
              (th (vector-ref sb 1))
              (thumb-col (if (or (ts-sb-drag? ts) (ts-sb-hover? ts)) 'accent 'dim)))
          (do ((r 0 (+ r 1)))
              ((= r vp-h))
            (let* ((line (vector-ref screen r))
                   (lw (visible-width line))
                   (pad (make-string (max 0 (- (- cols 1) lw)) #\space))
                   (glyph (if (and (>= r ttop) (< r (+ ttop th)))
                              (theme-fg thumb-col "┃")
                              (theme-fg 'bg-dim "│"))))
              (vector-set! screen r (string-append line pad glyph))))))
      ;; Scroll-to-end badge if scrolled up
      (when (and (not (ts-follow-end? ts)) (< st max-st) (>= vp-h 2))
        (let* ((badge (theme-bg 'sel-bg (theme-fg 'accent " ↓ jump to bottom ")))
               (bw (visible-width badge))
               (r (- vp-h 1))
               (base (vector-ref screen r))
               (col (max 0 (quotient (- (- cols 1) bw) 2))))
          (vector-set! screen r (string-append (slice-by-column base 0 col #t)
                                               (make-string (max 0 (- col (visible-width base))) #\space)
                                               badge))))
      ;; Populate dock (picker or editor)
      (let loop ((dl dock-lines) (r vp-h))
        (when (and (pair? dl) (< r (- rows 1)))
          (vector-set! screen r (truncate-to-width (car dl) cols ""))
          (loop (cdr dl) (+ r 1))))
      ;; Footer on bottom row
      (vector-set! screen (- rows 1) footer-line)
      ;; Diff against previous screen and emit inside one synchronized write(2)
      (let* ((prev (ts-prev-screen ts))
             (full? (or (not prev) (not (= (ts-prev-cols ts) cols)) (not (= (ts-prev-rows ts) rows))))
             (buf
              (call-with-output-string
                (lambda (out)
                  (display TERM-SYNC-BEGIN out)
                  (when full? (display "\x1b[2J" out))
                  (do ((r 0 (+ r 1)))
                      ((= r rows))
                    (let ((line (vector-ref screen r)))
                      (when (or full? (not (string=? line (vector-ref prev r))))
                        (display "\x1b[" out)
                        (display (+ r 1) out)
                        (display ";1H\x1b[2K" out)
                        (display line out)
                        (display "\x1b[0m" out))))
                  (if (and ed-cur-r (cfg-show-hardware-cursor (ts-cfg ts)))
                      (begin
                        (display "\x1b[" out)
                        (display (+ vp-h ed-cur-r 1) out)
                        (display ";" out)
                        (display (+ (min (- cols 1) ed-cur-c) 1) out)
                        (display "H" out)
                        (display TERM-CURSOR-SHOW out))
                      (display TERM-CURSOR-HIDE out))
                  (display TERM-SYNC-END out)))))
        (tty-write-all buf)
        (ts-prev-screen-set! ts screen)
        (ts-prev-cols-set! ts cols)
        (ts-prev-rows-set! ts rows)
        (ts-dirty?-set! ts #f)))))))

;;; ---------------------------------------------------------------------------
;;; Mouse & keyboard input handling
;;; ---------------------------------------------------------------------------

(define (tui-viewport-height ts)
  (let* ((rows (max 5 (ts-rows ts)))
         (cols (max 10 (ts-cols ts))))
    (receive (dock-lines _ _) (tui-render-dock ts (tui-text-width cols) rows (now-ms))
      (max 1 (- rows (length dock-lines) 1)))))

(define (tui-scroll-by! ts delta)
  (let* ((vp-h (tui-viewport-height ts))
         (tot (vector-length (ts-content-vec ts)))
         (max-st (max 0 (- tot vp-h)))
         (next (max 0 (min max-st (+ (ts-scroll-top ts) delta)))))
    (ts-scroll-top-set! ts next)
    (ts-follow-end?-set! ts (>= next max-st))
    (ts-dirty?-set! ts #t)))

(define (tui-screen->content-pt ts x y)
  (let* ((vp-h (tui-viewport-height ts))
         (tot (vector-length (ts-content-vec ts)))
         (clamped-y (max 0 (min (- vp-h 1) y)))
         (crow (max 0 (min (max 0 (- tot 1)) (+ (ts-scroll-top ts) clamped-y))))
         (ccol (max 0 (min (- (ts-cols ts) 2) x))))
    (sel-pt crow ccol #f)))

(define (tui-update-sel-focus! ts pt)
  (let ((gran (ts-sel-gran ts))
        (init (ts-sel-init-range ts)))
    (if (or (eq? gran 'char) (not init))
        (ts-sel-focus-set! ts pt)
        (let ((rng (if (eq? gran 'word)
                       (tui-word-selection ts (sel-pt-row pt) (sel-pt-col pt))
                       (tui-line-selection ts (sel-pt-row pt)))))
          (when rng
            (let* ((is (car init)) (ie (cdr init))
                   (rs (car rng))  (re (cdr rng))
                   (before? (or (< (sel-pt-row rs) (sel-pt-row is))
                                (and (= (sel-pt-row rs) (sel-pt-row is))
                                     (< (sel-pt-col rs) (sel-pt-col is))))))
              (if before?
                  (begin (ts-sel-anchor-set! ts ie) (ts-sel-focus-set! ts rs))
                  (begin (ts-sel-anchor-set! ts is) (ts-sel-focus-set! ts re)))))))))

(define (tui-handle-mouse! ts btn x y release?)
  (let* ((cols (ts-cols ts))
         (vp-h (tui-viewport-height ts))
         (tot (vector-length (ts-content-vec ts)))
         (sb (tui-scrollbar-geom tot vp-h (ts-scroll-top ts)))
         (motion? (not (= (bitwise-and btn 32) 0)))
         (wheel?  (not (= (bitwise-and btn 64) 0)))
         (alt?    (not (= (bitwise-and btn 8) 0)))
         (low     (bitwise-and btn 3)))
    (cond
      ;; Scroll wheel
      (wheel?
       (let ((dir (if (= low 0) -1 1)))
         (tui-scroll-by! ts (* dir (if alt? 15 3)))))
      ;; Active scrollbar drag
      ((ts-sb-drag? ts)
       (if release?
           (begin (ts-sb-drag?-set! ts #f) (ts-dirty?-set! ts #t))
           (when sb
             (let* ((th (vector-ref sb 1))
                    (max-st (vector-ref sb 2))
                    (max-off (max 1 (- vp-h th)))
                    (toff (max 0 (min max-off (- y (ts-sb-grab-off ts)))))
                    (new-st (inexact->exact (round (* max-st (/ toff max-off))))))
               (ts-scroll-top-set! ts new-st)
               (ts-follow-end?-set! ts (>= new-st max-st))
               (ts-dirty?-set! ts #t)))))
      ;; Hover / press on scrollbar column
      ((and sb (= x (- cols 1)) (>= y 0) (< y vp-h) (not (ts-sel-press? ts)))
       (ts-sb-hover?-set! ts #t)
       (when (and (not release?) (not motion?) (= low 0))
         (tui-clear-selection! ts)
         (let* ((ttop (vector-ref sb 0))
                (th (vector-ref sb 1))
                (on-thumb? (and (>= y ttop) (< y (+ ttop th))))
                (grab (if on-thumb? (- y ttop) (quotient th 2))))
           (ts-sb-drag?-set! ts #t)
           (ts-sb-grab-off-set! ts grab)
           (unless on-thumb?
             (let* ((max-st (vector-ref sb 2))
                    (max-off (max 1 (- vp-h th)))
                    (toff (max 0 (min max-off (- y grab))))
                    (new-st (inexact->exact (round (* max-st (/ toff max-off))))))
               (ts-scroll-top-set! ts new-st)
               (ts-follow-end?-set! ts (>= new-st max-st))))))
       (ts-dirty?-set! ts #t))
      ;; Release left button: finish selection & auto-copy
      ((and release? (ts-sel-press? ts))
       (ts-sel-press?-set! ts #f)
       (ts-sel-autoscroll-dir-set! ts 0)
       (when (ts-sel-anchor ts)
         (let ((pt (tui-screen->content-pt ts x y)))
           (tui-update-sel-focus! ts pt)
           ;; Click on jump-to-bottom badge
           (if (and (not (ts-sel-dragged? ts))
                    (not (ts-follow-end? ts))
                    (= y (- vp-h 1)))
               (begin
                 (tui-clear-selection! ts)
                 (ts-follow-end?-set! ts #t)
                 (ts-dirty?-set! ts #t))
               ;; A click, not a drag, on a first row: fold or unfold what it heads
               (if (and (not (ts-sel-dragged? ts))
                        (= (ts-last-click-count ts) 1)
                        (>= y 0) (< y vp-h) (< (+ (ts-scroll-top ts) y) tot)
                        (tui-click-row! ts (+ (ts-scroll-top ts) y)))
                   (tui-clear-selection! ts)
               (begin
                 (when (cfg-copy-on-select (ts-cfg ts))
                   (let* ((norm (sel-normalize (ts-sel-anchor ts) (ts-sel-focus ts)))
                          (txt (extract-clean-selection (ts-content-vec ts) (car norm) (cdr norm))))
                     (when txt
                       (let ((ok? (clipboard-copy! txt)))
                         (tui-flash! ts (if ok? "copied" "copy failed") (if ok? 1500 3500) (not ok?))))))
                 (ts-dirty?-set! ts #t)))))))
      ;; Drag motion while selecting
      ((and motion? (ts-sel-press? ts) (ts-sel-anchor ts))
       (ts-sel-dragged?-set! ts #t)
       (ts-sel-drag-x-set! ts x)
       (ts-sel-drag-y-set! ts y)
       (tui-update-sel-focus! ts (tui-screen->content-pt ts x y))
       (ts-sel-autoscroll-dir-set! ts (cond ((<= y 0) -1) ((>= y (- vp-h 1)) 1) (else 0)))
       (ts-dirty?-set! ts #t))
      ;; Left mouse press inside transcript viewport
      ((and (not release?) (not motion?) (= low 0) (>= y 0) (< y vp-h) (not (tui-any-panel-open? ts)))
       (let* ((now (now-ms))
              (pt (tui-screen->content-pt ts x y))
              (crow (sel-pt-row pt))
              (ccol (sel-pt-col pt))
              (multi? (and (ts-last-click-ms ts)
                           (<= (- now (ts-last-click-ms ts)) 500)
                           (= (ts-last-click-row ts) crow)
                           (<= (abs (- (ts-last-click-col ts) ccol)) 2)))
              ;; a row that folds and unfolds is a button: every click on it is a click, never
              ;; the second half of a double click that would select a word
              (clicks (if (and multi? (not (assv crow *row-handles*)))
                          (+ (modulo (ts-last-click-count ts) 3) 1)
                          1)))
         (ts-last-click-ms-set! ts now)
         (ts-last-click-row-set! ts crow)
         (ts-last-click-col-set! ts ccol)
         (ts-last-click-count-set! ts clicks)
         (ts-sel-press?-set! ts #t)
         (ts-sel-dragged?-set! ts #f)
         (ts-sel-autoscroll-dir-set! ts 0)
         (cond
           ((= clicks 2)
            (let ((w (tui-word-selection ts crow ccol)))
              (if w
                  (begin (ts-sel-gran-set! ts 'word)
                         (ts-sel-init-range-set! ts w)
                         (ts-sel-anchor-set! ts (car w))
                         (ts-sel-focus-set! ts (cdr w)))
                  (begin (ts-sel-gran-set! ts 'char)
                         (ts-sel-init-range-set! ts #f)
                         (ts-sel-anchor-set! ts pt)
                         (ts-sel-focus-set! ts pt)))))
           ((= clicks 3)
            (let ((l (tui-line-selection ts crow)))
              (ts-sel-gran-set! ts 'line)
              (ts-sel-init-range-set! ts l)
              (ts-sel-anchor-set! ts (car l))
              (ts-sel-focus-set! ts (cdr l))))
           (else
            (ts-sel-gran-set! ts 'char)
            (ts-sel-init-range-set! ts #f)
            (ts-sel-anchor-set! ts pt)
            (ts-sel-focus-set! ts pt)))
         (ts-dirty?-set! ts #t)))
      (else
       (when (ts-sb-hover? ts)
         (ts-sb-hover?-set! ts #f)
         (ts-dirty?-set! ts #t))))))

(define (tui-handle-picker-key! ts key)
  (let* ((pk (ts-picker ts))
         (cnt (length (pk-shown pk))))
    (cond
      ((or (eq? key 'esc) (eq? key 'ctrl-c))
       ((pk-on-done pk) #f))
      ((eq? key 'enter)
       (if (> cnt 0)
           ((pk-on-done pk) (vector-ref (list-ref (pk-shown pk) (pk-index pk)) 0))
           ((pk-on-done pk) #f)))
      ((eq? key 'up)
       (when (> cnt 0) (pk-index-set! pk (modulo (- (pk-index pk) 1) cnt))))
      ((eq? key 'down)
       (when (> cnt 0) (pk-index-set! pk (modulo (+ (pk-index pk) 1) cnt))))
      ((eq? key 'page-up)
       (when (> cnt 0) (pk-index-set! pk (max 0 (- (pk-index pk) 10)))))
      ((eq? key 'page-down)
       (when (> cnt 0) (pk-index-set! pk (min (- cnt 1) (+ (pk-index pk) 10)))))
      ((eq? key 'backspace)
       (let ((q (pk-query pk)))
         (when (> (string-length q) 0)
           (picker-update-filter! pk (substring q 0 (utf8-prev-index q (string-length q)))))))
      ((string? key)
       (picker-update-filter! pk (string-append (pk-query pk) key))))
    (ts-dirty?-set! ts #t)))

(define (tui-handle-model-panel-key! ts key)
  (let* ((mp (ts-model-panel ts))
         (cnt (length (mp-shown mp))))
    (cond
      ((or (eq? key 'esc) (eq? key 'ctrl-c) (eq? key 'ctrl-l))
       (mp-dispose! mp)
       (ts-model-panel-set! ts #f))
      ((eq? key 'alt-r)
       (tui-refresh-catalogs! ts #t))
      ((alt-digit key) => (lambda (n) (tui-use-favourite! ts n)))
      ((eq? key 'tab)
       ;; the next way to sort; the list stays on the model it is on
       (mp-sort-by-set! mp (case (mp-sort-by mp) ((custom) 'recent) ((recent) 'name) (else 'custom)))
       (mp-refilter! mp (mp-selected-model mp)))
      ((eq? key 'ctrl-f)
       (let ((m (mp-selected-model mp)))
         (when m
           (favourite-toggle! (model-key (me-provider m) (me-id m)))
           (mp-refilter! mp m))))
      ((memq key '(alt-up alt-down))
       ;; a favourite moves in your order, which is then the order shown
       (let ((m (mp-selected-model mp)))
         (when (and m (favourite-slot (model-key (me-provider m) (me-id m))))
           (favourite-move! (model-key (me-provider m) (me-id m)) (if (eq? key 'alt-up) -1 1))
           (mp-sort-by-set! mp 'custom)
           (mp-refilter! mp m))))
      ((or (eq? key 'enter) (eq? key 'ctrl-s))
       (let ((m (mp-selected-model mp)))
         (when m
           (let ((lvl (mp-level-for mp m))
                 (save? (eq? key 'ctrl-s)))
             (mp-dispose! mp)
             (ts-model-panel-set! ts #f)
             (tui-apply-model! ts (me-provider m) (me-id m) lvl save?)))))
      ((eq? key 'up)
       (when (> cnt 0) (mp-index-set! mp (modulo (- (mp-index mp) 1) cnt))))
      ((eq? key 'down)
       (when (> cnt 0) (mp-index-set! mp (modulo (+ (mp-index mp) 1) cnt))))
      ((eq? key 'page-up)
       (when (> cnt 0) (mp-index-set! mp (max 0 (- (mp-index mp) 10)))))
      ((eq? key 'page-down)
       (when (> cnt 0) (mp-index-set! mp (min (- cnt 1) (+ (mp-index mp) 10)))))
      ((or (eq? key 'left) (eq? key 'alt-h))
       (mp-shift-thinking! mp -1))
      ((or (eq? key 'right) (eq? key 'alt-l))
       (mp-shift-thinking! mp 1))
      ((eq? key 'backspace)
       (let ((q (mp-query mp)))
         (when (> (string-length q) 0)
           (mp-query-set! mp (substring q 0 (utf8-prev-index q (string-length q))))
           (mp-refilter! mp))))
      ((string? key)
       (mp-query-set! mp (string-append (mp-query mp) key))
       (mp-refilter! mp)))
    (ts-dirty?-set! ts #t)))

(define (tui-handle-thinking-panel-key! ts key)
  (let* ((tp (ts-thinking-panel ts))
         (levels (tp-levels tp))
         (cnt (length levels)))
    (cond
      ((or (eq? key 'esc) (eq? key 'ctrl-c))
       (ts-thinking-panel-set! ts #f))
      ((or (eq? key 'enter) (eq? key 'ctrl-s))
       (let ((lvl (tp-selected-level tp))
             (save? (eq? key 'ctrl-s)))
         (ts-thinking-panel-set! ts #f)
         (tui-apply-thinking! ts lvl save?)))
      ((or (eq? key 'left) (eq? key 'down) (equal? key "h") (equal? key "j"))
       (when (> cnt 0) (tp-index-set! tp (max 0 (- (tp-index tp) 1)))))
      ((or (eq? key 'right) (eq? key 'up) (equal? key "l") (equal? key "k"))
       (when (> cnt 0) (tp-index-set! tp (min (- cnt 1) (+ (tp-index tp) 1)))))
      ((and (string? key) (= (string-length key) 1)
            (char>=? (string-ref key 0) #\1) (char<=? (string-ref key 0) #\9))
       (let ((idx (- (char->integer (string-ref key 0)) 49)))
         (when (< idx cnt)
           (tp-index-set! tp idx)
           (let ((lvl (tp-selected-level tp)))
             (ts-thinking-panel-set! ts #f)
             (tui-apply-thinking! ts lvl #f))))))
    (ts-dirty?-set! ts #t)))

(define (tui-handle-key! ts key)
  (cond
    ((ts-secret ts)
     (tui-handle-secret-key! ts key))
    ((ts-model-panel ts)
     (tui-handle-model-panel-key! ts key))
    ((ts-thinking-panel ts)
     (tui-handle-thinking-panel-key! ts key))
    ((ts-jobs-panel ts)
     (tui-handle-jobs-panel-key! ts key))
    ((ts-settings ts)
     (tui-handle-settings-key! ts key))
    ((ts-picker ts)
     (tui-handle-picker-key! ts key))
    (else
      (let ((ed (ts-editor ts)))
        (cond
          ((eq? key 'focus-out)
           (ts-sel-press?-set! ts #f)
           (ts-sel-autoscroll-dir-set! ts 0)
           (ts-sb-drag?-set! ts #f))
          ((eq? key 'focus-in) #f)
          ((eq? key 'ctrl-c)
           (cond
             ((or (not (eq? (ts-phase ts) 'idle)) (ts-login-session ts))
              (tui-cancel-active! ts))
             ((> (string-length (ed-text ed)) 0)
              (ed-text-set! ed "") (ed-cursor-set! ed 0) (ts-dirty?-set! ts #t))
             ((ts-shell-mode ts)
              (ts-shell-mode-set! ts #f) (ts-dirty?-set! ts #t))
             ((and (ts-ctrl-c-ms ts) (<= (- (now-ms) (ts-ctrl-c-ms ts)) 1500))
              (ts-quit?-set! ts #t))
             (else
              (ts-ctrl-c-ms-set! ts (now-ms))
              (tui-flash! ts "ctrl+c again to quit" 1500))))
          ((eq? key 'ctrl-d)
           (when (= (string-length (ed-text ed)) 0)
             (ts-quit?-set! ts #t)))
          ((eq? key 'esc)
           (cond
             ((pair? (tui-completions ts))
              (ts-comp-set! ts (cons (ed-text ed) -1)) (ts-dirty?-set! ts #t))
             ((or (not (eq? (ts-phase ts) 'idle)) (ts-login-session ts)) (tui-cancel-active! ts))
             ((and (ts-shell-mode ts) (= (string-length (ed-text ed)) 0))
              (ts-shell-mode-set! ts #f) (ts-dirty?-set! ts #t))
             ((ts-sel-anchor ts) (tui-clear-selection! ts) (ts-dirty?-set! ts #t))))
          ((eq? key 'ctrl-l)
           (tui-open-models-panel! ts ""))
          ((eq? key 'ctrl-g)
           (tui-edit-prompt-externally! ts))
          ((eq? key 'alt-o)
           (tui-page-last-command! ts))
          ((eq? key 'ctrl-v)
           (tui-paste-clipboard-image! ts))
          ((and (eq? key 'tab) (ts-shell-mode ts))
           (let ((c (tui-shell-history-match ts (ed-text ed))))
             (when c
               (ed-text-set! ed c)
               (ed-cursor-set! ed (string-length c))
               (ts-dirty?-set! ts #t))))
          ((eq? key 'tab)
           (let ((matches (tui-completions ts)))
             (when (pair? matches)
               (let* ((e (list-ref matches (tui-completion-index ts matches)))
                      (t (if (string=? (cadr e) "") (car e) (string-append (car e) " "))))
                 (ed-text-set! ed t)
                 (ed-cursor-set! ed (string-length t))
                 (ts-comp-set! ts #f)
                 (ts-dirty?-set! ts #t)))))
          ((eq? key 'ctrl-o)
           ;; more of the work: each command, then its output too, then the count again
           (tui-set-detail! ts (+ *detail* 1))
           (tui-flash! ts (string-append "commands · " (vector-ref #("counted" "shown" "with their output") *detail*)) 1200))
          ((eq? key 'ctrl-t)
           (tui-set-show-thoughts! ts (not *show-thoughts?*))
           (tui-flash! ts (if *show-thoughts?* "thoughts · shown" "thoughts · folded") 1200))
          ((eq? key 'alt-t)
           (tui-cycle-thinking! ts))
          ((eq? key 'page-up)
           (tui-scroll-by! ts (- (max 1 (- (tui-viewport-height ts) 4)))))
          ((eq? key 'page-down)
           (tui-scroll-by! ts (max 1 (- (tui-viewport-height ts) 4))))
          ((eq? key 'enter)
           (tui-submit-input! ts 'steer))
          ((eq? key 'alt-enter)
           (if (and (not (eq? (ts-phase ts) 'idle))
                    (> (string-length (str-trim (ed-text ed))) 0))
               (tui-submit-input! ts 'followup)
               (begin (editor-insert! ed "\n") (ts-dirty?-set! ts #t))))
          ((eq? key 'newline)
           (editor-insert! ed "\n") (ts-dirty?-set! ts #t))
          ((eq? key 'backspace)
           (if (and (ts-shell-mode ts) (= (ed-cursor ed) 0))
               (tui-shell-mode-step-out! ts)
               (editor-backspace! ed))
           (ts-dirty?-set! ts #t))
          ((eq? key 'delete)
           (editor-delete-fwd! ed) (ts-dirty?-set! ts #t))
          ((eq? key 'left)
           (when (> (ed-cursor ed) 0)
             (ed-cursor-set! ed (utf8-prev-index (ed-text ed) (ed-cursor ed)))
             (ts-dirty?-set! ts #t)))
          ((eq? key 'right)
           (when (< (ed-cursor ed) (string-length (ed-text ed)))
             (receive (_ next) (utf8-decode-at (ed-text ed) (ed-cursor ed))
               (ed-cursor-set! ed next)
               (ts-dirty?-set! ts #t))))
          ((eq? key 'word-left)  (editor-move-word-left! ed) (ts-dirty?-set! ts #t))
          ((eq? key 'word-right) (editor-move-word-right! ed) (ts-dirty?-set! ts #t))
          ((eq? key 'home)       (ed-cursor-set! ed (editor-line-start ed)) (ts-dirty?-set! ts #t))
          ((eq? key 'end)        (ed-cursor-set! ed (editor-line-end ed)) (ts-dirty?-set! ts #t))
          ((eq? key 'ctrl-w)     (editor-delete-word-back! ed) (ts-dirty?-set! ts #t))
          ((eq? key 'alt-d)      (editor-delete-word-fwd! ed) (ts-dirty?-set! ts #t))
          ((eq? key 'ctrl-k)
           (let ((t (ed-text ed)) (c (ed-cursor ed)) (e (editor-line-end ed)))
             (ed-text-set! ed (string-append (substring t 0 c) (substring t e)))
             (ts-dirty?-set! ts #t)))
          ((and (eq? key 'ctrl-u) (ts-shell-mode ts) (= (string-length (ed-text ed)) 0))
           (ts-shell-mode-set! ts #f) (ts-dirty?-set! ts #t))
          ((eq? key 'ctrl-u)
           (let ((t (ed-text ed)) (s (editor-line-start ed)) (c (ed-cursor ed)))
             (ed-text-set! ed (string-append (substring t 0 s) (substring t c)))
             (ed-cursor-set! ed s)
             (ts-dirty?-set! ts #t)))
          ((eq? key 'alt-up)
           (tui-dequeue-to-editor! ts))
          ((alt-digit key) => (lambda (n) (tui-use-favourite! ts n)))
          ((and (memq key '(up down)) (pair? (tui-completions ts)))
           (tui-completion-move! ts (tui-completions ts) (if (eq? key 'up) -1 1)))
          ((eq? key 'up)
           (cond
             ((and (= (string-length (ed-text ed)) 0) (tui-has-queued? ts))
              (tui-dequeue-to-editor! ts))
             ((= (editor-line-start ed) 0)
              (tui-history! ts editor-history-prev!))
             (else
              (ed-cursor-set! ed (max 0 (- (editor-line-start ed) 1)))
              (ts-dirty?-set! ts #t))))
          ;; Down in an empty prompt that is not walking its history: the jobs, if there are any
          ((and (eq? key 'down) (= (string-length (ed-text ed)) 0) (< (ed-hist-idx ed) 0)
                (not (ts-shell-mode ts)) (pair? (tui-jobs-list ts)))
           (tui-open-jobs-panel! ts))
          ((eq? key 'down)
           (let ((le (editor-line-end ed)))
             (if (= le (string-length (ed-text ed)))
                 (tui-history! ts editor-history-next!)
                 (ed-cursor-set! ed (min (string-length (ed-text ed)) (+ le 1)))))
           (ts-dirty?-set! ts #t))
          ((string? key)
           (tui-clear-selection! ts)
           (editor-insert! ed key)
           (tui-absorb-shell-prefix! ts)
           (ts-dirty?-set! ts #t)))))))

;;; Incremental VT/CSI/SGR-mouse/bracketed-paste input parser

(define (parse-sgr-mouse seq)
  ;; seq is "<btn;x;yM" or "<btn;x;ym"
  (let* ((len (string-length seq))
         (last-ch (string-ref seq (- len 1)))
         (parts (string-split (substring seq 1 (- len 1)) ";")))
    (if (= (length parts) 3)
        (let ((b (string->number (car parts)))
              (x (string->number (cadr parts)))
              (y (string->number (caddr parts))))
          (if (and b x y)
              (vector b (- x 1) (- y 1) (char=? last-ch #\m))
              #f))
        #f)))

(define (tui-drain-input! ts)
  (let loop ()
    (let ((buf (ts-in-buf ts)))
      (when (> (string-length buf) 0)
        (if (ts-paste-mode? ts)
            (let ((end-idx (str-index-of buf "\x1b[201~")))
              (if end-idx
                  (let ((pasted (string-append (ts-paste-buf ts) (substring buf 0 end-idx))))
                    (ts-paste-mode?-set! ts #f)
                    (ts-paste-buf-set! ts "")
                    (ts-in-buf-set! ts (substring buf (+ end-idx 6)))
                    (let ((norm (str-replace-all (str-replace-all pasted "\r\n" "\n") "\r" "\n")))
                      (cond
                        ((ts-secret ts)
                         (tui-handle-secret-key! ts (str-replace-all norm "\n" "")))
                        ((or (ts-jobs-panel ts) (ts-settings ts)) #f)
                        ((ts-model-panel ts)
                         (tui-handle-model-panel-key! ts (str-replace-all norm "\n" " ")))
                        ((ts-picker ts)
                         (tui-handle-picker-key! ts (str-replace-all norm "\n" " ")))
                        (else
                         (let ((image (and (not (ts-shell-mode ts)) (not (ts-login-session ts))
                                           (pasted-image-path norm))))
                           (if image
                               (tui-attach-image! ts image)
                               (begin
                                 (editor-insert! (ts-editor ts) (tui-fold-paste! ts norm))
                                 (tui-absorb-shell-prefix! ts))))
                         (ts-dirty?-set! ts #t))))
                    (loop))
                  ;; Keep trailing partial \x1b[201~ in in-buf
                  (let ((keep (min 5 (string-length buf))))
                    (when (> (string-length buf) keep)
                      (ts-paste-buf-set! ts (string-append (ts-paste-buf ts)
                                                           (substring buf 0 (- (string-length buf) keep))))
                      (ts-in-buf-set! ts (substring buf (- (string-length buf) keep)))))))
            (let* ((len (string-length buf))
                   (b0 (char->integer (string-ref buf 0))))
              (cond
                ;; ESC sequence
                ((= b0 27)
                 (cond
                   ((= len 1)
                    ;; Wait up to 25ms to distinguish bare Esc from escape prefix
                    (unless (ts-esc-pending-ms ts)
                      (ts-esc-pending-ms-set! ts (+ (now-ms) 25))))
                   ((char=? (string-ref buf 1) #\[)
                    ;; CSI sequence: wait until final byte 0x40..0x7E
                    (let scan ((j 2))
                      (cond
                        ((>= j len) #f) ;; incomplete CSI, wait for more bytes
                        ((let ((c (char->integer (string-ref buf j)))) (and (>= c #x40) (<= c #x7e)))
                         (let* ((csi (substring buf 2 (+ j 1)))
                                (rest (substring buf (+ j 1))))
                           (ts-in-buf-set! ts rest)
                           (ts-esc-pending-ms-set! ts #f)
                           (cond
                             ((string=? csi "200~")
                              (ts-paste-mode?-set! ts #t) (ts-paste-buf-set! ts ""))
                             ((string=? csi "I") (tui-handle-key! ts 'focus-in))
                             ((string=? csi "O") (tui-handle-key! ts 'focus-out))
                             ((str-prefix? "<" csi)
                              (let ((m (parse-sgr-mouse csi)))
                                (when m
                                  (tui-handle-mouse! ts (vector-ref m 0) (vector-ref m 1)
                                                     (vector-ref m 2) (vector-ref m 3)))))
                             ((string=? csi "A") (tui-handle-key! ts 'up))
                             ((string=? csi "B") (tui-handle-key! ts 'down))
                             ((string=? csi "C") (tui-handle-key! ts 'right))
                             ((string=? csi "D") (tui-handle-key! ts 'left))
                             ((or (string=? csi "H") (string=? csi "1~")) (tui-handle-key! ts 'home))
                             ((or (string=? csi "F") (string=? csi "4~")) (tui-handle-key! ts 'end))
                             ((string=? csi "3~") (tui-handle-key! ts 'delete))
                             ((string=? csi "5~") (tui-handle-key! ts 'page-up))
                             ((string=? csi "6~") (tui-handle-key! ts 'page-down))
                             ((or (string=? csi "1;5D") (string=? csi "1;3D")) (tui-handle-key! ts 'word-left))
                             ((or (string=? csi "1;5C") (string=? csi "1;3C")) (tui-handle-key! ts 'word-right))
                             ((string=? csi "1;3A") (tui-handle-key! ts 'alt-up))
                             ((string=? csi "1;3B") (tui-handle-key! ts 'alt-down))
                             ((or (string=? csi "13;2u") (string=? csi "13;5u") (string=? csi "27;2;13~"))
                              (tui-handle-key! ts 'newline))
                             ((or (string=? csi "13;3u") (string=? csi "27;3;13~"))
                              (tui-handle-key! ts 'alt-enter))
                             (else #f))
                           (loop)))
                        (else (scan (+ j 1))))))
                   ((char=? (string-ref buf 1) #\O)
                    (when (>= len 3)
                      (let ((c2 (string-ref buf 2)))
                        (ts-in-buf-set! ts (substring buf 3))
                        (ts-esc-pending-ms-set! ts #f)
                        (case c2
                          ((#\H) (tui-handle-key! ts 'home))
                          ((#\F) (tui-handle-key! ts 'end))
                          ((#\A) (tui-handle-key! ts 'up))
                          ((#\B) (tui-handle-key! ts 'down))
                          ((#\C) (tui-handle-key! ts 'right))
                          ((#\D) (tui-handle-key! ts 'left)))
                        (loop))))
                   (else
                    ;; Alt+key
                    (let ((c1 (string-ref buf 1)))
                      (ts-in-buf-set! ts (substring buf 2))
                      (ts-esc-pending-ms-set! ts #f)
                      (cond
                        ((or (char=? c1 #\return) (char=? c1 #\newline)) (tui-handle-key! ts 'alt-enter))
                        ((or (char=? c1 #\backspace) (= (char->integer c1) 127)) (tui-handle-key! ts 'ctrl-w))
                        ((or (char=? c1 #\b) (char=? c1 #\B)) (tui-handle-key! ts 'word-left))
                        ((or (char=? c1 #\f) (char=? c1 #\F)) (tui-handle-key! ts 'word-right))
                        ((or (char=? c1 #\d) (char=? c1 #\D)) (tui-handle-key! ts 'alt-d))
                        ((or (char=? c1 #\t) (char=? c1 #\T)) (tui-handle-key! ts 'alt-t))
                        ((and (char>=? c1 #\1) (char<=? c1 #\9))
                         (tui-handle-key! ts (string->symbol (string-append "alt-" (string c1)))))
                        ((or (char=? c1 #\o) (char=? c1 #\O)) (tui-handle-key! ts 'alt-o))
                        ((or (char=? c1 #\r) (char=? c1 #\R)) (tui-handle-key! ts 'alt-r))
                        ((or (char=? c1 #\h) (char=? c1 #\H)) (tui-handle-key! ts 'alt-h))
                        ((or (char=? c1 #\l) (char=? c1 #\L)) (tui-handle-key! ts 'alt-l)))
                      (loop)))))
                ;; Control bytes
                ((= b0 3)  (ts-in-buf-set! ts (substring buf 1)) (tui-handle-key! ts 'ctrl-c) (loop))
                ((= b0 4)  (ts-in-buf-set! ts (substring buf 1)) (tui-handle-key! ts 'ctrl-d) (loop))
                ((= b0 1)  (ts-in-buf-set! ts (substring buf 1)) (tui-handle-key! ts 'home) (loop))
                ((= b0 5)  (ts-in-buf-set! ts (substring buf 1)) (tui-handle-key! ts 'end) (loop))
                ((= b0 6)  (ts-in-buf-set! ts (substring buf 1)) (tui-handle-key! ts 'ctrl-f) (loop))
                ((= b0 7)  (ts-in-buf-set! ts (substring buf 1)) (tui-handle-key! ts 'ctrl-g) (loop))
                ((= b0 9)  (ts-in-buf-set! ts (substring buf 1)) (tui-handle-key! ts 'tab) (loop))
                ((= b0 10) (ts-in-buf-set! ts (substring buf 1)) (tui-handle-key! ts 'newline) (loop))
                ((= b0 11) (ts-in-buf-set! ts (substring buf 1)) (tui-handle-key! ts 'ctrl-k) (loop))
                ((= b0 12) (ts-in-buf-set! ts (substring buf 1)) (tui-handle-key! ts 'ctrl-l) (loop))
                ((= b0 13) (ts-in-buf-set! ts (substring buf 1)) (tui-handle-key! ts 'enter) (loop))
                ((= b0 15) (ts-in-buf-set! ts (substring buf 1)) (tui-handle-key! ts 'ctrl-o) (loop))
                ((= b0 19) (ts-in-buf-set! ts (substring buf 1)) (tui-handle-key! ts 'ctrl-s) (loop))
                ((= b0 20) (ts-in-buf-set! ts (substring buf 1)) (tui-handle-key! ts 'ctrl-t) (loop))
                ((= b0 21) (ts-in-buf-set! ts (substring buf 1)) (tui-handle-key! ts 'ctrl-u) (loop))
                ((= b0 22) (ts-in-buf-set! ts (substring buf 1)) (tui-handle-key! ts 'ctrl-v) (loop))
                ((= b0 23) (ts-in-buf-set! ts (substring buf 1)) (tui-handle-key! ts 'ctrl-w) (loop))
                ((or (= b0 127) (= b0 8))
                 (ts-in-buf-set! ts (substring buf 1)) (tui-handle-key! ts 'backspace) (loop))
                ((< b0 32)
                 (ts-in-buf-set! ts (substring buf 1)) (loop))
                ;; UTF-8 printable character
                (else
                 (let ((need (cond ((< b0 #x80) 1)
                                   ((= (bitwise-and b0 #xe0) #xc0) 2)
                                   ((= (bitwise-and b0 #xf0) #xe0) 3)
                                   ((= (bitwise-and b0 #xf8) #xf0) 4)
                                   (else 1))))
                   (when (>= len need)
                     (let ((ch (substring buf 0 need)))
                       (ts-in-buf-set! ts (substring buf need))
                       (tui-handle-key! ts ch)
                       (loop))))))))))))

;;; ---------------------------------------------------------------------------
;;; Main TUI poll(2) event loop
;;; ---------------------------------------------------------------------------

(define (tui-compute-timeout-ms ts)
  (let ((now (now-ms))
        (best #f))
    (define (add-deadline! t)
      (when t
        (let ((d (max 0 (- t now))))
          (set! best (if best (min best d) d)))))
    (when (ts-esc-pending-ms ts) (add-deadline! (ts-esc-pending-ms ts)))
    (when (ts-flash-until-ms ts)
      (when (ts-flash-msg ts) (add-deadline! (ts-flash-until-ms ts))))
    (when (not (= (ts-sel-autoscroll-dir ts) 0)) (add-deadline! (+ now 50)))
    (when (or (memq (ts-phase ts) '(streaming tool shell)) (ts-picker ts))
      (add-deadline! (ts-sp-next-ms ts)))
    (when (ts-model-panel ts) (add-deadline! (+ now 10000)))
    (when (> (cdr (ts-jobs ts)) 0) (add-deadline! (+ now 1000)))
    (when (ts-jobs-panel ts) (add-deadline! (+ now 500)))
    (when (ts-away ts) (add-deadline! (+ now 100)))
    (when (tui-snap-busy? ts) (add-deadline! (+ now 50)))
    (when (or (mp-slider-moving? (ts-model-panel ts))
              (tp-slider-moving? (ts-thinking-panel ts)))
      (add-deadline! (+ now 40)))
    (when (and (ts-model-panel ts) (pair? (mp-catalog-jobs (ts-model-panel ts))))
      (add-deadline! (+ now 100)))
    (when (ts-login-session ts)
      (add-deadline! (+ now 200)))
    (when (ts-tool-job ts)
      (add-deadline! (min (+ now 100) (sj-deadline-ms (car (ts-tool-job ts))))))
    (if best (max 5 best) -1)))

(define (tui-tick-async! ts)
  (let ((now (now-ms)))
    ;; Disambiguate bare Esc after 25ms
    (when (and (ts-esc-pending-ms ts) (>= now (ts-esc-pending-ms ts)))
      (ts-esc-pending-ms-set! ts #f)
      (when (string=? (ts-in-buf ts) "\x1b")
        (ts-in-buf-set! ts "")
        (tui-handle-key! ts 'esc)))
    ;; Notes that have had their time
    (when (and (ts-flash-msg ts) (>= now (ts-flash-until-ms ts)))
      (tui-flash-settle! ts))
    ;; Selection drag edge auto-scroll
    (when (and (ts-sel-press? ts) (not (= (ts-sel-autoscroll-dir ts) 0)))
      (tui-scroll-by! ts (ts-sel-autoscroll-dir ts))
      (tui-update-sel-focus! ts (tui-screen->content-pt ts (ts-sel-drag-x ts) (ts-sel-drag-y ts))))
    ;; Spinner animation tick
    (when (and (or (memq (ts-phase ts) '(streaming tool shell)) (ts-picker ts))
               (>= now (ts-sp-next-ms ts)))
      (ts-sp-frame-idx-set! ts (+ (ts-sp-frame-idx ts) 1))
      (ts-sp-next-ms-set! ts (+ now (max 40 (ts-sp-interval ts))))
      (ts-dirty?-set! ts #t))
    ;; A model list older than five minutes is refetched, but only while the picker is open.
    (tui-refresh-catalogs! ts #f)
    ;; Animated thinking slider frames (only while high/xhigh/max panel is open)
    (when (or (mp-slider-moving? (ts-model-panel ts))
              (tp-slider-moving? (ts-thinking-panel ts)))
      (ts-dirty?-set! ts #t))
    ;; Background model catalog refresh jobs for open /models panel
    (when (and (ts-model-panel ts) (pair? (mp-catalog-jobs (ts-model-panel ts))))
      (let* ((mp (ts-model-panel ts))
             (sel (mp-selected-model mp))
             (added '())
             (still '()))
        (for-each
         (lambda (cj)
           (let ((res (catalog-job-pump! cj)))
             (if res
                 (set! added (append added res))
                 (set! still (cons cj still)))))
         (mp-catalog-jobs mp))
        (mp-catalog-jobs-set! mp (reverse still))
        (when (pair? added)
          (let ((merged (dedup-models (append (mp-all mp) added))))
            (mp-all-set! mp merged)
            (mp-refilter! mp sel)
            (ts-dirty?-set! ts #t)))
        (when (null? (mp-catalog-jobs mp))
          (mp-status-text-set! mp "Model catalogs refreshed.")
          (mp-status-color-set! mp 'success)
          (ts-dirty?-set! ts #t))))
    ;; Non-blocking OAuth loopback callback listener
    (when (ts-login-session ts)
      (let* ((ls (ts-login-session ts))
             (res (login-poll-oauth! ls)))
        (when res
          (ts-login-session-set! ts #f)
          (tui-append-item! ts (vector 'notice (cdr res) (eq? (car res) 'error)))
          (when (eq? (car res) 'ok)
            (tui-flash! ts (string-append "logged in · " (ls-provider ls)) 2200)))))
    ;; Active LLM stream
    (when (and (eq? (ts-phase ts) 'streaming) (ts-stream ts))
      (let ((ps (ts-stream ts)))
        (when (prov-pump! ps)
          (let* ((res (prov-stream-result ps))
                 (ss (ts-session ts)))
            (ts-stream-set! ts #f)
            (cond
              ;; HTTP 400 rollback on edited transcript
              ((and (not (cdr (assoc 'ok? res)))
                    (= (cdr (assoc 'status res)) 400)
                    (not (ts-reverted-once? ts))
                    (> (vector-length (ss-prev-items-vec ss)) 0))
               (ts-reverted-once?-set! ts #t)
               (ss-items-vec-set! ss (ss-prev-items-vec ss))
               (session-write-transcript! ss)
               (tui-append-item! ts (vector 'notice "API rejected edited transcript.json (HTTP 400); reverted automatically and retrying." #t))
               (tui-start-llm-turn! ts))
              ;; refused as too long: start over from a pointer to the record, and ask again
              ((and (not (cdr (assoc 'ok? res)))
                    (too-long-refusal? (cdr (assoc 'status res)) (cdr (assoc 'error res)))
                    (tui-start-over-and-say! ts ss))
               (tui-start-llm-turn! ts))
              ((not (cdr (assoc 'ok? res)))
               (tui-append-item! ts (vector 'notice (cdr (assoc 'error res)) #t))
               (ts-phase-set! ts 'idle))
              (else
               (let ((text (cdr (assoc 'text res)))
                     (thinking (cdr (assoc 'thinking res)))
                     (tcs (cdr (assoc 'tool-calls res)))
                     (usage (cdr (assoc 'usage res))))
                 (session-record-usage! ss usage)
                 (tui-run-call-end! ts usage)
                 (session-append-assistant! ss text thinking tcs)
                 (ts-dirty?-set! ts #t)
                 (if (pair? tcs)
                     (begin
                       (ts-pending-tcs-set! ts tcs)
                       (ts-tool-results-set! ts '())
                       (tui-start-next-tool! ts))
                     ;; No tool calls: deliver steering, then a follow-up; else the run is over
                     (cond
                       ((pair? (ts-steer-queue ts))
                        (tui-deliver-steering! ts))
                       ((pair? (ts-followup-queue ts))
                        (let ((next-msg (car (ts-followup-queue ts))))
                          (ts-followup-queue-set! ts (cdr (ts-followup-queue ts)))
                          (tui-send-user! ts ss next-msg)
                          (tui-start-llm-turn! ts)))
                       (else
                        (ts-phase-set! ts 'idle)))))))))))
    ;; Active shell tool job
    (when (and (eq? (ts-phase ts) 'tool) (ts-tool-job ts))
      (let* ((sj (car (ts-tool-job ts)))
             (it (cdr (ts-tool-job ts)))
             (done? (shell-job-pump! sj)))
        (vector-set! it 6 (tui-shown-output ts sj))
        (ts-dirty?-set! ts #t)
        (when done?
          (let* ((ss (ts-session ts))
                 (code (or (sj-exit-code sj) 0))
                 (err? (or (not (= code 0)) (sj-timed-out? sj)))
                 (formatted (shell-job-format-result sj (ss-dir ss) (ss-cmd-seq ss))))
            (vector-set! it 5 (if err? 'error 'success))
            (vector-set! it 7 err?)
            (vector-set! it 9 (- (now-ms) (sj-start-ms sj)))
            (vector-set! it 10 (if (sj-timed-out? sj) 'timeout code))
            (ts-tool-results-set! ts (cons (cons (sj-call-id sj) formatted) (ts-tool-results ts)))
            (ts-tool-job-set! ts #f)
            (tui-jobs-look-now! ts)
            (when (and (tui-changes-on? ts) (not (tui-snap-busy? ts)))
              (tui-snap-start! ts 'after it (vcs-snapshot-command (ts-vcs ts))))
            (tui-start-next-tool! ts)))))
    ;; A command you ran yourself (! or !!)
    (when (and (eq? (ts-phase ts) 'shell) (ts-tool-job ts))
      (let* ((sj (car (ts-tool-job ts)))
             (it (cdr (ts-tool-job ts)))
             (done? (shell-job-pump! sj)))
        (vector-set! it 6 (tui-shown-output ts sj))
        (ts-dirty?-set! ts #t)
        (when done?
          (let* ((code (or (sj-exit-code sj) 0))
                 (err? (or (not (= code 0)) (sj-timed-out? sj))))
            (vector-set! it 5 (if err? 'error 'success))
            (vector-set! it 7 err?)
            (vector-set! it 9 (- (now-ms) (sj-start-ms sj)))
            (vector-set! it 10 (if (sj-timed-out? sj) 'timeout code))
            (ts-tool-job-set! ts #f)
            (tui-jobs-look-now! ts)
            (tui-changes-forget! ts #f)
            (ts-phase-set! ts 'idle)
            (unless (string=? (vector-ref it 2) "!!")
              (handle-exceptions exn
                (tui-append-item! ts (vector 'notice (format "Not added to the transcript: ~A" exn) #t))
                (let ((ss (tui-ensure-session! ts)))
                  (tui-take-up-edit! ts ss)       ; the command may have been an edit of the transcript
                  (ss-cmd-seq-set! ss (+ (ss-cmd-seq ss) 1))
                  (session-append-user! ss
                                        (string-append "I ran this myself:\n```\n$ " (sj-command sj) "\n"
                                                       (shell-job-format-result sj (ss-dir ss) (ss-cmd-seq ss))
                                                       "\n```")
                                        #f))))
            (when (tui-has-queued? ts) (tui-dequeue-to-editor! ts))))))
    (tui-changes-tick! ts)
    (tui-asks-tick! ts now)
    (when (ts-jobs-panel ts) (ts-dirty?-set! ts #t))
    ;; The model stopped: close the run with its line
    (when (and (ts-run ts) (eq? (ts-phase ts) 'idle))
      (tui-run-end! ts #f))
    (tui-jobs-tick! ts now)))

(define (tui-main cfg)
  (unless (tty-isatty?)
    (fprintf (current-error-port) "collar: interactive mode requires a TTY (use -p '<prompt>' for headless mode)\n")
    (exit 1))
  (tty-enter-raw!)
  (tty-set-alt-active! #t)
  (let* ((winch-fd (sigwinch-init!))
         (sz (tty-size))
         (branch (fast-git-branch))
         (ts (tui-state-new cfg (car sz) (cdr sz) branch))
         (max-fds 32)
         (fds (make-s32vector max-fds -1))
         (evs (make-s32vector max-fds POLLIN))
         (revs (make-s32vector max-fds 0)))
    ;; Enter alt screen & paint frame 0 immediately in one synchronized burst
    (handle-exceptions exn
      (begin
        (tui-close-panels! ts)
        (tui-cancel-active! ts)
        (tty-leave-raw!)
        (fprintf (current-error-port) "collar: fatal UI error: ~A\n" exn)
        1)
      (begin
        (tty-write-all (string-append TERM-ENTER-ALT TERM-NO-AUTOWRAP TERM-BRACKET-ON
                                      TERM-FOCUS-ON (tui-mouse-enable-seq)
                                      "\x1b[2J\x1b[H" TERM-CURSOR-HIDE))
        ;; -c / --continue [id] reopen a session; --resume without an id asks which
        (let ((r (cfg-resume cfg)))
          (cond ((eq? r 'pick) (tui-open-resume-picker! ts))
                (r (let ((dir (session-find (if (string? r) r #t))))
                     (if dir
                         (tui-resume! ts dir)
                         (tui-append-item! ts (vector 'notice "No session to continue." #t)))))))
        (tui-render-frame! ts)
        ;; Event loop
        (let loop ()
          (unless (ts-quit? ts)
            (let ((nfds 0))
              (define (add-poll-fd! fd)
                (when (and (>= fd 0) (< nfds max-fds))
                  (s32vector-set! fds nfds fd)
                  (s32vector-set! evs nfds POLLIN)
                  (set! nfds (+ nfds 1))))
              ;; fd 0: stdin, unless another program has the terminal and its keys
              (unless (ts-away ts) (add-poll-fd! 0))
              ;; SIGWINCH self-pipe
              (add-poll-fd! winch-fd)
              ;; Active LLM SSE fd
              (when (ts-stream ts)
                (add-poll-fd! (ps-fd (ts-stream ts))))
              ;; Active shell child fd
              (when (ts-tool-job ts)
                (add-poll-fd! (sj-fd (car (ts-tool-job ts)))))
              ;; A question to the version control about what a command changed
              (when (tui-snap-busy? ts)
                (add-poll-fd! (sj-fd (vector-ref (ts-snap ts) 1))))
              ;; Active OAuth callback listener fd
              (when (ts-login-session ts)
                (add-poll-fd! (ls-listen-fd (ts-login-session ts))))
              ;; Background model catalog fetch fds
              (when (ts-model-panel ts)
                (for-each (lambda (cj) (add-poll-fd! (cj-fd cj)))
                          (mp-catalog-jobs (ts-model-panel ts))))
              (let ((to (tui-compute-timeout-ms ts)))
                (sys-poll fds evs revs nfds to))
              ;; Drain stdin only when poll reports input or hangup
              (when (and (not (ts-away ts))
                         (not (= (bitwise-and (s32vector-ref revs 0) (bitwise-ior POLLIN POLLHUP)) 0)))
                (let read-in ()
                  (let ((chunk (fd-read-nb 0 4096)))
                    (cond
                      ((not chunk) (ts-quit?-set! ts #t))
                      ((> (string-length chunk) 0)
                       (ts-in-buf-set! ts (string-append (ts-in-buf ts) chunk))
                       (read-in))))))
              (tui-drain-input! ts)
              ;; Handle resize
              (when (sigwinch-drain!)
                (let ((nsz (tty-size)))
                  (ts-cols-set! ts (car nsz))
                  (ts-rows-set! ts (cdr nsz))
                  (ts-dirty?-set! ts #t)))
              ;; Tick async streams, shell tool, spinner, catalog refreshes, OAuth & timers
              (tui-tick-async! ts)
              (tui-away-tick! ts)
              ;; Paint if dirty, and if the screen is ours
              (when (and (ts-dirty? ts) (not (ts-quit? ts)) (not (ts-away ts)))
                (tui-render-frame! ts))
              (loop))))
        ;; Clean shutdown
        (tui-close-panels! ts)
        (tui-cancel-active! ts)
        (tty-leave-raw!)
        ;; A job outlives the session that started it. Say so, once, where it will be read.
        (let* ((session (tui-jobs-session ts))
               (n (if session (handle-exceptions _ 0 (car (jobs-status session 'leave))) 0)))
          (when (> n 0)
            (fprintf (current-error-port) "collar: ~A still running (collar jobs -a)\n"
                     (if (= n 1) "1 job" (string-append (number->string n) " jobs")))))
        0))))
