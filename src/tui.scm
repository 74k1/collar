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

(define TERM-ENTER-ALT    "\x1b[22;2t\x1b[?1049h")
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
(define TERM-KITTY-ON     "\x1b[>1u")
(define TERM-KITTY-OFF    "\x1b[<u")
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

;; OSC 7 current working directory reporting (zero subprocesses via gethostname(2)).
(define (tui-osc7-seq)
  (let ((host (terminal-label (sys-hostname)))
        (cwd (terminal-label (current-directory))))
    (string-append "\x1b]7;file://" host (url-encode-path cwd) "\x1b\\")))

(define (url-encode-path s)
  (let ((len (string-length s))
        (hex "0123456789ABCDEF"))
    (define (safe-byte? b)
      (or (and (>= b 65) (<= b 90))
          (and (>= b 97) (<= b 122))
          (and (>= b 48) (<= b 57))
          (= b 47) (= b 45) (= b 95) (= b 46) (= b 126) (= b 58)))
    ;; Fast path: zero allocations when path needs no escaping (typical ASCII paths).
    (let scan ((i 0))
      (cond
        ((>= i len) s)
        ((safe-byte? (char->integer (string-ref s i))) (scan (+ i 1)))
        (else
         (let loop ((j i) (acc (if (> i 0) (list (substring s 0 i)) '())))
           (if (>= j len)
               (string-concat-rev acc)
               (let* ((c (string-ref s j))
                      (b (char->integer c)))
                 (if (safe-byte? b)
                     (loop (+ j 1) (cons (string c) acc))
                     (loop (+ j 1)
                           (cons (string #\% (string-ref hex (quotient b 16))
                                         (string-ref hex (modulo b 16)))
                                 acc)))))))))))

(define (tui-enter-alt-seq cfg)
  (images-forget!)
  (let ((kitty? (cfg-kitty-keys? cfg)))
    (tty-set-kitty-active! kitty?)
    (string-append TERM-ENTER-ALT TERM-NO-AUTOWRAP TERM-BRACKET-ON
                   TERM-FOCUS-ON (tui-mouse-enable-seq)
                   (if kitty? TERM-KITTY-ON "")
                   (tui-osc7-seq)
                   "\x1b[2J\x1b[H" TERM-CURSOR-HIDE)))

;; OSC 9;4 terminal tab progress bar: 'clear | 'indeterminate | 'paused | 'error
(define (tui-emit-progress! ts state)
  (let ((cfg (ts-cfg ts)))
    (when (not (eq? state (ts-progress-state ts)))
      (ts-progress-state-set! ts state)
      (when (or (cfg-progress? cfg) (eq? state 'clear))
        (let ((code (case state
                      ((indeterminate) "3;0")
                      ((paused)        "4;0")
                      ((error)         "2;100")
                      (else            "0;0"))))
          (tty-set-progress-active! (not (eq? state 'clear)))
          (tty-write-all (string-append "\x1b]9;4;" code "\x1b\\")))))))

;; BEL and desktop notification (OSC 777 / OSC 9 / Kitty OSC 99), respecting focus state.
(define (tui-alert! ts title body)
  (let* ((cfg (ts-cfg ts))
         (focused? (ts-focused? ts))
         (fire? (lambda (mode)
                  (or (string=? mode "always")
                      (and (string=? mode "unfocused") (not focused?)))))
         (t (terminal-label title))
         (b (terminal-label body)))
    (when (fire? (cfg-bell cfg))
      (tty-write-all "\x07"))
    (when (fire? (cfg-notify cfg))
      (cond
        ((nonempty-env "KITTY_WINDOW_ID")
         (tty-write-all (string-append "\x1b]99;i=1:d=0;" t "\x1b\\"
                                       "\x1b]99;i=1:d=1:p=body;" b "\x1b\\")))
        ((or (nonempty-env "ITERM_SESSION_ID") (nonempty-env "WT_SESSION"))
         (tty-write-all (string-append "\x1b]9;" t (if (> (string-length b) 0) (string-append ": " b) "") "\x1b\\")))
        (else
         (tty-write-all (string-append "\x1b]777;notify;" (str-replace-all t ";" ":") ";" b "\x1b\\")))))))

;; The first line of the newest item of kind, in plain words: what a notification shows of
;; an answer or an error. Markdown's ** and ` are left out.
(define (tui-last-line ts kind)
  (let loop ((its (reverse (ts-items ts))))
    (cond
      ((null? its) "")
      ((and (eq? (vector-ref (car its) 0) kind) (string? (vector-ref (car its) 1))
            (find (lambda (l) (> (string-length (str-trim l)) 0)) (str-split-lines (vector-ref (car its) 1))))
       => (lambda (l) (one-line-summary (str-replace-all (str-replace-all l "**" "") "`" "") 120)))
      (else (loop (cdr its))))))

;; OSC 22 mouse pointer shape over interactive handles and scrollbar.
(define (tui-set-pointer! ts pointer?)
  (when (not (eq? pointer? (ts-pointer? ts)))
    (ts-pointer?-set! ts pointer?)
    (tty-set-pointer-active! pointer?)
    (tty-write-all (if pointer? "\x1b]22;pointer\x1b\\" "\x1b]22;\x1b\\"))))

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

;;; ---------------------------------------------------------------------------
;;; Images in answers
;;; ---------------------------------------------------------------------------
;; A line of an answer that is only ![alt](path) shows the image, with the path under
;; it, when the terminal draws kitty graphics by placeholder cells. Elsewhere, and for
;; a file it cannot show, there is only the path, as a link. PNG is sent as it is; SVG
;; is drawn by rsvg-convert or resvg first, if one is on PATH.

(define *image-max-file-bytes* 16777216)
(define *shown-images* '())     ; ((key . #(state id png dims box job)) ...)
(define *image-next-id* 1)
(define *images-version* 0)     ; changes when an image draws differently
(define *image-out* '())        ; for the terminal before the next frame, the last first
(define *terminal-images?* 'unknown)

;; Ghostty and kitty draw placeholder cells; a multiplexer in between does not pass
;; the images on.
(define (terminal-shows-images?)
  (when (eq? *terminal-images?* 'unknown)
    (set! *terminal-images?*
      (and (not (or (get-environment-variable "TMUX") (get-environment-variable "STY")
                    (get-environment-variable "ZELLIJ")))
           (let ((term (or (get-environment-variable "TERM") "")))
             (or (equal? (get-environment-variable "TERM_PROGRAM") "ghostty")
                 (string=? term "xterm-ghostty")
                 (string=? term "xterm-kitty")
                 (and (nonempty-env "KITTY_WINDOW_ID") #t))))))
  *terminal-images?*)

(define (png-bytes? s)
  (and (>= (string-length s) 8) (string=? (substring s 0 8) "\x89PNG\r\n\x1a\n")))

;; The line under an image: what the answer calls it, and the file as a link.
(define (image-caption alt target path note inner)
  (let* ((alt (if (and (> (string-length alt) 0) (not (string=? alt target)))
                  (string-append (truncate-to-width (terminal-label alt) (quotient inner 2) "…") "  ")
                  ""))
         (note (if note (string-append " (" note ")") ""))
         (label (theme-fg 'teal (truncate-to-width (terminal-label target)
                                                   (max 1 (- inner (visible-width alt) (visible-width note)))
                                                   "…"))))
    (truncate-to-width
     (string-append (theme-fg 'dim alt)
                    (if path
                        (string-append "\x1b]8;;file://" (terminal-label (sys-hostname)) (url-encode-path path)
                                       "\x07" label "\x1b]8;;\x07")
                        (osc8-link target label))
                    (theme-fg 'dim note))
     inner "")))

;; A new entry for the file: its bytes when it is a PNG, a converter at work when it is
;; an SVG, else failed.
(define (image-entry-new! key path size)
  (let* ((svg? (string-ci=? (or (pathname-extension path) "") "svg"))
         (png (and (not svg?) (<= size *image-max-file-bytes*)
                   (handle-exceptions _ #f (read-file-string path))))
         (argv (and svg?
                    (cond ((find-in-path "rsvg-convert") => (lambda (b) (list b path)))
                          ((find-in-path "resvg") => (lambda (b) (list b "-c" path)))
                          (else #f))))
         (p (and argv (proc-spawn argv '() #f #f)))
         (e (vector (cond (p 'converting) ((and png (png-bytes? png)) 'ready) (else 'failed))
                    *image-next-id*
                    (and png (png-bytes? png) png)
                    (and png (png-bytes? png) (image-dimensions png))
                    #f
                    (and p (make-catalog-job "image" 'image (vector-ref p 0) (vector-ref p 1)
                                             #f '() (+ (now-ms) 10000) #f)))))
    (set! *image-next-id* (+ *image-next-id* 1))
    (set! *shown-images* (cons (cons key e) *shown-images*))
    e))

;; The rows an image line of an answer draws, inner columns wide.
(define (image-rows alt target inner)
  (let* ((path (image-target-path target))
         (file? (and path (handle-exceptions _ #f (regular-file? path))))
         (caption (lambda (note) (list (image-caption alt target (and file? path) note inner)))))
    (cond
      ((not path) (caption #f))
      ((not file?) (caption "not found"))
      ((not (terminal-shows-images?)) (caption #f))
      (else
       (let* ((size (handle-exceptions _ #f (file-size path)))
              (mtime (handle-exceptions _ #f (file-modification-time path)))
              (key (and size mtime (string-append path "\x00" (number->string size) "\x00"
                                                  (number->string mtime))))
              (e (and key (or (alist-ref key *shown-images* string=?) (image-entry-new! key path size)))))
         (if (not (and e (eq? (vector-ref e 0) 'ready)))
             (caption #f)
             (let* ((id (vector-ref e 1))
                    (dims (vector-ref e 3))
                    (cell (or (tty-cell-pixels) '(10 . 20)))
                    (box (image-box (car dims) (cdr dims) (car cell) (cdr cell) inner
                                    (min *image-max-rows* (max 4 (- (cdr (tty-size)) 8))))))
               (when (vector-ref e 2)
                 (set! *image-out* (cons (kitty-image-transmit id (vector-ref e 2)) *image-out*))
                 (vector-set! e 2 #f))
               (unless (equal? box (vector-ref e 4))
                 (set! *image-out* (cons (kitty-image-place id (car box) (cdr box)) *image-out*))
                 (vector-set! e 4 box))
               (append (map (lambda (r) (string-append CC-SKIP r))
                            (image-placeholder-rows id (car box) (cdr box)))
                       (caption #f)))))))))

;; Read what the converters printed. -> #t when an image became ready or failed.
(define (images-pump!)
  (let loop ((es *shown-images*) (changed? #f))
    (if (null? es)
        changed?
        (let* ((e (cdar es))
               (out (and (vector-ref e 5) (cj-pump-output! (vector-ref e 5)))))
          (when out
            (vector-set! e 5 #f)
            (if (and (png-bytes? out) (<= (string-length out) *image-max-file-bytes*) (image-dimensions out))
                (begin (vector-set! e 0 'ready) (vector-set! e 2 out) (vector-set! e 3 (image-dimensions out)))
                (vector-set! e 0 'failed)))
          (loop (cdr es) (or changed? (and out #t)))))))

(define (images-pending?)
  (any (lambda (kv) (vector-ref (cdr kv) 5)) *shown-images*))

;; Entering the screen again: the terminal may have dropped the images, so they are
;; sent again.
(define (images-forget!)
  (for-each (lambda (kv) (catalog-job-abort! (vector-ref (cdr kv) 5))) *shown-images*)
  (set! *shown-images* '())
  (set! *image-out* '())
  (set! *images-version* (+ *images-version* 1)))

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
                      ((>= tries 8) (proc-reap! pid 0) #t) ;; background clipboard holder still running
                      (else
                       (let ((fds (make-s32vector 1 0))
                             (evs (make-s32vector 1 0))
                             (revs (make-s32vector 1 0)))
                         (sys-poll fds evs revs 0 15)
                         (wait (+ tries 1)))))))))))))

;;; ---------------------------------------------------------------------------
;;; Links: a click on an http(s) link opens it
;;; ---------------------------------------------------------------------------

(define *link-opener* 'unknown)

;; xdg-open, or open on macOS. #f over SSH: the desktop is on the other side, so the
;; terminal opens the link (Ctrl+Shift+click).
(define (link-opener)
  (when (eq? *link-opener* 'unknown)
    (set! *link-opener*
      (and (not (get-environment-variable "SSH_TTY"))
           (find-in-path (cond-expand (macosx "open") (else "xdg-open"))))))
  *link-opener*)

;; The http(s) link drawn at cell (x, y) of the transcript, or #f.
(define (tui-link-at ts x y)
  (let* ((cv (ts-content-vec ts))
         (row (+ (ts-scroll-top ts) y))
         (url (and (link-opener) (>= y 0) (< row (vector-length cv)) (< x (- (ts-cols ts) 1))
                   (osc8-url-at (vector-ref cv row) x))))
    (and url (or (str-prefix? "https://" url) (str-prefix? "http://" url)) url)))

;; Through sh, so that the opener, and a browser it starts, write to /dev/null and
;; not to the output pipe of proc-spawn, which is closed at once.
(define (tui-open-link! ts url)
  (let ((proc (proc-spawn (list "/bin/sh" "-c" "exec \"$@\" >/dev/null" "sh" (link-opener) url) '() #f #f)))
    (if proc
        (begin (fd-close! (vector-ref proc 1))
               (proc-reap! (vector-ref proc 0) 0))
        (tui-flash! ts "could not open the link" 3500 #t))))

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

;; The last line. `left` is (#(rank text paint) ...) in the order shown. Drop the
;; highest rank first. Rank zero stays, with the path cut from the left if necessary.
(define (format-footer-line left right-str sep width)
  (let* ((rw (visible-width right-str))
         (sw (visible-width sep))
         (wide (lambda (segs)
                 (+ (list-sum (map (lambda (s) (visible-width (vector-ref s 1))) segs))
                    (* sw (max 0 (- (length segs) 1)))
                    2 rw)))
         (kept (let loop ((segs left))
                 (let ((worst (if (null? segs) 0 (list-max (map (lambda (s) (vector-ref s 0)) segs) 0)))
                       (over (- (wide segs) width)))
                   (if (or (<= over 0) (= worst 0))
                       segs
                       (loop (filter (lambda (s) (< (vector-ref s 0) worst)) segs))))))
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

;; The gutter. The first cells of a row say what the row is: in leash/buckle/heel a
;; geometric glyph, in choker a 3-letter tag. Everything else starts in the column after.
(define (gutter-width) (if (sg-tag-mode? (style-glyphs)) 5 3))
(define (gutter-pad) (make-string (gutter-width) #\space))

(define (gutter kind #!optional (colour 'accent))
  (let ((g (style-glyphs)))
    (if (sg-tag-mode? g)
        (case kind
          ((you)      (string-append " " (theme-fg colour "USR") " "))
          ((queued)   (string-append " " (theme-fg 'dim "QUE") " "))
          ((ok)       (string-append " " (theme-fg 'success "CMD") " "))
          ((err)      (string-append " " (theme-bg 'error (theme-fg 'bg "ERR")) " "))
          ((run)      (string-append " " (theme-fg 'accent "RUN") " "))
          ((skip)     (string-append " " (theme-fg 'dim "SKP") " "))
          ((thought)  (string-append " " (theme-fg 'dim "THK") " "))
          ((shared)   (string-append " " (theme-fg 'success "  !") " "))
          ((private)  (string-append " " (theme-fg 'comment " !!") " "))
          ((note)     (string-append " " (theme-fg 'dim "SYS") " "))
          ((note-err) (string-append " " (theme-fg 'error "SYS") " "))
          ((body)     (string-append " " (theme-fg 'dim (sg-out g)) "   "))
          ((shut)     (string-append "  " (theme-fg 'dim (sg-shut g)) "  "))
          ((open)     (string-append "  " (theme-fg 'dim (sg-open g)) "  "))
          ((diff)     (string-append "  " (theme-fg 'accent (sg-diff g)) "  "))
          (else       "     "))
        (case kind
          ((you)      (string-append " " (theme-fg colour (sg-user g)) " "))
          ((queued)   (string-append " " (theme-fg 'dim (sg-user g)) " "))
          ((ok)       (string-append " " (theme-fg 'success (sg-ok g)) " "))
          ((err)      (string-append " " (theme-fg 'error (sg-fail g)) " "))
          ((run)      (string-append " " (theme-fg 'accent (sg-run g)) " "))
          ((skip)     (string-append " " (theme-fg 'dim (sg-ok g)) " "))
          ((thought)  (string-append " " (theme-fg 'dim (sg-thought g)) " "))
          ((shared)   (string-append " " (theme-fg 'success "!") " "))
          ((private)  (string-append (theme-fg 'change "!!") " "))
          ((note)     (string-append " " (theme-fg 'dim (sg-user g)) " "))
          ((note-err) (string-append " " (theme-fg 'error (sg-user g)) " "))
          ((body)     (string-append " " (theme-fg 'dim (sg-out g)) " "))
          ((shut)     (string-append " " (theme-fg 'dim (sg-shut g)) " "))
          ((open)     (string-append " " (theme-fg 'dim (sg-open g)) " "))
          ((diff)     (string-append " " (theme-fg 'accent (sg-diff g)) " "))
          (else       "   ")))))

;; Shared idiomatic tab bar used across /settings, /models, and /resume.
;; Renders 2 lines: title + tab labels, and an accent underline under the active tab.
(define (render-tab-bar title tab-labels active-idx width)
  (let* ((head-prefix (string-append " " (theme-fg 'strong (theme-bold title)) "   "))
         (pfx-w (visible-width head-prefix)))
    (let loop ((ts tab-labels) (i 0) (col pfx-w) (parts (list head-prefix)) (act-col 0) (act-w 0))
      (if (null? ts)
          (let* ((row1 (truncate-to-width (string-concat-rev parts) width "…"))
                 (under (if (> act-w 0)
                            (string-append (make-string act-col #\space)
                                           (theme-fg 'accent (str-repeat "─" act-w)))
                            ""))
                 (row2 (if (memq *panel-style* '(hairline dotted))
                           (let* ((rc (if (eq? *panel-style* 'dotted) "┄" "─"))
                                  (left-r (theme-fg 'dim (str-repeat rc (max 0 act-col))))
                                  (mid-r  (theme-fg 'accent (str-repeat "─" (max 0 act-w))))
                                  (rem    (max 0 (- width act-col act-w)))
                                  (right-r (theme-fg 'dim (str-repeat rc rem))))
                             (truncate-to-width (string-append left-r mid-r right-r) width ""))
                           (truncate-to-width under width ""))))
            (list row1 row2))
          (let* ((lbl (car ts))
                 (lw (visible-width lbl))
                 (sel? (= i active-idx))
                 (sep (if (= i 0) "" "   "))
                 (sep-w (string-length sep))
                 (tab-col (+ col sep-w))
                 (styled (if sel? (theme-fg 'accent (theme-bold lbl)) (theme-fg 'muted lbl))))
            (loop (cdr ts) (+ i 1) (+ tab-col lw)
                  (cons styled (cons sep parts))
                  (if sel? tab-col act-col)
                  (if sel? lw act-w)))))))

;; Optional dock separator / panel chrome:
;; 'frameless (default) | 'hairline (─) | 'dotted (┄) | 'recessed.
(define (dock-separator-row width)
  (case *panel-style*
    ((hairline) (theme-fg 'dim (str-repeat "─" (max 1 width))))
    ((dotted)   (theme-fg 'dim (str-repeat "┄" (max 1 width))))
    (else       "")))

(define (wrap-panel-chrome lines width)
  (case *panel-style*
    ((hairline)
     (cons (theme-fg 'dim (str-repeat "─" (max 1 width))) lines))
    ((dotted)
     (cons (theme-fg 'dim (str-repeat "┄" (max 1 width))) lines))
    ((recessed)
     (let ((bg (theme-panel-bg-code)))
       (if (string=? bg "")
           lines
           (map (lambda (l)
                  (let* ((lw (visible-width l))
                         (pad (make-string (max 0 (- width lw)) #\space)))
                    (string-append (apply-row-bg l bg) pad "\x1b[49m")))
                lines))))
    (else lines)))

;; Item forms:
;;   (vector 'user text generated?)
;;   (vector 'assistant text thinking thinking-label)
;;   (vector 'tool call-id who command timeout-s status output is-error?
;;           start-ms run-ms end snap-before snap-after tool-files start-wall)
;;     who:     the shell's name, or "!" / "!!" for a command you ran yourself
;;     status:  'pending | 'success | 'error | 'skipped (you steered before it ran)
;;     end:     exit status, or 'timeout | 'cancelled
;;     snap-before / snap-after: Git tree IDs before/after this command (or #f)
;;     tool-files: #f (not fetched) | list of file-change for this tool call
;;     start-wall: #f | "HH:MM:SS.mmm" wall-clock timestamp for debug view
;;   (vector 'changes base-id latest-id files)   ; one per run, beneath final answer
;;   (vector 'run-stats wall-hms dur-ms ttft-ms in-tok cached-tok out-tok stream-ms cost-usd calls proto tps)
;;   (vector 'notice text is-error?)

(define (make-tool-item call-id who command timeout-s status output err? #!optional (start-ms (now-ms)))
  (vector 'tool call-id who command timeout-s status output err? start-ms #f #f #f #f #f
          (and start-ms (sys-wall-clock #t))))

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
      (define (line-so-far) (string-concat-rev line))
      (if (>= i len)
          (string-concat-rev (cons (line-so-far) acc))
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

;; Precise duration for debug view: milliseconds under 1s, 2 decimals under 10s.
(define (fmt-precise-ms ms)
  (cond
    ((< ms 1000)  (string-append (number->string (max 0 ms)) "ms"))
    ((< ms 10000) (string-append (fmt-fixed (/ ms 1000.0) 2) "s"))
    (else         (fmt-duration (quotient ms 1000)))))

;; What stands at the right end of a command's row: how long it has run against its
;; timeout while it runs, how long it took once that is worth a glance, how it failed.
;; In debug view: always shows wall-clock HH:MM:SS.mmm, exact ms duration, exit status & call id.
(define (tool-row-note item err? now)
  (let* ((st (vector-ref item 5))
         (start (vector-ref item 8))
         (ran (vector-ref item 9))
         (end (vector-ref item 10))
         (wall (and (> (vector-length item) 14) (vector-ref item 14)))
         (cid (vector-ref item 1))
         (short-cid (and (string? cid) (> (string-length cid) 0) (not (string=? cid "user"))
                         (if (> (string-length cid) 12)
                             (string-append (substring cid 0 11) "…")
                             cid))))
    (if *debug-view?*
        (let* ((dur (cond
                      ((eq? st 'pending)
                       (let ((el (if start (max 0 (- now start)) 0)))
                         (string-append (fmt-precise-ms el) " / " (number->string (vector-ref item 4)) "s")))
                      (ran (fmt-precise-ms ran))
                      (else #f)))
               (why (cond
                      ((eq? st 'pending) #f)
                      ((eq? st 'skipped) "skipped")
                      ((eq? end 'timeout) "timed out")
                      ((eq? end 'cancelled) "cancelled")
                      ((integer? end) (string-append "exit " (number->string end)))
                      (else #f)))
               (parts (filter identity (list wall dur why short-cid))))
          (if (null? parts)
              ""
              (theme-fg (if err? 'error 'dim) (str-join parts " · "))))
        (let ((took (and ran (>= ran 1000) (fmt-run-ms ran))))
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
            ((eq? st 'skipped) (theme-fg 'dim "skipped"))
            (took (theme-fg 'dim took))
            (else ""))))))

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
  (let ((ground (theme-code 'tool-out #f))
        (len (string-length line)))
    (let loop ((i 0) (start 0) (acc '()))
      (cond
        ((>= i len)
         (string-append ground (string-concat-rev (cons "\x1b[0m" (cons (substring line start len) acc)))))
        ((= (char->integer (string-ref line i)) 27)
         (let* ((end (min len (or (ansi-seq-end line i) (+ i 1))))
                (seq (substring line i end)))
           (if (and (ansi-sgr? seq) (sgr-default-fg? seq))
               (loop end end (cons ground (cons seq (cons (substring line start i) acc))))
               (loop end start acc))))
        (else (loop (+ i 1) start acc))))))

;; A diff of one file often opens with a line that names the file ("Added regular file
;; x:"). The row above the diff has said that already.
(define (diff-without-its-title diff path)
  (let ((nl (str-index-of diff "\n")))
    (if (and nl (str-suffix? (string-append path ":")
                             (str-trim (strip-terminal-sequences (substring diff 0 nl)))))
        (substring diff (+ nl 1))
        diff)))

(define (fmt-file-numstat file)
  (let ((a (change-added file))
        (d (change-deleted file)))
    (cond
      ((and (integer? a) (integer? d))
       (string-append (if (> a 0) (theme-fg 'success (string-append "+" (number->string a))) "")
                      (if (and (> a 0) (> d 0)) " " "")
                      (if (> d 0) (theme-fg 'error (string-append "-" (number->string d))) "")))
      (else (theme-fg 'dim "binary")))))

(define (file-change-line-count file)
  (let ((a (change-added file))
        (d (change-deleted file))
        (patch (change-patch file)))
    (max (if (and (integer? a) (integer? d)) (+ a d) 0)
         (if (and (string? patch) (> (string-length patch) 0))
             (length (str-split-lines patch))
             0))))

;; Render one changed file row + optional patch or >50-line Pager/Editor offer.
;; Returns (values rows handles-alist-of-(row-offset . handle-kind))
(define (file-rows file open? force-inline? width #!optional (indent ""))
  (let* ((mark (change-mark file))
         (color (cond ((string=? mark "+") 'success) ((string=? mark "-") 'error) (else 'change)))
         (label (str-join (map terminal-label (change-paths file)) " → "))
         (stat (fmt-file-numstat file))
         (caret (gutter (if open? 'open 'shut)))
         (head (string-append indent caret (theme-fg color mark) " " (theme-fg 'text label)
                              (if (> (visible-width stat) 0) (string-append "  " stat) "")))
         (patch (change-patch file))
         (inner (max 8 (- width (gutter-width) (visible-width indent))))
         (pad (string-append indent (gutter-pad)))
         (lc (file-change-line-count file))
         (too-big? (and open? (not force-inline?) (> lc *diff-inline-limit*))))
    (cond
      ((not open?)
       (values (list (truncate-to-width head width "…")) '((0 . file))))
      (too-big?
       (let ((offer (string-append pad
                                   (theme-fg 'warning (string-append (number->string lc) " lines changed"))
                                   (theme-fg 'dim " — ")
                                   (theme-fg 'accent "[p] $PAGER")
                                   (theme-fg 'dim "  ")
                                   (theme-fg 'accent "[e] $EDITOR")
                                   (theme-fg 'dim "  ")
                                   (theme-fg 'muted "[show inline]"))))
         (values (list (truncate-to-width head width "…")
                       (truncate-to-width offer width "…"))
                 '((0 . file) (1 . file-offer)))))
      (else
       (let ((body
              (map (lambda (line) (string-append pad line))
                   (cond ((not patch) (list (theme-fg 'dim "…")))
                         ((string=? patch "") (list (theme-fg 'dim (truncate-to-width "No text changes" inner "…"))))
                         (else (append-map (lambda (line) (wrap-text-with-ansi (on-quiet-ground line) inner))
                                           (str-split-lines patch)))))))
         (values (cons (truncate-to-width head width "…") body)
                 '((0 . file))))))))

;; Post-turn Σ diff summary row rendered beneath the final assistant message.
(define (changes-head-row files open? width)
  (receive (tot-a tot-d) (vcs-totals files)
    (let* ((g (style-glyphs))
           (nf (length files))
           (left (string-append
                  (gutter (if open? 'open 'shut))
                  (theme-fg 'accent (sg-diff g)) " "
                  (theme-fg 'strong (string-append (number->string nf) (if (= nf 1) " file" " files")))
                  (if (> tot-a 0) (string-append "  " (theme-fg 'success (string-append "+" (number->string tot-a)))) "")
                  (if (> tot-d 0) (string-append " " (theme-fg 'error (string-append "-" (number->string tot-d)))) ""))))
      (truncate-to-width left width "…"))))

;; The lines a command printed, without the blank ones it leaves at the end.
(define (tool-output-lines item)
  (let ((text (drop-trailing-blank (vector-ref item 6))))
    (if (string=? text "") '() (str-split-lines text))))

;; "!" or "!!" when you ran the command yourself, else #f.
(define (tool-mine item)
  (let ((who (vector-ref item 2)))
    (and (string? who) (or (string=? who "!") (string=? who "!!")) who)))

;; Compact per-tool file delta rows rendered at the foot of an expanded command.
(define (tool-delta-rows item inner)
  (let ((tfiles (and (> (vector-length item) 13) (vector-ref item 13))))
    (if (and (list? tfiles) (pair? tfiles))
        (map (lambda (f)
               (let* ((mk (change-mark f))
                      (col (cond ((string=? mk "+") 'success) ((string=? mk "-") 'error) (else 'change)))
                      (lbl (str-join (map terminal-label (change-paths f)) " → "))
                      (st (fmt-file-numstat f)))
                 (truncate-to-width
                  (string-append (theme-fg col mk) " " (theme-fg 'muted lbl)
                                 (if (> (visible-width st) 0) (string-append "  " st) ""))
                  inner "…")))
             tfiles)
        '())))

;; Under a command, on one dim rail: max-out lines of what it printed, plus per-tool
;; file deltas if any. A failure is at the end of the output and so is anything still
;; running, so those show the tail.
;; -> (values rows more), more: which of the rows counts the lines not shown, or #f
(define (render-tool-body item width max-out)
  (let* ((dim (lambda (s) (theme-fg 'dim s)))
         (rail (gutter 'body))
         (inner (max 8 (- width (gutter-width) 1)))
         (st (vector-ref item 5))
         (err? (or (vector-ref item 7) (eq? st 'error)))
         (lines (tool-output-lines item))
         (total (length lines))
         (tail? (or err? (eq? st 'pending)))
         (hidden (max 0 (- total max-out)))
         (shown (cond ((= hidden 0) lines)
                      (tail? (drop lines hidden))
                      (else (take lines max-out))))
         (wrapped (drop-blank-tail
                   (append-map (lambda (l) (wrap-text-with-ansi (theme-fg 'tool-out (linkify-bare-urls (close-sgr l))) inner))
                               shown)))
         (count-row (and (> hidden 0)
                         (dim (if tail?
                                  (string-append "… " (number->string hidden) " lines above")
                                  (string-append "… +" (number->string hidden) " lines")))))
         (out-rows (cond ((= total 0) (if (eq? st 'pending) '() (list (dim "(no output)"))))
                         ((not count-row) wrapped)
                         (tail? (cons count-row wrapped))
                         (else (append wrapped (list count-row)))))
         (delta-rows (tool-delta-rows item inner)))
    (values
     (map (lambda (r) (truncate-to-width (string-append rail r) width ""))
          (append out-rows delta-rows))
     (and count-row (if tail? 0 (length wrapped))))))

;; Wrapped full command header when expanded and the 1-line compact header had to cut it.
;; Wraps directly from row 0 (with the gutter & `$ `) onto continuation rail lines, so the
;; command is never duplicated.
(define (tool-expanded-head-rows item width now)
  (let* ((cmd (str-replace-all (vector-ref item 3) "\t" "   "))
         (st (vector-ref item 5))
         (err? (or (vector-ref item 7) (eq? st 'error)))
         (mine (tool-mine item))
         (mark (gutter (cond ((equal? mine "!!") 'private)
                             (mine 'shared)
                             ((eq? st 'pending) 'run)
                             ((eq? st 'skipped) 'skip)
                             (err? 'err)
                             (else 'ok))))
         (rail (gutter 'body))
         (dollar (if mine "" (theme-fg 'dim "$ ")))
         (dollar-w (if mine 0 2))
         (cont-pad (make-string dollar-w #\space))
         (cmd-col (cond (err? 'strong) ((eq? st 'skipped) 'dim) (else 'tool-title)))
         (inner (max 4 (- width (gutter-width) dollar-w 1)))
         (note (tool-row-note item err? now))
         (note-w (visible-width note))
         (wrapped-all
          (let ((ls (append-map (lambda (l)
                                  (let ((w (wrap-text-with-ansi (theme-fg cmd-col l) inner)))
                                    (if (null? w) (list "") w)))
                                (str-split-lines cmd))))
            (if (null? ls) (list "") ls)))
         (prefixed
          (cons (string-append mark dollar (car wrapped-all))
                (map (lambda (r) (string-append rail cont-pad r)) (cdr wrapped-all)))))
    (if (zero? note-w)
        (map (lambda (r) (truncate-to-width r width "…")) prefixed)
        (let* ((rev (reverse prefixed))
               (last-r (car rev))
               (last-w (visible-width last-r))
               (first-r (car prefixed))
               (first-w (visible-width first-r)))
          (cond
            ((<= (+ last-w 2 note-w) (- width 1))
             (let ((with-note (string-append last-r (make-string (max 2 (- width 1 note-w last-w)) #\space) note)))
               (map (lambda (r) (truncate-to-width r width "…"))
                    (reverse (cons with-note (cdr rev))))))
            ((<= (+ first-w 2 note-w) (- width 1))
             (let ((with-note (string-append first-r (make-string (max 2 (- width 1 note-w first-w)) #\space) note)))
               (map (lambda (r) (truncate-to-width r width "…"))
                    (cons with-note (cdr prefixed)))))
            (else
             (map (lambda (r) (truncate-to-width r width "…"))
                  (append prefixed (list (string-append rail cont-pad note))))))))))

;; A command is a row: what it is in the gutter (▪ / × / ◦), `$ `, the command, and
;; at the right end how it went.
;; -> (values row cut?), cut? when the row could not hold the whole command
(define (tool-head-row item width now)
  (let* ((cmd (vector-ref item 3))
         (st (vector-ref item 5))
         (err? (or (vector-ref item 7) (eq? st 'error)))
         (mine (tool-mine item))
         (mark (gutter (cond ((equal? mine "!!") 'private)
                             (mine 'shared)
                             ((eq? st 'pending) 'run)
                             ((eq? st 'skipped) 'skip)
                             (err? 'err)
                             (else 'ok))))
         (dollar (if mine "" (theme-fg 'dim "$ ")))
         (dollar-w (if mine 0 2))
         (note (tool-row-note item err? now))
         (note-w (visible-width note))
         (room (- width (gutter-width) dollar-w 1 (if (> note-w 0) (+ note-w 2) 0)))
         (flat (one-line-summary cmd (max 1 room)))
         (cut? (or (str-contains? (str-trim cmd) "\n") (not (string=? flat (one-line-summary cmd 100000)))))
         (left (string-append mark dollar (theme-fg (cond (err? 'strong) ((eq? st 'skipped) 'dim) (else 'tool-title)) flat)))
         (head (cond ((zero? note-w) left)
                     ((< room 1) (string-append mark note))
                     (else (string-append left (make-string (max 2 (- width 1 note-w (visible-width left))) #\space) note)))))
    (values (truncate-to-width head width "…") cut?)))

;; The rows of a command, and which of them are its handles:
;;   'compact  1-line `$ cmd` row, ZERO output lines (default stage 1)
;;   'open     the command in full (wrapped from row 0), 40 lines of output, and per-tool file delta
;;   'all      the same, with every line of output
;; Commands you ran yourself (! / !!) always show output (12 lines, click for all).
;; -> (values rows handles)
(define (tool-item-rows item mode width now)
  (receive (head cut?) (tool-head-row item width now)
    (let ((mine (tool-mine item)))
      (if (and (eq? mode 'compact) (not mine))
          (values (list head) '(0))
          (let ((head-rows (if cut? (tool-expanded-head-rows item width now) (list head))))
            (receive (body more)
                (render-tool-body item width (cond ((eq? mode 'all) 1000000) (mine 12) (else 40)))
              (let* ((sep (if (and (> (length head-rows) 1) (pair? body))
                              (list (truncate-to-width (gutter 'body) width ""))
                              '()))
                     (prefix-len (+ (length head-rows) (length sep))))
                (values (append head-rows sep body)
                        (if more (list 0 (+ prefix-len more)) '(0))))))))))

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

;; Thoughts: strictly 2 global states (shown dimmed/italicized in full with ⬩, or hidden).
;; Clicking an individual thought folds/restores that one thought.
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
                (if (null? wrapped)
                    '()
                    (cons (string-append (gutter 'thought) (paint (car wrapped)))
                          (map (lambda (l) (string-append (gutter-pad) (paint l))) (cdr wrapped)))))
              (list (string-append (gutter 'shut) (theme-fg 'dim "thought"))))))))

;; Collapsed work burst row; joins thought count when thoughts are also hidden.
(define (block-row tools thought-cnt open? width)
  (let* ((with (lambda (st) (length (filter (lambda (it) (eq? (vector-ref it 5) st)) tools))))
         (failed (with 'error))
         (skipped (with 'skipped))
         (ms (list-sum (map (lambda (it) (or (vector-ref it 9) 0)) tools)))
         (count (lambda (n unit) (theme-fg 'muted (string-append (number->string n) " " unit (if (= n 1) "" "s")))))
         (left (string-append
                (gutter (if open? 'open 'shut))
                (str-join (filter identity
                                  (list (and (> thought-cnt 0) (count thought-cnt "thought"))
                                        (and (pair? tools) (count (length tools) "command"))
                                        (and (> failed 0) (theme-fg 'error (string-append (number->string failed) " failed")))
                                        (and (> skipped 0) (theme-fg 'dim (string-append (number->string skipped) " skipped")))
                                        (and (>= ms 1000) (theme-fg 'dim (fmt-run-ms ms)))))
                          (theme-fg 'dim " · "))))
         ;; A failure is the one thing a closed row hides that you may want at once
         (hint (if (> failed 0) (theme-fg 'dim "^O") ""))
         (lw (visible-width left))
         (hw (visible-width hint)))
    (if (and (not open?) (> (- width lw hw) 3))
        (truncate-to-width (string-append left (make-string (- width 1 lw hw) #\space) hint) width "…")
        (truncate-to-width left width "…"))))

;;; ---------------------------------------------------------------------------
;;; Filterable choice lists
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
;; tabs-spec: #f | (cons tab-labels active-idx)
;; on-move: #f | (lambda (value)) told the choice under the cursor after each key
(define-record-type picker-state
  (make-picker-state title all-choices shown current index query on-done other-tab tabs-spec on-move)
  picker-state?
  (title       pk-title)
  (all-choices pk-all)
  (shown       pk-shown      pk-shown-set!)
  (current     pk-current)
  (index       pk-index      pk-index-set!)
  (query       pk-query      pk-query-set!)
  (on-done     pk-on-done)
  (other-tab   pk-other-tab  pk-other-tab-set!)
  (tabs-spec   pk-tabs-spec  pk-tabs-spec-set!)
  (on-move     pk-on-move))

(define (picker-open title choices current on-done #!optional (tabs-spec #f) (on-move #f))
  (let ((idx (let loop ((cs choices) (i 0))
               (cond ((null? cs) 0)
                     ((equal? (vector-ref (car cs) 0) current) i)
                     (else (loop (cdr cs) (+ i 1)))))))
    (make-picker-state title choices choices current idx "" on-done #f tabs-spec on-move)))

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
         (lbl-w (min (max 12 (if (null? vis) 12 (list-max (map (lambda (c) (visible-width (vector-ref c 1))) vis) 12)))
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
    (wrap-panel-chrome
     (append
      (if (pk-tabs-spec pk)
          (append (list "") (render-tab-bar (pk-title pk) (car (pk-tabs-spec pk)) (cdr (pk-tabs-spec pk)) width) (list qline ""))
          (list "" (truncate-to-width (string-append " " (theme-fg 'strong (theme-bold (pk-title pk)))) width "…") "" qline ""))
      (if (> start 0) (list (string-append "     " (dim (string-append "↑ " (number->string start) " more")))) '())
      rows
      (if (< end cnt) (list (string-append "     " (dim (string-append "↓ " (number->string (- cnt end)) " more")))) '()))
     width)))

;;; ---------------------------------------------------------------------------
;;; ModelPanel (/models, Ctrl+L) & ThinkingPanel (/thinking)
;;; ---------------------------------------------------------------------------

(define-record-type model-panel-state
  (make-model-panel all shown index query
                    cur-prov cur-model saved-prov saved-model default-thinking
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
  (default-thinking mp-default-thinking)                     ; the level configuration names
  (cur-thinking    mp-cur-thinking)
  (chosen-thinking mp-chosen-thinking mp-chosen-thinking-set!) ; (provider/id . level) set here, or #f
  (catalog-jobs    mp-catalog-jobs    mp-catalog-jobs-set!)
  (status-text     mp-status-text     mp-status-text-set!)
  (status-color    mp-status-color    mp-status-color-set!)
  (sort-by         mp-sort-by         mp-sort-by-set!)       ; 'custom | 'recent | 'name | 'provider
  (used            mp-used mp-used-set!))                    ; ((provider/id epoch [level]) ...)

(define (mp-same-model? m prov id)
  (and m (string? prov) (string? id)
       (string=? (me-provider m) prov)
       (string=? (me-id m) id)))

;; Your favourites: the models you starred, in an order of your own.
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

;; The providers open in the Provider tab, for as long as collar runs. #f until the
;; picker first opens, which opens the provider in use.
(define *open-providers* #f)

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
         (last-used (lambda (m) (let ((p (assoc (key m) used))) (if p (cadr p) 0))))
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

;; The Provider tab: a row (provider . count) before each provider's models, providers
;; by name. A folded provider shows its row only. open lists the open providers, or
;; is #f for all of them.
(define (mp-group models open)
  (append-map
   (lambda (p)
     (let ((ms (filter (lambda (m) (string=? (me-provider m) p)) models)))
       (cons (cons p (length ms))
             (if (or (not open) (member p open)) ms '()))))
   (sort (delete-duplicates (map me-provider models)) string<?)))

;; Where a row is now: the model itself, else the first row of its provider.
(define (mp-row-index rows row)
  (let ((find (lambda (ok?)
                (let loop ((xs rows) (i 0))
                  (cond ((null? xs) #f)
                        ((ok? (car xs)) i)
                        (else (loop (cdr xs) (+ i 1))))))))
    (or (and (vector? row)
             (find (lambda (x) (and (vector? x) (mp-same-model? x (me-provider row) (me-id row))))))
        (let ((p (if (vector? row) (me-provider row) (car row))))
          (find (lambda (x) (string=? (if (vector? x) (me-provider x) (car x)) p)))))))

(define (mp-refilter! mp #!optional (preferred #f))
  (let* ((q (str-trim (mp-query mp)))
         (all (mp-all mp))
         (sp (mp-saved-prov mp))
         (sm (mp-saved-model mp))
         (models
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
         (filtered (if (eq? (mp-sort-by mp) 'provider)
                       (mp-group models (and (= (string-length q) 0) (or *open-providers* '())))
                       models))
         (kept (and preferred (mp-row-index filtered preferred))))
    (mp-shown-set! mp filtered)
    (mp-index-set! mp (cond (kept kept)
                            ((> (string-length q) 0) 0)
                            (else (min (mp-index mp) (max 0 (- (length filtered) 1))))))))

(define (mp-selected-row mp)
  (let ((sh (mp-shown mp)))
    (and (pair? sh)
         (list-ref sh (max 0 (min (mp-index mp) (- (length sh) 1)))))))

;; The selected model, or #f on a provider's row
(define (mp-selected-model mp)
  (let ((row (mp-selected-row mp)))
    (and (vector? row) row)))

;; The level set for this model here, or #f
(define (mp-chosen-for mp m)
  (let ((ch (mp-chosen-thinking mp)))
    (and ch (string=? (car ch) (model-key (me-provider m) (me-id m))) (cdr ch))))

(define (mp-level-for mp m)
  (let ((row (assoc (model-key (me-provider m) (me-id m)) (mp-used mp))))
    (entry-resolve-thinking
     m
     (or (mp-chosen-for mp m)
         (and (mp-same-model? m (mp-cur-prov mp) (mp-cur-model mp)) (mp-cur-thinking mp)))
     (and row (pair? (cddr row)) (caddr row))
     (mp-default-thinking mp))))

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
        (mp-chosen-thinking-set! mp (cons (model-key (me-provider m) (me-id m))
                                          (list-ref levels next-idx)))))))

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
         (vis-models (filter vector? vis))
         (id-w (min (max 12 (if (null? vis-models) 12 (list-max (map (lambda (m) (visible-width (me-id m))) vis-models) 12)))
                    (max 10 (quotient inner 2))))
         (prov-w (if (null? vis-models) 4 (list-max (map (lambda (m) (visible-width (me-provider m))) vis-models) 4)))
         (grouped? (eq? (mp-sort-by mp) 'provider))
         (now-s (now-epoch))
         (ago (lambda (m)
                (cond ((mp-same-model? m (mp-cur-prov mp) (mp-cur-model mp)) "now")
                      ((assoc (key m) (mp-used mp)) => (lambda (p) (fmt-ago (max 0 (- now-s (cadr p))))))
                      (else "—"))))
         (tab-idx (case (mp-sort-by mp) ((custom) 0) ((recent) 1) ((name) 2) (else 3)))
         (tab-rows (render-tab-bar "Models" '("Custom" "Recent" "Name" "Provider") tab-idx width))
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
                    (if (pair? (car ms))
                    (let* ((p (caar ms))
                           (sel? (= i idx))
                           (open? (or (> (string-length (str-trim q)) 0)
                                      (member p (or *open-providers* '())))))
                      (loop (cdr ms) (+ i 1)
                            (cons (truncate-to-width
                                   (string-append " " (if sel? (acc "› ") "  ")
                                                  (dim (if open? "▾ " "▸ "))
                                                  (if sel? (acc (theme-bold p)) (theme-fg 'strong p))
                                                  "  " (dim (number->string (cdar ms))))
                                   width "…")
                                  out)))
                    (let* ((m (car ms))
                           (sel? (= i idx))
                           (cur? (mp-same-model? m (mp-cur-prov mp) (mp-cur-model mp)))
                           (def? (mp-same-model? m (mp-saved-prov mp) (mp-saved-model mp)))
                           (star (if (favourite-slot (key m)) (theme-fg 'accent "♥ ") "  "))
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
                                                  (if grouped? "" (string-append "   " (theme-fg 'muted prov) ppad))
                                                  "   " apad (dim a)
                                                  (if (null? notes) "" (string-append "   " (str-join notes (dim " · ")))))
                                   width "…")
                                  out))))))))
         (sel-m (mp-selected-model mp))
         (sl-levels (if sel-m (me-levels sel-m) '()))
         (sl-level (and sel-m (mp-level-for mp sel-m)))
         (sl-note "thinking")
         (slider-rows (map (lambda (r) (truncate-to-width (string-append " " r) width ""))
                           (render-thinking-slider inner sl-levels sl-level sl-note now-ms-val)))
         (status-row (if (mp-status-text mp)
                         (list "" (truncate-to-width
                                   (string-append " " (theme-fg (mp-status-color mp) (mp-status-text mp)))
                                   width "…"))
                         '()))
         (help (list "ctrl+f favourite · alt+↑↓ reorder · alt+r refresh"
                     "←→ thinking · del forget thinking · ctrl+s save as default")))
    (wrap-panel-chrome
     (append
      (cons "" tab-rows)
      (list qline "")
      (if (> start 0) (list (string-append "       " (dim (string-append "↑ " (number->string start) " more")))) '())
      rows
      (if (< end cnt) (list (string-append "       " (dim (string-append "↓ " (number->string (- cnt end)) " more")))) '())
      (list "")
      slider-rows
      status-row
      (cons "" (map (lambda (h) (truncate-to-width (string-append " " (dim h)) width "…")) help)))
     width)))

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
         (help (string-append "1–" (number->string (min 9 cnt)) " choose · del reset")))
    (wrap-panel-chrome
     (append
      (list "" (string-append " " (theme-fg 'strong (theme-bold "Thinking"))) "")
      slider-rows
      (list "" (truncate-to-width (string-append " " (dim help)) width "…")))
     width)))

;;; ---------------------------------------------------------------------------
;;; Multiline ┃ rail prompt editor
;;; ---------------------------------------------------------------------------

(define-record-type editor-state
  (make-editor-state text cursor history hist-idx saved-draft scroll-top
                     undo typing? kill history-loaded?)
  editor-state?
  (text        ed-text        ed-text-set!)
  (cursor      ed-cursor      ed-cursor-set!)
  (history     ed-history     ed-history-set!)
  (hist-idx    ed-hist-idx    ed-hist-idx-set!)
  (saved-draft ed-saved-draft ed-saved-draft-set!)
  (scroll-top  ed-scroll-top  ed-scroll-top-set!)
  ;; earlier states of the prompt for Ctrl+/, newest first: (text . cursor)
  (undo        ed-undo        ed-undo-set!)
  ;; whether the last key typed a character of a word, so a word is one undo step
  (typing?     ed-typing?     ed-typing?-set!)
  ;; what the last Ctrl+W, Ctrl+K, Ctrl+U or word deletion removed, for Ctrl+Y
  (kill        ed-kill        ed-kill-set!)
  (history-loaded? ed-history-loaded? ed-history-loaded?-set!))

(define (editor-new)
  (make-editor-state "" 0 '() -1 "" 0 '() #f "" #f))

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

;; Ctrl+W: back to the previous whitespace, so a path goes in one step.
(define (editor-delete-space-word-back! ed)
  (let* ((t (ed-text ed))
         (end (ed-cursor ed))
         (blank? (lambda (i) (char-whitespace? (string-ref t (- i 1)))))
         (start (let skip ((i end))
                  (if (and (> i 0) (blank? i))
                      (skip (- i 1))
                      (let word ((i i))
                        (if (and (> i 0) (not (blank? i))) (word (- i 1)) i))))))
    (ed-text-set! ed (string-append (substring t 0 start) (substring t end)))
    (ed-cursor-set! ed start)))

;; After a key changed the prompt: remember the state before it for Ctrl+/, and what a
;; deleting key removed for Ctrl+Y. A run of typed word characters is one undo step.
(define (editor-note-change! ed key before before-cursor)
  (let ((typing (and (string? key) (= (string-length key) 1)
                     (editor-word-char? (string-ref key 0)))))
    (unless (or (memq key '(undo enter up down alt-up)) (string=? before (ed-text ed)))
      (unless (and typing (ed-typing? ed))
        (ed-undo-set! ed (cons (cons before before-cursor)
                               (take (ed-undo ed) (min 199 (length (ed-undo ed)))))))
      (when (memq key '(ctrl-w word-back alt-d ctrl-k ctrl-u))
        (let ((start (min before-cursor (ed-cursor ed))))
          (ed-kill-set! ed (substring before start
                                      (+ start (- (string-length before)
                                                  (string-length (ed-text ed)))))))))
    (ed-typing?-set! ed typing)))

(define (editor-undo! ed)
  (when (pair? (ed-undo ed))
    (let ((state (car (ed-undo ed))))
      (ed-undo-set! ed (cdr (ed-undo ed)))
      (ed-text-set! ed (car state))
      (ed-cursor-set! ed (cdr state)))))

(define (text-line-start t i)
  (cond ((<= i 0) 0)
        ((char=? (string-ref t (- i 1)) #\newline) i)
        (else (text-line-start t (- i 1)))))

(define (editor-line-start ed)
  (text-line-start (ed-text ed) (ed-cursor ed)))

;; Up and Down inside a prompt of several lines: to the line above or below, the same
;; number of characters in, or that line's end if it is shorter.
(define (editor-move-line! ed dir)
  (let* ((t (ed-text ed))
         (len (string-length t))
         (start (editor-line-start ed))
         (col (let count ((i start) (n 0))
                (if (>= i (ed-cursor ed))
                    n
                    (count (+ i 1) (if (= (bitwise-and (char->integer (string-ref t i)) #xc0) #x80)
                                       n (+ n 1))))))
         (target (if (< dir 0)
                     (text-line-start t (- start 1))
                     (+ (editor-line-end ed) 1))))
    (ed-cursor-set!
     ed (let walk ((i target) (n col))
          (if (or (= n 0) (>= i len) (char=? (string-ref t i) #\newline))
              i
              (receive (_ next) (utf8-decode-at t i) (walk next (- n 1))))))))

(define (editor-line-end ed)
  (let* ((t (ed-text ed))
         (len (string-length t)))
    (let loop ((i (ed-cursor ed)))
      (cond ((>= i len) len)
            ((char=? (string-ref t i) #\newline) i)
            (else (loop (+ i 1)))))))

(define (prompt-history-path)
  (make-pathname (collar-state-dir) "history.jsonl"))

;; Prompts of earlier runs, read on the first Up or the first submit, never at start.
;; One JSON string per line, oldest first; the file is cut back to the last 100 when it
;; passes 256 KB.
(define (editor-history-ensure! ed)
  (unless (ed-history-loaded? ed)
    (ed-history-loaded?-set! ed #t)
    (let* ((path (prompt-history-path))
           (body (handle-exceptions _ #f (read-file-string path)))
           (lines (if body (filter (lambda (l) (> (string-length l) 0)) (str-split-lines body)) '()))
           (lines (if (> (length lines) 100) (list-tail lines (- (length lines) 100)) lines))
           (old (filter-map (lambda (l) (let ((v (json-parse-safe l))) (and (string? v) v))) lines)))
      (when (and body
                 (or (> (string-length body) 262144)
                     (and (> (string-length body) 0)
                          (not (str-suffix? "\n" body)))))
        (handle-exceptions _ #f
          (write-file-atomic! path (string-concat (map (lambda (s) (string-append (json->string s) "\n")) old))
                              #o600)))
      (ed-history-set! ed (let ((all (append (ed-history ed) (reverse old))))
                            (take all (min 100 (length all))))))))

;; The file gets file-text: pills do not outlive the process, so it has them written out.
(define (editor-history-push! ed text private? #!optional (file-text text))
  (editor-history-ensure! ed)
  (ed-history-set! ed (cons text (take (ed-history ed) (min 99 (length (ed-history ed))))))
  (unless private?
    (handle-exceptions _ #f
      (when (mkdir-p-mode! (collar-state-dir) #o700)
        (file-append! (prompt-history-path) (string-append (json->string file-text) "\n"))))))

(define (editor-history-prev! ed)
  (editor-history-ensure! ed)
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
(define (editor-render ed width busy? show-hw-cursor? #!optional (thinking "off") (login-active? #f) (shell-mode #f) (pill-label #f) (path-at? #f))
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
          (let loop ((i 0) (row-acc '()) (row-w 0) (row-idx 0) (placed? #f))
            (cond
              ((>= i len)
               (let* ((need-cur? (and (not placed?) (= cur len)))
                      (final-row (string-concat-rev
                                  (if (and need-cur? (not show-hw-cursor?))
                                      (cons "\x1b[7m \x1b[27m" row-acc)
                                      row-acc))))
                 (when need-cur?
                   (set! cur-row row-idx)
                   (set! cur-col row-w))
                 (set! rows (reverse (cons final-row rows)))))
              ((char=? (string-ref text i) #\newline)
               (let* ((at-cur? (= i cur))
                      (final-row (string-concat-rev
                                  (if (and at-cur? (not show-hw-cursor?))
                                      (cons "\x1b[7m \x1b[27m" row-acc)
                                      row-acc))))
                 (when at-cur?
                   (set! cur-row row-idx)
                   (set! cur-col row-w))
                 (set! rows (cons final-row rows))
                 (loop (+ i 1) '() 0 (+ row-idx 1) (or placed? at-cur?))))
              (else
               (receive (cp next) (utf8-decode-at text i)
                 (let* ((label (and pill-label (pill-char? cp) (pill-label (substring text i next))))
                        (label (and label (truncate-to-width label inner "…")))
                        (ch (cond (label (theme-fg 'accent label))
                                  ((and path-at? (path-at? i)) (theme-fg 'purple (substring text i next)))
                                  (else (substring text i next))))
                        (cw (if label (visible-width label) (max 1 (char-wcwidth cp))))
                        (at-cur? (= i cur))
                        (disp (if (and at-cur? (not show-hw-cursor?))
                                  (string-append "\x1b[7m" ch "\x1b[27m")
                                  ch)))
                   (if (and (> (+ row-w cw) inner) (> row-w 0))
                       (begin
                         (set! rows (cons (string-concat-rev row-acc) rows))
                         (when at-cur?
                           (set! cur-row (+ row-idx 1))
                           (set! cur-col 0))
                         (loop next (list disp) cw (+ row-idx 1) (or placed? at-cur?)))
                       (begin
                         (when at-cur?
                           (set! cur-row row-idx)
                           (set! cur-col row-w))
                         (loop next (cons disp row-acc) (+ row-w cw) row-idx (or placed? at-cur?)))))))))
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
                  session last-dir phase stream stream-sync pending-tcs tool-job tool-results reverted-once?
                  ;; Spinner state
                  sp-interval sp-frames sp-frame-idx sp-next-ms sp-label turn-start-ms
                  ;; Input decoder state
                  in-buf paste-mode? paste-buf esc-pending-ms
                  ;; Render cache
                  prev-screen prev-cols prev-rows prev-title dirty? quit?
                  ;; The prompt as a shell, command completion, the run in progress, jobs, change tracking
                  shell-mode comp run jobs vcs snap patch-job
                  ;; The jobs panel, and the pastes and images standing in the prompt
                  jobs-panel pills secret settings away
                  ;; Focus, progress/pointer VT state, askpass FIFO, egress gate, per-tool deltas & debug telemetry
                  focused? progress-state pointer? askpass ephemeral-secrets
                  egress-gate egress-allowed tool-delta-job active-diff-file
                  last-tps last-frame-ms
                  ;; /resume panel, cross-directory resume prompt, and /tree panel
                  resume-panel dir-prompt tree-panel held-model usage-panel user-job outcome)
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
  (last-dir           ts-last-dir           ts-last-dir-set!)
  (phase              ts-phase              ts-phase-set!) ;; 'idle | 'streaming | 'tool
  (stream             ts-stream             ts-stream-set!)
  (stream-sync        ts-stream-sync        ts-stream-sync-set!)  ;; #f | #(asst text-dirty? think-dirty? next-ms)
  (pending-tcs        ts-pending-tcs        ts-pending-tcs-set!)
  (tool-job           ts-tool-job           ts-tool-job-set!)
  (tool-results       ts-tool-results       ts-tool-results-set!)
  (reverted-once?     ts-reverted-once?     ts-reverted-once?-set!)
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
  (prev-title         ts-prev-title         ts-prev-title-set!)
  (dirty?             ts-dirty?             ts-dirty?-set!)
  (quit?              ts-quit?              ts-quit?-set!)
  (shell-mode         ts-shell-mode         ts-shell-mode-set!)   ;; #f | 'shared (!) | 'private (!!)
  (comp               ts-comp               ts-comp-set!)         ;; #f | (text . index); index -1: dismissed
  (run                ts-run                ts-run-set!)          ;; #f | #(start-ms up down stream-ms stream-chars stream-start changes)
  (jobs               ts-jobs               ts-jobs-set!)         ;; (checked-ms . running)
  (vcs                ts-vcs                ts-vcs-set!)          ;; 'unknown | #f | 'jj | 'git
  (snap               ts-snap               ts-snap-set!)         ;; #f | #(job kind changes)
  (patch-job          ts-patch-job          ts-patch-job-set!)    ;; #f | (job . file)
  (jobs-panel         ts-jobs-panel         ts-jobs-panel-set!)   ;; #f | #(index tall?)
  (pills              ts-pills              ts-pills-set!)        ;; the pastes and images standing in the prompt, newest first
  (secret             ts-secret             ts-secret-set!)       ;; #f | #(name why request-path typed scroll) while you are asked
  (settings           ts-settings           ts-settings-set!)     ;; #f | (tab-idx . row-idx)
  (away               ts-away               ts-away-set!)         ;; #f | (pid . k): a program that has the terminal
  (focused?           ts-focused?           ts-focused?-set!)
  (progress-state     ts-progress-state     ts-progress-state-set!)
  (pointer?           ts-pointer?           ts-pointer?-set!)
  (askpass            ts-askpass            ts-askpass-set!)      ;; #f | #(prompt fifo req typed scroll cmd)
  (ephemeral-secrets  ts-ephemeral-secrets  ts-ephemeral-secrets-set!) ;; (("password" . val) ...) for active cmd only
  (egress-gate        ts-egress-gate        ts-egress-gate-set!)  ;; #f | #(findings results edit-st mode)
  (egress-allowed     ts-egress-allowed     ts-egress-allowed-set!) ;; list of raw secret strings allowed this session
  (tool-delta-job     ts-tool-delta-job     ts-tool-delta-job-set!) ;; #f | (sj . tool-item)
  (active-diff-file   ts-active-diff-file   ts-active-diff-file-set!) ;; #f | file-change for Alt+P / Alt+E
  (last-tps           ts-last-tps           ts-last-tps-set!)       ;; #f | flonum tok/s of last completed run
  (last-frame-ms      ts-last-frame-ms      ts-last-frame-ms-set!)  ;; flonum render duration in ms
  (resume-panel       ts-resume-panel       ts-resume-panel-set!)   ;; #f | resume-panel-state
  (dir-prompt         ts-dir-prompt         ts-dir-prompt-set!)     ;; #f | #(dir cwd exists? index)
  (tree-panel         ts-tree-panel         ts-tree-panel-set!)     ;; #f | tree-panel-state
  (held-model         ts-held-model         ts-held-model-set!)     ;; #f | (prov id thinking save?) chosen during a turn
  (usage-panel        ts-usage-panel        ts-usage-panel-set!)    ;; #f | (#(provider job rows) ...) while /usage is open
  (user-job           ts-user-job           ts-user-job-set!)       ;; #f | #(sj tool-item queue): your ! or !! command
  (outcome            ts-outcome            ts-outcome-set!))       ;; #f | done | stopped | failed: the last run, until a key or focus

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
                  #f #f 'idle #f #f '() #f '() #f
                  80 #("⣾" "⣽" "⣻" "⢿" "⡿" "⣟" "⣯" "⣷") 0 0 "Thinking..." (now-ms)
                  "" #f "" #f
                  #f 0 0 #f #t #f
                  #f #f #f (cons 0 0) 'unknown #f #f
                  #f '() #f #f #f
                  #t 'clear #f #f '() #f '() #f #f
                  #f 0.0
                  #f #f #f #f #f #f #f))

;; Notes: a few words at the bottom right of the transcript, on no ground of their own,
;; that go away by themselves. The newest is the lowest. flash-msg holds them as
;; (#(until-ms text bad?) ...), newest first, or #f; flash-until-ms is when the next one goes.
(define (tui-flash-settle! ts)
  (let* ((now (now-ms))
         (all (or (ts-flash-msg ts) '()))
         (live (filter (lambda (n) (> (vector-ref n 0) now)) all)))
    (unless (= (length live) (length all)) (ts-dirty?-set! ts #t))
    (ts-flash-msg-set! ts (and (pair? live) live))
    (ts-flash-until-ms-set! ts (and (pair? live) (list-min (map (lambda (n) (vector-ref n 0)) live))))))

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
  (receive (iv frames lbl) (spinner-rotate (ts-cfg ts))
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
         (cancelled? (string=? b "[cancelled before execution]"))
         (skipped? (string=? b "[skipped due to user steering]"))
         (ei (or ti (str-last-index-of b "\n[exit ")))
         (code (and ei (not ti)
                    (let* ((rest (substring b (+ ei 7))) (cb (str-index-of rest "]")))
                      (and cb (string->number (substring rest 0 cb)))))))
    (values (if ei (substring b 0 ei) b)
            (or cancelled? (and ti #t) (and code (not (= code 0))))
            (cond (ti 'timeout) (cancelled? 'cancelled) (skipped? 'skipped) (else code)))))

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
            (vector-set! it 5 (cond (err? 'error) ((eq? end 'skipped) 'skipped) (else 'success)))
            (vector-set! it 6 (display-safe-text txt))
            (vector-set! it 7 err?)
            (vector-set! it 10 (and (not (eq? end 'skipped)) end))))))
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
               (let* ((t0 (text-of content))
                      (t (if (str-suffix? (string-append "\n\n" moved-text) t0)
                             (substring t0 0 (- (string-length t0) (string-length moved-text) 2))
                             t0)))
                 (when (> (string-length (str-trim t)) 0) (push! (vector 'user t #f)))))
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

(define (tui-install-session! ts ss)
  (tui-cancel-active! ts #t)
  (ts-steer-queue-set! ts '())
  (ts-followup-queue-set! ts '())
  (ts-session-set! ts ss)
  (ts-flips-set! ts '())
  (ts-items-set! ts (transcript->display-items (ss-items-vec ss) (ss-shell-name ss)))
  (tui-clear-selection! ts)
  (ts-follow-end?-set! ts #t)
  (ts-dirty?-set! ts #t))

(define (tui-resume! ts dir)
  (let ((ss (handle-exceptions _ #f (session-load! (ts-cfg ts) dir #t))))
    (if (not ss)
        (tui-append-item! ts (vector 'notice "Could not open that session." #t))
        (tui-install-session! ts ss))))

(define (tui-fork-from-dir! ts orig-dir)
  (let ((ss (handle-exceptions _ #f (session-fork-from-dir! (ts-cfg ts) orig-dir #t))))
    (if (not ss)
        (tui-append-item! ts (vector 'notice "Could not fork that session." #t))
        (begin
          (tui-install-session! ts ss)
          (tui-flash! ts (string-append "forked · " (session-id ss)) 1800)))))

;; When resuming a session from another directory interactively, ask whether to
;; chdir into the session's directory or fork it into the current directory.
(define (tui-resume-or-ask-dir! ts dir)
  (let* ((meta (session-read-meta dir))
         (scwd (and meta (meta-str meta "cwd")))
         (cur (current-directory)))
    (if (and scwd (> (string-length scwd) 0) (not (string=? scwd cur)))
        (let ((exists? (directory-exists? scwd)))
          (tui-close-panels! ts)
          (ts-dir-prompt-set! ts (vector dir scwd exists? (if exists? 0 1)))
          (ts-dirty?-set! ts #t))
        (tui-resume! ts dir))))

;;; ---------------------------------------------------------------------------
;;; /resume panel: Here / All tabs, Ctrl+N named toggle, path + name search,
;;; and cross-directory resume / fork dock.
;;; ---------------------------------------------------------------------------

(define-record-type resume-panel-state
  (make-resume-panel entries scope named-mode shown index query cwd)
  resume-panel-state?
  (entries    rp-entries)
  (scope      rp-scope      rp-scope-set!)      ; 'here | 'all
  (named-mode rp-named-mode rp-named-mode-set!) ; 'all | 'named | 'unnamed
  (shown      rp-shown      rp-shown-set!)
  (index      rp-index      rp-index-set!)
  (query      rp-query      rp-query-set!)
  (cwd        rp-cwd))

(define (rp-refilter! rp)
  (let* ((cwd (rp-cwd rp))
         (scope (rp-scope rp))
         (nmode (rp-named-mode rp))
         (q (str-trim (rp-query rp)))
         (by-scope (filter (lambda (e)
                             (let* ((m (cdr e))
                                    (ecwd (meta-str m "cwd"))
                                    (named? (eq? (json-alist-ref m "named" #f) #t)))
                               (and (or (eq? scope 'all) (string=? ecwd cwd))
                                    (case nmode
                                      ((named)   named?)
                                      ((unnamed) (not named?))
                                      (else      #t)))))
                           (rp-entries rp)))
         (filtered
          (if (= (string-length q) 0)
              by-scope
              (let ((scored
                     (filter-map
                      (lambda (e)
                        (let* ((m (cdr e))
                               (ecwd (meta-str m "cwd"))
                               (hay (string-append (meta-str m "name") " "
                                                   (meta-str m "id") " "
                                                   ecwd " " (shorten-home ecwd)))
                               (sc (fuzzy-score q hay)))
                          (and sc (cons sc e))))
                      by-scope)))
                (map cdr (sort scored (lambda (a b) (> (car a) (car b)))))))))
    (rp-shown-set! rp filtered)
    (rp-index-set! rp (if (null? filtered) 0 (min (rp-index rp) (- (length filtered) 1))))))

(define (tui-open-resume-picker! ts)
  (tui-close-panels! ts)
  (let ((entries (sessions-list))
        (cwd (current-directory)))
    (if (null? entries)
        (tui-append-item! ts (vector 'notice "No sessions yet." #f))
        (let* ((has-here? (and (any (lambda (e) (string=? (meta-str (cdr e) "cwd") cwd)) entries) #t))
               (rp (make-resume-panel entries (if has-here? 'here 'all) 'all '() 0 "" cwd)))
          (rp-refilter! rp)
          (ts-resume-panel-set! ts rp)
          (ts-dirty?-set! ts #t)))))

(define (rp-render rp width max-height)
  (let* ((dim (lambda (s) (theme-fg 'dim s)))
         (acc (lambda (s) (theme-fg 'accent s)))
         (inner (max 10 (- width 2)))
         (max-vis (max 1 (min 10 (- max-height 8))))
         (shown (rp-shown rp))
         (cnt (length shown))
         (idx (if (= cnt 0) 0 (max 0 (min (rp-index rp) (- cnt 1)))))
         (start (max 0 (min (- idx (quotient max-vis 2)) (max 0 (- cnt max-vis)))))
         (end (min cnt (+ start max-vis)))
         (vis (take (drop shown start) (max 0 (- end start))))
         (now (now-epoch))
         (scope (rp-scope rp))
         (nmode (rp-named-mode rp))
         (tab-idx (if (eq? scope 'here) 0 1))
         (tab-rows (render-tab-bar "Sessions" '("Here" "All") tab-idx width))
         (q (rp-query rp))
         (badge (case nmode
                  ((named)   (string-append "   " (theme-fg 'accent "named only")))
                  ((unnamed) (string-append "   " (theme-fg 'muted "unnamed only")))
                  (else      "")))
         (qline (truncate-to-width
                 (string-append " " (acc "┃ ")
                                (if (= (string-length q) 0)
                                    (string-append "\x1b[7m \x1b[27m" (dim "Filter name or path…"))
                                    (string-append q "\x1b[7m \x1b[27m"))
                                badge)
                 width "…"))
         (label-of (lambda (m)
                     (let ((nm (meta-str m "name")))
                       (terminal-label (if (string=? nm "") (meta-str m "id") nm)))))
         (lbl-w (min (max 14 (if (null? vis) 14 (list-max (map (lambda (e) (visible-width (label-of (cdr e)))) vis) 14)))
                     (max 12 (quotient inner 2))))
         (rows
          (if (= cnt 0)
              (list (string-append "   " (dim (if (and (eq? scope 'here) (= (string-length (str-trim q)) 0) (eq? nmode 'all))
                                                  "No sessions in this directory (press tab for All)"
                                                  "No matching sessions"))))
              (let loop ((es vis) (i start) (out '()))
                (if (null? es)
                    (reverse out)
                    (let* ((e (car es))
                           (m (cdr e))
                           (sel? (= i idx))
                           (named? (eq? (json-alist-ref m "named" #f) #t))
                           (ecwd (meta-str m "cwd"))
                           (here? (string=? ecwd (rp-cwd rp)))
                           (lbl (truncate-to-width (label-of m) lbl-w "…"))
                           (pad (make-string (max 0 (- lbl-w (visible-width lbl))) #\space))
                           (meta-parts
                            (filter identity
                                    (list (dim (age-string (- now (meta-int m "updated" now))))
                                          (dim (string-append (number->string (meta-int m "turns" 0)) "t"))
                                          (and named? (eq? nmode 'all) (theme-fg 'change "named"))
                                          (and (eq? scope 'all)
                                               (if here?
                                                   (theme-fg 'success "here")
                                                   (dim (terminal-label (shorten-home ecwd))))))))
                           (desc (if (>= inner 32)
                                     (string-append pad "   " (str-join meta-parts (dim " · ")))
                                     "")))
                      (loop (cdr es) (+ i 1)
                            (cons (truncate-to-width
                                   (string-append " " (if sel? (acc "› ") "  ")
                                                  (if sel? (acc (theme-bold lbl)) lbl) desc)
                                   width "…")
                                  out)))))))
         (n-hint (case nmode ((named) "named") ((unnamed) "unnamed") (else "all")))
         (help (string-append "ctrl+n " n-hint)))
    (wrap-panel-chrome
     (append
      (cons "" tab-rows)
      (list qline "")
      (if (> start 0) (list (string-append "     " (dim (string-append "↑ " (number->string start) " more")))) '())
      rows
      (if (< end cnt) (list (string-append "     " (dim (string-append "↓ " (number->string (- cnt end)) " more")))) '())
      (list "" (truncate-to-width (string-append " " (dim help)) width "…")))
     width)))

(define (tui-handle-resume-panel-key! ts key)
  (let* ((rp (ts-resume-panel ts))
         (cnt (length (rp-shown rp))))
    (cond
      ((or (eq? key 'esc) (eq? key 'ctrl-c))
       (ts-resume-panel-set! ts #f))
      ((or (eq? key 'tab) (eq? key 'shift-tab))
       (rp-scope-set! rp (if (eq? (rp-scope rp) 'here) 'all 'here))
       (rp-index-set! rp 0)
       (rp-refilter! rp))
      ((eq? key 'ctrl-n)
       (rp-named-mode-set! rp (case (rp-named-mode rp)
                                ((all) 'named)
                                ((named) 'unnamed)
                                (else 'all)))
       (rp-index-set! rp 0)
       (rp-refilter! rp))
      ((eq? key 'enter)
       (if (> cnt 0)
           (let ((dir (car (list-ref (rp-shown rp) (rp-index rp)))))
             (ts-resume-panel-set! ts #f)
             (tui-resume-or-ask-dir! ts dir))
           (ts-resume-panel-set! ts #f)))
      ((eq? key 'up)
       (when (> cnt 0) (rp-index-set! rp (modulo (- (rp-index rp) 1) cnt))))
      ((eq? key 'down)
       (when (> cnt 0) (rp-index-set! rp (modulo (+ (rp-index rp) 1) cnt))))
      ((eq? key 'page-up)
       (when (> cnt 0) (rp-index-set! rp (max 0 (- (rp-index rp) 10)))))
      ((eq? key 'page-down)
       (when (> cnt 0) (rp-index-set! rp (min (- cnt 1) (+ (rp-index rp) 10)))))
      ((eq? key 'ctrl-u)
       (rp-query-set! rp "")
       (rp-index-set! rp 0)
       (rp-refilter! rp))
      ((eq? key 'backspace)
       (let ((q (rp-query rp)))
         (when (> (string-length q) 0)
           (rp-query-set! rp (substring q 0 (utf8-prev-index q (string-length q))))
           (rp-index-set! rp 0)
           (rp-refilter! rp))))
      ((string? key)
       (rp-query-set! rp (string-append (rp-query rp) key))
       (rp-index-set! rp 0)
       (rp-refilter! rp)))
    (ts-dirty?-set! ts #t)))

(define (dir-prompt-render ts width)
  (let* ((dp (ts-dir-prompt ts))
         (scwd (terminal-label (vector-ref dp 1)))
         (exists? (vector-ref dp 2))
         (idx (vector-ref dp 3))
         (cur (terminal-label (current-directory)))
         (dim (lambda (s) (theme-fg 'dim s)))
         (acc (lambda (s) (theme-fg 'accent s)))
         (row0 (string-append " " (if (= idx 0) (acc "› ") "  ")
                              (cond
                                ((not exists?) (dim (string-append "Session directory: " scwd " (missing)")))
                                ((= idx 0) (acc (string-append "Session directory: " scwd)))
                                (else (theme-fg 'text (string-append "Session directory: " scwd))))))
         (row1 (string-append " " (if (= idx 1) (acc "› ") "  ")
                              (if (= idx 1)
                                  (acc (string-append "Current directory: " cur))
                                  (theme-fg 'text (string-append "Current directory: " cur)))
                              (dim " (fork: new session ID, original kept)"))))
    (wrap-panel-chrome
     (map (lambda (l) (truncate-to-width l width "…"))
          (list ""
                (string-append " " (theme-fg 'strong (theme-bold "Resume in which directory?")))
                ""
                row0
                row1))
     width)))

(define (tui-handle-dir-prompt-key! ts key)
  (let* ((dp (ts-dir-prompt ts))
         (dir (vector-ref dp 0))
         (scwd (vector-ref dp 1))
         (exists? (vector-ref dp 2))
         (idx (vector-ref dp 3)))
    (cond
      ((or (eq? key 'esc) (eq? key 'ctrl-c))
       (ts-dir-prompt-set! ts #f))
      ((or (eq? key 'up) (eq? key 'down) (eq? key 'tab))
       (vector-set! dp 3 (if (= idx 0) 1 0)))
      ((eq? key 'enter)
       (if (= idx 0)
           (if (not exists?)
               (tui-flash! ts "directory no longer exists" 1800 #t)
               (let ((ok? (handle-exceptions _ #f (change-directory scwd) #t)))
                 (if (not ok?)
                     (tui-flash! ts "could not enter directory" 1800 #t)
                     (begin
                       (ts-dir-prompt-set! ts #f)
                       (ts-branch-set! ts (fast-git-branch))
                       (ts-vcs-set! ts 'unknown)
                       (when (tty-isatty?) (tty-write-all (tui-osc7-seq)))
                       (tui-resume! ts dir)
                       (tui-flash! ts (string-append "resumed · " (shorten-home scwd)) 1800)))))
           (begin
             (ts-dir-prompt-set! ts #f)
             (tui-fork-from-dir! ts dir)))))
    (ts-dirty?-set! ts #t)))

;;; ---------------------------------------------------------------------------
;;; /tree panel (Esc Esc on empty idle prompt): non-destructive branch & fork
;;; ---------------------------------------------------------------------------

(define-record-type tree-panel-state
  (make-tree-panel filter rows shown index query)
  tree-panel-state?
  (filter trp-filter trp-filter-set!)  ; 'all | 'prompts | 'branches
  (rows   trp-rows   trp-rows-set!)    ; list of #(node prefix active? head? leaf? branch-here?)
  (shown  trp-shown  trp-shown-set!)
  (index  trp-index  trp-index-set!)
  (query  trp-query  trp-query-set!))

(define (tree-build-rows nodes head filter-mode)
  (let ((kids-ht (make-hash-table =)))
    (for-each (lambda (n)
                (let ((p (tn-parent n)))
                  (hash-table-set! kids-ht p (cons n (hash-table-ref/default kids-ht p '())))))
              nodes)
    (define (children-of id) (reverse (hash-table-ref/default kids-ht id '())))
    (let* ((roots (children-of 0))
           (active-chain (or (tree-chain nodes head #f) '()))
           (active-ids (map tn-id active-chain))
           (has-branches? (or (> (length roots) 1)
                              (and (any (lambda (n) (> (length (children-of (tn-id n))) 1)) nodes) #t)))
           (out '()))
      (define (walk kids guides)
        (let ((len (length kids)))
          (let loop ((ks kids) (i 0))
            (when (pair? ks)
              (let* ((n (car ks))
                     (id (tn-id n))
                     (last? (= i (- len 1)))
                     (branch-here? (> len 1))
                     (prefix (cond
                               ((not has-branches?) "")
                               (branch-here? (string-append guides (if last? "└─ " "├─ ")))
                               (else guides)))
                     (next-guides (cond
                                    ((not has-branches?) "")
                                    (branch-here? (string-append guides (if last? "   " "│  ")))
                                    (else guides)))
                     (sub (children-of id))
                     (leaf? (null? sub))
                     (head? (= id head))
                     (active? (and (memv id active-ids) #t))
                     (branch-point? (> (length sub) 1))
                     (keep? (case filter-mode
                              ((prompts)  (or (eq? (tn-kind n) 'user) branch-point? head? leaf?))
                              ((branches) (or branch-point? branch-here? head? leaf?))
                              (else #t))))
                (when keep?
                  (set! out (cons (vector n prefix active? head? leaf? branch-here?) out)))
                (walk sub next-guides)
                (loop (cdr ks) (+ i 1)))))))
      (walk roots "")
      (reverse out))))

(define (trp-refilter! tp ss #!optional (prefer-id #f))
  (let* ((rows (tree-build-rows (ss-tree-nodes ss) (ss-tree-head ss) (trp-filter tp)))
         (q (str-trim (trp-query tp)))
         (filtered
          (if (= (string-length q) 0)
              rows
              (let ((scored
                     (filter-map
                      (lambda (r)
                        (let* ((n (vector-ref r 0))
                               (hay (string-append (symbol->string (tn-kind n)) " " (tn-label n)))
                               (sc (fuzzy-score q hay)))
                          (and sc (cons sc r))))
                      rows)))
                (map cdr (sort scored (lambda (a b) (> (car a) (car b))))))))
         (find-id (lambda (target)
                    (and target
                         (let loop ((xs filtered) (i 0))
                           (cond ((null? xs) #f)
                                 ((= (tn-id (vector-ref (car xs) 0)) target) i)
                                 (else (loop (cdr xs) (+ i 1)))))))))
    (trp-rows-set! tp rows)
    (trp-shown-set! tp filtered)
    (trp-index-set! tp (or (find-id prefer-id)
                           (and (= (string-length q) 0) (find-id (ss-tree-head ss)))
                           (if (null? filtered) 0 (min (trp-index tp) (- (length filtered) 1)))))))

(define (tui-open-tree-panel! ts)
  (let ((ss (ts-session ts)))
    (cond
      ((not (eq? (ts-phase ts) 'idle))
       (tui-flash! ts "wait for the run to finish" 1400))
      ((not ss)
       (tui-flash! ts "no turns yet" 1400))
      (else
       (tui-take-up-edit! ts ss)
       (session-tree-sync! ss)
       (if (null? (ss-tree-nodes ss))
           (tui-flash! ts "no turns yet" 1400)
           (begin
             (tui-close-panels! ts)
             (let ((tp (make-tree-panel 'all '() '() 0 "")))
               (trp-refilter! tp ss (ss-tree-head ss))
               (ts-tree-panel-set! ts tp)
               (ts-dirty?-set! ts #t))))))))

(define (trp-render tp width max-height)
  (let* ((dim (lambda (s) (theme-fg 'dim s)))
         (acc (lambda (s) (theme-fg 'accent s)))
         (max-vis (max 1 (min 12 (- max-height 8))))
         (shown (trp-shown tp))
         (cnt (length shown))
         (idx (if (= cnt 0) 0 (max 0 (min (trp-index tp) (- cnt 1)))))
         (start (max 0 (min (- idx (quotient max-vis 2)) (max 0 (- cnt max-vis)))))
         (end (min cnt (+ start max-vis)))
         (vis (take (drop shown start) (max 0 (- end start))))
         (tab-idx (case (trp-filter tp) ((all) 0) ((prompts) 1) (else 2)))
         (tab-rows (render-tab-bar "Tree" '("All" "Prompts" "Branches") tab-idx width))
         (q (trp-query tp))
         (pos-str (if (> cnt 0)
                      (string-append "   " (dim (string-append "(" (number->string (+ idx 1)) "/" (number->string cnt) ")")))
                      ""))
         (qline (truncate-to-width
                 (string-append " " (acc "┃ ")
                                (if (= (string-length q) 0)
                                    (string-append "\x1b[7m \x1b[27m" (dim "Search…"))
                                    (string-append q "\x1b[7m \x1b[27m"))
                                pos-str)
                 width "…"))
         (rows
          (if (= cnt 0)
              (list (string-append "   " (dim "No matching turns")))
              (let loop ((rs vis) (i start) (out '()))
                (if (null? rs)
                    (reverse out)
                    (let* ((r (car rs))
                           (n (vector-ref r 0))
                           (pfx (vector-ref r 1))
                           (head? (vector-ref r 3))
                           (leaf? (vector-ref r 4))
                           (sel? (= i idx))
                           (kind (tn-kind n))
                           (lbl (terminal-label (tn-label n)))
                           (glyph (case kind
                                    ((user)      (theme-fg 'accent "┃ "))
                                    ((tool)      (string-append (theme-fg (if (tn-err? n) 'error 'success)
                                                                          (if (tn-err? n) "× " "▪ "))
                                                                (dim "$ ")))
                                    ((edit)      (theme-fg 'change "✎ "))
                                    (else        (dim "· "))))
                           (tag (cond
                                  (head? (theme-fg 'success "current"))
                                  (leaf? (theme-fg 'change "branch"))
                                  (else  "")))
                           (tag-w (visible-width tag))
                           (lead (string-append " " (if sel? (acc "› ") "  ") (dim pfx) glyph))
                           (lead-w (visible-width lead))
                           (room (max 6 (- width lead-w (if (> tag-w 0) (+ tag-w 3) 1))))
                           (body-txt (truncate-to-width (if (string=? lbl "") (symbol->string kind) lbl) room "…"))
                           (styled-body (cond
                                          (sel? (acc (theme-bold body-txt)))
                                          ((eq? kind 'user) (theme-fg 'strong body-txt))
                                          ((eq? kind 'tool) (theme-fg (if (tn-err? n) 'strong 'tool-title) body-txt))
                                          ((eq? kind 'edit) (theme-fg 'change body-txt))
                                          (else (theme-fg 'muted body-txt))))
                           (left (string-append lead styled-body))
                           (full (if (> tag-w 0)
                                     (string-append left
                                                    (make-string (max 2 (- width 1 tag-w (visible-width left))) #\space)
                                                    tag)
                                     left)))
                      (loop (cdr rs) (+ i 1)
                            (cons (truncate-to-width full width "…") out)))))))
         (help "←→ branch · ctrl+f fork"))
    (wrap-panel-chrome
     (append
      (cons "" tab-rows)
      (list qline "")
      (if (> start 0) (list (string-append "     " (dim (string-append "↑ " (number->string start) " more")))) '())
      rows
      (if (< end cnt) (list (string-append "     " (dim (string-append "↓ " (number->string (- cnt end)) " more")))) '())
      (list "" (truncate-to-width (string-append " " (dim help)) width "…")))
     width)))

(define (tui-tree-apply! ts node fork?)
  (let* ((ss (ts-session ts))
         (ed (ts-editor ts))
         (is-user? (eq? (tn-kind node) 'user))
         (target-id (if is-user? (tn-parent node) (tn-id node)))
         (prefill (and is-user? (or (tn-text node) (tn-label node)))))
    (ts-tree-panel-set! ts #f)
    (if fork?
        (let ((new-ss (handle-exceptions _ #f (session-fork-at-node! (ts-cfg ts) ss target-id #t))))
          (if (not new-ss)
              (tui-append-item! ts (vector 'notice "Could not fork from that turn." #t))
              (begin
                (tui-install-session! ts new-ss)
                (when prefill
                  (ed-text-set! ed prefill)
                  (ed-cursor-set! ed (string-length prefill))
                  (tui-absorb-shell-prefix! ts))
                (tui-flash! ts (string-append "forked · " (session-id new-ss)) 1800))))
        (if (and (not is-user?) (= target-id (ss-tree-head ss)))
            (ts-dirty?-set! ts #t)
            (if (not (handle-exceptions _ #f (session-tree-checkout! ss target-id)))
                (tui-append-item! ts (vector 'notice "Could not switch to that turn." #t))
                (begin
                  (ts-flips-set! ts '())
                  (ts-items-set! ts (transcript->display-items (ss-items-vec ss) (ss-shell-name ss)))
                  (tui-clear-selection! ts)
                  (ts-follow-end?-set! ts #t)
                  (if prefill
                      (begin
                        (ed-text-set! ed prefill)
                        (ed-cursor-set! ed (string-length prefill))
                        (tui-absorb-shell-prefix! ts)
                        (tui-flash! ts "tree · rewound to prompt" 1600))
                      (tui-flash! ts "tree · branched" 1600))))))))

(define (tui-handle-tree-panel-key! ts key)
  (let* ((tp (ts-tree-panel ts))
         (ss (ts-session ts))
         (shown (trp-shown tp))
         (cnt (length shown))
         (sel-id (and (> cnt 0) (tn-id (vector-ref (list-ref shown (trp-index tp)) 0)))))
    (define (jump-branch! dir)
      (when (> cnt 0)
        (let* ((cur (trp-index tp))
               (tip? (lambda (i)
                       (let ((r (list-ref shown i)))
                         (or (vector-ref r 3) (vector-ref r 4))))))
          (let loop ((step 1))
            (when (< step cnt)
              (let ((j (modulo (+ cur (* dir step)) cnt)))
                (if (tip? j)
                    (trp-index-set! tp j)
                    (loop (+ step 1)))))))))
    (cond
      ((or (eq? key 'esc) (eq? key 'ctrl-c))
       (ts-tree-panel-set! ts #f))
      ((eq? key 'tab)
       (trp-filter-set! tp (case (trp-filter tp) ((all) 'prompts) ((prompts) 'branches) (else 'all)))
       (trp-refilter! tp ss sel-id))
      ((eq? key 'shift-tab)
       (trp-filter-set! tp (case (trp-filter tp) ((all) 'branches) ((branches) 'prompts) (else 'all)))
       (trp-refilter! tp ss sel-id))
      ((or (eq? key 'enter) (eq? key 'ctrl-f))
       (if (> cnt 0)
           (tui-tree-apply! ts (vector-ref (list-ref shown (trp-index tp)) 0) (eq? key 'ctrl-f))
           (ts-tree-panel-set! ts #f)))
      ((eq? key 'up)
       (when (> cnt 0) (trp-index-set! tp (modulo (- (trp-index tp) 1) cnt))))
      ((eq? key 'down)
       (when (> cnt 0) (trp-index-set! tp (modulo (+ (trp-index tp) 1) cnt))))
      ((eq? key 'left)  (jump-branch! -1))
      ((eq? key 'right) (jump-branch! 1))
      ((eq? key 'page-up)
       (when (> cnt 0) (trp-index-set! tp (max 0 (- (trp-index tp) 10)))))
      ((eq? key 'page-down)
       (when (> cnt 0) (trp-index-set! tp (min (- cnt 1) (+ (trp-index tp) 10)))))
      ((eq? key 'ctrl-u)
       (trp-query-set! tp "")
       (trp-refilter! tp ss sel-id))
      ((eq? key 'backspace)
       (let ((q (trp-query tp)))
         (when (> (string-length q) 0)
           (trp-query-set! tp (substring q 0 (utf8-prev-index q (string-length q))))
           (trp-refilter! tp ss sel-id))))
      ((string? key)
       (trp-query-set! tp (string-append (trp-query tp) key))
       (trp-refilter! tp ss)))
    (ts-dirty?-set! ts #t)))

(define (tui-ensure-session! ts)
  (or (ts-session ts)
      (let ((ss (session-create! (ts-cfg ts) #t)))
        (ts-session-set! ts ss)
        ss)))

(define (tui-any-panel-open? ts)
  (or (ts-picker ts) (ts-model-panel ts) (ts-thinking-panel ts)
      (ts-jobs-panel ts) (ts-settings ts)
      (ts-resume-panel ts) (ts-dir-prompt ts) (ts-tree-panel ts) (ts-usage-panel ts)))

(define (tui-close-panels! ts)
  (when (ts-model-panel ts)
    (mp-dispose! (ts-model-panel ts))
    (ts-model-panel-set! ts #f))
  (ts-thinking-panel-set! ts #f)
  (ts-jobs-panel-set! ts #f)
  (ts-settings-set! ts #f)
  (ts-picker-set! ts #f)
  (ts-resume-panel-set! ts #f)
  (ts-dir-prompt-set! ts #f)
  (ts-tree-panel-set! ts #f)
  (when (ts-usage-panel ts)
    (usage-abort! (ts-usage-panel ts))
    (ts-usage-panel-set! ts #f)))

(define (tui-has-queued? ts)
  (or (pair? (ts-steer-queue ts)) (pair? (ts-followup-queue ts))))

;; The model works, or a command of yours runs: the spinner turns.
(define (tui-working? ts)
  (or (memq (ts-phase ts) '(streaming tool)) (ts-user-job ts)))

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
;; summed over every call of the run. Speed is output tokens over the time the calls
;; took, from request to last event: output a provider does not stream, such as hidden
;; reasoning or the arguments of a call, is generated in that time as well. While a call
;; still streams, its output is estimated at four characters a token.
;; Slots: #(0:start-ms 1:in 2:out 3:call-ms 4:live-chars 5:call-start-ms 6:changes
;;          7:cached 8:ttft-ms 9:calls 10:cost-usd 11:start-wall)
(define (tui-run-begin! ts)
  (ts-outcome-set! ts #f)
  (unless (ts-run ts)
    (ts-run-set! ts (vector (now-ms) 0 0 0 0 #f (vector 'changes #f #f '())
                            0 #f 0 0.0 (sys-wall-clock #f)))))

(define (tui-run-delta! ts text)
  (let ((r (ts-run ts)))
    (when r
      (let ((now (now-ms)))
        (unless (vector-ref r 8) (vector-set! r 8 (max 0 (- now (vector-ref r 0)))))
        (vector-set! r 4 (+ (vector-ref r 4) (string-length text)))))))

(define (tui-run-call-end! ts usage)
  (let ((r (ts-run ts))
        (ss (ts-session ts)))
    (when r
      (when (vector-ref r 5)
        (vector-set! r 3 (+ (vector-ref r 3) (max 0 (- (now-ms) (vector-ref r 5))))))
      (vector-set! r 5 #f)
      (vector-set! r 4 0)
      (vector-set! r 9 (+ (vector-ref r 9) 1))
      (when usage
        (let ((in-t (vector-ref usage 0))
              (ca-t (vector-ref usage 1))
              (out-t (vector-ref usage 2)))
          (vector-set! r 1 (+ (vector-ref r 1) in-t))
          (vector-set! r 7 (+ (vector-ref r 7) ca-t))
          (vector-set! r 2 (+ (vector-ref r 2) out-t))
          (when ss
            (vector-set! r 10 (+ (vector-ref r 10)
                                 (estimate-cost-usd (ss-model ss) in-t ca-t out-t)))))))))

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
           (fmt-duration (quotient (max 0 (- now (vector-ref r 0))) 1000))
           (if (> (+ (vector-ref r 1) (vector-ref r 2)) 0)
               (string-append " · ↑" (fmt-tokens (vector-ref r 1)) " ↓" (fmt-tokens (vector-ref r 2))) "")
           (if tps
               (string-append " · " (if live? "~" "") (number->string (inexact->exact (round tps))) " tok/s")
               ""))))))

;; Dimmed post-turn telemetry row shown beneath completed runs when *debug-view?* is #t.
(define (render-run-stats-row item width)
  (let* ((wall      (vector-ref item 1))
         (dur-ms    (vector-ref item 2))
         (ttft-ms   (vector-ref item 3))
         (in-tok    (vector-ref item 4))
         (ca-tok    (vector-ref item 5))
         (out-tok   (vector-ref item 6))
         (cost      (vector-ref item 8))
         (calls     (vector-ref item 9))
         (proto     (vector-ref item 10))
         (tps       (vector-ref item 11))
         (cache-pct (and (> in-tok 0) (> ca-tok 0)
                         (min 100 (inexact->exact (round (* 100.0 (/ ca-tok in-tok)))))))
         (tok-str   (and (> (+ in-tok out-tok) 0)
                         (string-append "↑" (fmt-tokens in-tok)
                                        (if cache-pct (string-append " (" (number->string cache-pct) "% cached)") "")
                                        " ↓" (fmt-tokens out-tok))))
         (tps-str   (and (number? tps) (> tps 0.0)
                         (string-append (fmt-fixed tps 1) " tok/s")))
         (cost-str  (and (number? cost) (> cost 0.0)
                         (string-append "$" (fmt-fixed cost 4)
                                        (if (memq proto '(claude-code codex)) " (sub)" ""))))
         (call-str  (and (> calls 0)
                         (string-append (number->string calls) (if (= calls 1) " call" " calls"))))
         (parts (filter identity
                        (list (and (string? wall) (> (string-length wall) 0) wall)
                              (fmt-precise-ms dur-ms)
                              (and (integer? ttft-ms) (string-append "ttft " (fmt-precise-ms ttft-ms)))
                              tok-str
                              tps-str
                              cost-str
                              call-str
                              (and proto (symbol->string proto))))))
    (truncate-to-width (string-append (gutter-pad) (theme-fg 'dim (str-join parts " · "))) width "…")))

(define (tui-run-end! ts interrupted? #!optional (failed? #f))
  (when (ts-run ts)
    (let* ((r (ts-run ts))
           (now (now-ms))
           (dur-ms (max 0 (- now (vector-ref r 0))))
           (dur (quotient dur-ms 1000))
           (in-tok (vector-ref r 1))
           (out-tok (vector-ref r 2))
           (stream-ms (vector-ref r 3))
           (ca-tok (vector-ref r 7))
           (ttft-ms (vector-ref r 8))
           (calls (vector-ref r 9))
           (cost (vector-ref r 10))
           (eff-ms (if (> stream-ms 0) stream-ms dur-ms))
           (tps (and (> out-tok 0) (>= eff-ms 10) (/ out-tok (/ eff-ms 1000.0))))
           (ss (ts-session ts)))
      (when tps (ts-last-tps-set! ts tps))
      (when (and *debug-view?* (> calls 0))
        (tui-append-item!
         ts
         (vector 'run-stats (sys-wall-clock #f) dur-ms ttft-ms
                 in-tok ca-tok out-tok stream-ms cost calls
                 (and ss (ss-proto ss)) tps)))
      (ts-run-set! ts #f)
      (ts-dirty?-set! ts #t)
      (tui-emit-progress! ts (if failed? 'error 'clear))
      (ts-outcome-set! ts (cond (interrupted? 'stopped) (failed? 'failed) (else 'done)))
      (when interrupted? (tui-append-item! ts (vector 'notice "Interrupted" #f)))
      (unless interrupted?
        (tui-alert! ts (string-append (tui-project-name) (if failed? ": failed after " ": done in ") (fmt-duration dur))
                    (tui-last-line ts (if failed? 'notice 'assistant)))))))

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
    ("/tree"       ""           "branch or fork from an earlier turn")
    ("/name"       "[text]"     "name this session")
    ("/new"        ""           "start a new session")
    ("/clear"      ""           "start a new session")
    ("/jobs"       ""           "what runs in the background")
    ("/usage"      ""           "plan and credit use per provider")
    ("/settings"   ""           "what config.sexp holds")
    ("/debug"      ""           "toggle debug telemetry (tok/s, ms timings, timestamps)")
    ("/transcript" ""           "where the model's memory is, and the meter")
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

(define (render-completion-rows matches idx width max-rows #!optional (name-slot 'text))
  (let* ((n (length matches))
         (vis (max 1 (min n max-rows)))
         (start (max 0 (min (- idx (quotient vis 2)) (- n vis))))
         (label (lambda (e) (if (string=? (cadr e) "") (car e) (string-append (car e) " " (cadr e)))))
         (name-w (list-max (map (lambda (e) (string-length (label e))) matches) 0)))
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
                                        (theme-fg (if sel? 'accent name-slot) (car e))
                                        (if (string=? (cadr e) "") "" (theme-fg 'dim (string-append " " (cadr e))))
                                        pad "   " (theme-fg 'dim (caddr e)))
                         width "…")
                        acc)))))))

;;; ---------------------------------------------------------------------------
;;; Paths: Tab completes the word before the cursor, the prompt draws the ones that exist
;;; ---------------------------------------------------------------------------

;; ~/ at the start of a path is $HOME, for looking only: the prompt keeps the ~.
(define (expand-home path)
  (if (str-prefix? "~/" path)
      (string-append (or (get-environment-variable "HOME") "") (substring path 1))
      path))

(define (prompt-space? c) (memv c '(#\space #\tab #\newline #\return)))

;; The paths word could become, sorted: its directory part, then each entry whose name
;; starts with the rest. A directory ends with /. Dotfiles only when the rest starts with
;; a dot.
(define (path-completions word)
  (let* ((slash (str-last-index-of word "/"))
         (dir-part (if slash (substring word 0 (+ slash 1)) ""))
         (rest (if slash (substring word (+ slash 1)) word))
         (dir (if (string=? dir-part "") "." (expand-home dir-part))))
    (sort (filter-map (lambda (n)
                        (and (str-prefix? rest n)
                             (or (str-prefix? "." rest) (not (str-prefix? "." n)))
                             (string-append dir-part n
                                            (if (directory-exists? (make-pathname dir n)) "/" ""))))
                      (handle-exceptions _ '() (directory dir #t)))
          string<?)))

;; The longest start every string shares, cut back to a character boundary.
(define (common-prefix strs)
  (let* ((s (car strs))
         (n (let loop ((ts (cdr strs)) (n (string-length s)))
              (if (null? ts)
                  n
                  (loop (cdr ts)
                        (let ((t (car ts)))
                          (let same ((i 0))
                            (if (and (< i n) (< i (string-length t)) (char=? (string-ref s i) (string-ref t i)))
                                (same (+ i 1))
                                i))))))))
    (let back ((n n))
      (if (and (> n 0) (< n (string-length s))
               (= (bitwise-and (char->integer (string-ref s n)) #xC0) #x80))
          (back (- n 1))
          (substring s 0 n)))))

;; The paths Tab steps through, #(text start paths index), while the prompt is text.
(define *path-steps* #f)

(define (tui-path-steps ts)
  (and *path-steps* (string=? (vector-ref *path-steps* 0) (ed-text (ts-editor ts))) *path-steps*))

;; Tab on the word before the cursor: one match completes it, several complete what they
;; share, and when that adds nothing, Tab and Shift+Tab step through them.
(define (tui-complete-path! ts delta)
  (let* ((ed (ts-editor ts))
         (text (ed-text ed))
         (cur (ed-cursor ed))
         (steps (tui-path-steps ts))
         (start (if steps
                    (vector-ref steps 1)
                    (let back ((i cur))
                      (if (and (> i 0) (not (prompt-space? (string-ref text (- i 1))))) (back (- i 1)) i))))
         (paths (if steps (vector-ref steps 2) (path-completions (substring text start cur))))
         (index (cond (steps (modulo (+ (vector-ref steps 3) delta) (length paths)))
                      ((and (pair? paths) (pair? (cdr paths))
                            (= (string-length (common-prefix paths)) (- cur start)))
                       (if (> delta 0) 0 (- (length paths) 1)))
                      (else #f)))
         (word (cond (index (list-ref paths index))
                     ((pair? paths) (common-prefix paths))
                     (else #f))))
    (when word
      (let ((new (string-append (substring text 0 start) word (substring text cur))))
        (ed-text-set! ed new)
        (ed-cursor-set! ed (+ start (string-length word)))
        (set! *path-steps* (and index (vector new start paths index)))
        (ts-dirty?-set! ts #t)))))

;; The words of text that name a file or directory, as (start . end) without the
;; punctuation around them. Kept for the text it was found for, so redrawing the same
;; prompt looks nothing up.
(define *prompt-paths* (cons #f '()))

(define (prompt-path-spans text)
  (unless (equal? (car *prompt-paths*) text)
    (set! *prompt-paths*
      (cons text
            (let ((len (string-length text)))
              (let loop ((i 0) (acc '()))
                (cond
                  ((>= i len) (reverse acc))
                  ((prompt-space? (string-ref text i)) (loop (+ i 1) acc))
                  (else
                   (let* ((end (let scan ((j i)) (if (or (>= j len) (prompt-space? (string-ref text j))) j (scan (+ j 1)))))
                          (s (let trim ((s i)) (if (and (< s end) (memv (string-ref text s) '(#\( #\" #\' #\`))) (trim (+ s 1)) s)))
                          (e (let trim ((e end))
                               (if (and (> e s) (memv (string-ref text (- e 1)) '(#\) #\" #\' #\` #\. #\, #\; #\: #\! #\?)))
                                   (trim (- e 1))
                                   e))))
                     (loop end (if (and (< s e) (handle-exceptions _ #f (file-exists? (expand-home (substring text s e)))))
                                   (cons (cons s e) acc)
                                   acc))))))))))
  (cdr *prompt-paths*))

;; A line is a command when its first word starts with / and is not a path. No command
;; has a second /; a path has one, or names something that exists.
(define (slash-command-text? text)
  (and (str-prefix? "/" text)
       (let* ((len (string-length text))
              (word (substring text 0 (let scan ((i 0)) (if (or (>= i len) (prompt-space? (string-ref text i))) i (scan (+ i 1)))))))
         (or (and (assoc word *slash-commands*) #t)
             (not (or (str-index-of word "/" 1) (handle-exceptions _ #f (file-exists? word))))))))

;;; ---------------------------------------------------------------------------
;;; Background jobs, as far as the screen is concerned
;;; ---------------------------------------------------------------------------

(define (tui-jobs-session ts)
  (and (ts-session ts) (ss-dir (ts-session ts))))

;; A command may have started a job as its last act, and after it the interface may sit
;; still with nothing to wake it: look when a command ends, not a second later.
(define (tui-jobs-look-now! ts)
  (ts-jobs-set! ts (cons 0 (cdr (ts-jobs ts)))))

;; Build a redacted wake message when a `collar bg -w / --wake` job exits.
;; Always scrubs session secrets and collar's own API keys, and on remote URLs
;; scrubs high-confidence secret patterns so unattended wakeups fail closed.
(define (tui-build-job-wake-message ts ss j)
  (let* ((cfg (ts-cfg ts))
         (id (job-id j))
         (log-path (job-path id "log"))
         (raw-tail (or (file-tail log-path 4096) ""))
         (body (drop-trailing-blank (display-safe-text raw-tail)))
         (note (or (job-wake j) ""))
         (dur (age-string (job-seconds j (now-epoch))))
         (header (string-append "[job #" (number->string id) " " (job-state-string j) " · " dur "] `"
                                (one-line-summary (job-command j) 120) "`"))
         (meta (str-join (filter identity
                                 (list header
                                       (and (> (string-length note) 0) (string-append "note: " note))
                                       (string-append "log: " log-path)))
                         "\n"))
         (full (if (> (string-length body) 0)
                   (string-append meta "\n\n" body)
                   meta))
         (clean1 (let ((secs (secrets-read (ss-dir ss))))
                   (if (pair? secs) (secrets-redact full secs) full)))
         (own (egress-scan-own clean1 (cfg-own-secrets cfg)))
         (clean2 (if (pair? own) (egress-redact clean1 own) clean1)))
    (if (and (not (local-url? (ss-base-url ss)))
             (not (string=? (cfg-egress-gate cfg) "off")))
        (let ((pats (egress-scan-patterns clean2 (ts-egress-allowed ts))))
          (if (pair? pats) (egress-redact clean2 pats) clean2))
        clean2)))

;; Once a second: how many of this session's jobs run, a row for each that ended,
;; and wake the session for any job started with `collar bg -w / --wake`.
(define (tui-jobs-tick! ts now)
  (let ((session (tui-jobs-session ts)))
    (when (and session (>= (- now (car (ts-jobs ts))) 1000))
      (let ((st (handle-exceptions _ (cons 0 '()) (jobs-status session 'screen))))
        (unless (= (car st) (cdr (ts-jobs ts))) (ts-dirty?-set! ts #t))
        (ts-jobs-set! ts (cons now (car st)))
        (let ((wake-jobs '()))
          (for-each
           (lambda (j)
             (let ((w? (and (job-wake j) #t)))
               (tui-append-item! ts (vector 'notice
                                            (string-append "job " (number->string (job-id j))
                                                           (if w? " · wake · " " · ")
                                                           (job-state-string j)
                                                           " · `" (one-line-summary (job-command j) 60) "`")
                                            (not (eqv? (job-rc j) 0))))
               (when w? (set! wake-jobs (cons j wake-jobs)))))
           (cdr st))
          (when (pair? wake-jobs)
            (let* ((ss (ts-session ts))
                   (msgs (map (lambda (j) (tui-build-job-wake-message ts ss j)) (reverse wake-jobs)))
                   (combined (str-join msgs "\n\n")))
              (cond
                ((not (eq? (ts-phase ts) 'idle))
                 ;; Busy right now: queue as a follow-up so it fires right after the current turn.
                 (ts-followup-queue-set! ts (append (ts-followup-queue ts) (list combined)))
                 (ts-dirty?-set! ts #t))
                ((and (not (ts-login-session ts))
                      (not (ts-askpass ts))
                      (not (ts-secret ts))
                      (not (ts-egress-gate ts)))
                 ;; Idle: wake the session with a dimmed generated prompt (respects --budget).
                 (tui-take-up-edit! ts ss)
                 (tui-append-item! ts (vector 'user combined #t))
                 (session-append-user! ss combined #t '())
                 (tui-start-llm-turn! ts))))))))))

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
                                              (theme-fg 'strong (number->string (job-id j))) "  " state
                                              (if (job-wake j) (string-append " " (theme-fg 'accent "wake")) "")
                                              "  " (theme-fg 'muted (age-string (job-seconds j now))) "  "
                                              (one-line-summary (job-command j) (max 8 (- width 34))))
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
    (wrap-panel-chrome
     (append
      (list "" (string-append " " (theme-fg 'strong (theme-bold "Jobs"))) "")
      rows
      (list "")
      (if (null? shown)
          (list (string-append rail (dim "(nothing printed yet)")))
          (map (lambda (l) (truncate-to-width (string-append rail (theme-fg 'tool-out (close-sgr l))) width "…")) shown))
      (list "" (truncate-to-width
                (string-append "   " (dim "enter more of the log · k kill"))
                width "…")))
     width)))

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

(define (tui-open-usage-panel! ts)
  (let ((es (usage-start (ts-cfg ts))))
    (tui-close-panels! ts)
    (if (null? es)
        (tui-append-item! ts (vector 'notice "No signed-in provider reports usage." #f))
        (ts-usage-panel-set! ts es))
    (ts-dirty?-set! ts #t)))

;; Per provider: its name, then per row a bar (label, bar and amount, detail) or a line.
(define (up-render ts width)
  (let* ((dim (lambda (s) (theme-fg 'dim s)))
         (pad "   ")
         (row-lines
          (lambda (r)
            (if (string? r)
                (list (string-append pad (dim r)))
                (let* ((pct (max 0 (min 100 (vector-ref r 1))))
                       (right (vector-ref r 2))
                       (bw (max 10 (- width (string-length pad) (visible-width right) 3)))
                       (fill (inexact->exact (round (* bw (/ pct 100))))))
                  (append
                   (list (string-append pad (theme-fg 'text (vector-ref r 0)))
                         (string-append pad
                                        (theme-fg (if (>= pct 100) 'error 'accent) (str-repeat "━" fill))
                                        (dim (str-repeat "─" (- bw fill)))
                                        "  " right))
                   (if (string=? (vector-ref r 3) "") '() (list (string-append pad (dim (vector-ref r 3)))))
                   (list ""))))))
         (block
          (lambda (e)
            (let* ((rows (vector-ref e 2))
                   (body (if rows (append-map row-lines rows) (list (string-append pad (dim "…"))))))
              (append (list (string-append " " (theme-fg 'strong (vector-ref e 0))))
                      body
                      (if (and (pair? body) (string=? (last body) "")) '() (list "")))))))
    (wrap-panel-chrome
     (map (lambda (l) (truncate-to-width l width "…"))
          (append (list "" (string-append " " (theme-fg 'strong (theme-bold "Usage"))) "")
                  (append-map block (ts-usage-panel ts))))
     width)))

(define (tui-handle-usage-panel-key! ts key)
  (when (or (eq? key 'esc) (eq? key 'ctrl-c) (eq? key 'enter) (equal? key "q"))
    (tui-close-panels! ts))
  (ts-dirty?-set! ts #t))

;;; ---------------------------------------------------------------------------
;;; Pastes and images in the prompt
;;; ---------------------------------------------------------------------------

;; A long paste or an image stands in the prompt as one character from Unicode's
;; private use plane 16, drawn as its label: a pill. The cursor, deletion and undo take
;; it as one character, and typing its label does not make one. An entry is
;; #(char kind number payload media label detail): kind paste or image, the paste's
;; text or the image's path, the image's media type, and the row that describes it.
(define (pill-char? cp)
  (and (>= cp #x100000) (<= cp #x10FFFD)))

;; -> the new pill's character, or #f when plane 16 is used up
(define (tui-pill-add! ts kind payload media detail)
  (let* ((es (ts-pills ts))
         (cp (if (null? es) #x100000 (+ 1 (receive (c _) (utf8-decode-at (vector-ref (car es) 0) 0) c))))
         (last (find (lambda (e) (eq? (vector-ref e 1) kind)) es))
         (n (if last (+ 1 (vector-ref last 2)) 1))
         (label (if (eq? kind 'image)
                    (string-append "[Image #" (number->string n) "]")
                    (let ((lines (length (str-split-lines (drop-trailing-blank payload)))))
                      (string-append "[pasted #" (number->string n) " · " (number->string lines)
                                     (if (= lines 1) " line]" " lines]"))))))
    (and (pill-char? cp)
         (let ((ch (utf8-encode-cp cp)))
           (ts-pills-set! ts (cons (vector ch kind n payload media label detail)
                                   (if (> (length es) 63) (take es 63) es)))
           ch))))

(define (tui-pill ts ch)
  (find (lambda (e) (string=? (vector-ref e 0) ch)) (ts-pills ts)))

(define (tui-pill-label ts ch)
  (let ((e (tui-pill ts ch)))
    (and e (vector-ref e 5))))

;; Ten lines or a thousand characters pasted at once stand in the prompt as a pill.
(define (tui-fold-paste! ts text)
  (if (or (ts-shell-mode ts) (ts-login-session ts)
          (and (< (string-length text) 1000) (< (length (str-split-lines text)) 10)))
      text
      (or (tui-pill-add! ts 'paste text #f #f) text)))

;; A paste shown as it was: a code block whose fence is longer than any run of
;; backticks in it.
(define (paste-code-block text)
  (let loop ((i 0) (run 0) (most 0))
    (if (< i (string-length text))
        (if (char=? (string-ref text i) #\`)
            (loop (+ i 1) (+ run 1) (max most (+ run 1)))
            (loop (+ i 1) 0 most))
        (let ((fence (make-string (max 3 (+ most 1)) #\`)))
          (string-append "\n" fence "\n" text (if (str-suffix? "\n" text) "" "\n") fence "\n")))))

;; The text with each pill written out as
;;   label    its label
;;   model    the paste's text, the image's label (the image goes beside the text)
;;   editor   the paste's text, the image as [Image #1](path)
;;   display  the paste in a code block, the image drawn on a line of its own
;; A character with no entry stays as it is.
(define (tui-pills-expand ts text form)
  (let ((len (string-length text)))
    (let loop ((i 0) (from 0) (acc '()))
      (if (>= i len)
          (if (null? acc) text (string-concat-rev (cons (substring text from len) acc)))
          (receive (cp next) (utf8-decode-at text i)
            (let ((e (and (pill-char? cp) (tui-pill ts (substring text i next)))))
              (if (not e)
                  (loop next from acc)
                  (let* ((label (vector-ref e 5))
                         (out (cond ((eq? form 'label) label)
                                    ((eq? (vector-ref e 1) 'paste)
                                     (if (eq? form 'display) (paste-code-block (vector-ref e 3)) (vector-ref e 3)))
                                    ((eq? form 'model) label)
                                    ((eq? form 'editor) (string-append label "(" (vector-ref e 3) ")"))
                                    (else (string-append "\n!" label "(<" (vector-ref e 3) ">)\n")))))
                    (loop next next (cons out (cons (substring text from i) acc)))))))))))

;; Back from an editor: what is still written out as the editor form stands as its
;; pill again.
(define (tui-pills-fold ts text)
  (let loop ((es (ts-pills ts)) (t text))
    (if (null? es)
        t
        (let ((e (car es)))
          (loop (cdr es)
                (str-replace-all t
                                 (if (eq? (vector-ref e 1) 'paste)
                                     (vector-ref e 3)
                                     (string-append (vector-ref e 5) "(" (vector-ref e 3) ")"))
                                 (vector-ref e 0)))))))

;;; ---------------------------------------------------------------------------
;;; Settings: 4 idiomatic tabs (Appearance · Transcript · Terminal · Agent & Safety)
;;; ---------------------------------------------------------------------------

(define *timeout-steps* '(30 60 120 300 600 1800 3600))
(define *budget-steps* '(#f 0.5 1.0 2.5 5.0 10.0 25.0))
(define *diff-limit-steps* '(25 50 100 200))
(define *settings-tab-names* '("Appearance" "Transcript" "Terminal" "Agent & Safety" "Providers"))

(define (cycle-in-list lst cur dir)
  (let* ((n (length lst))
         (at (let loop ((xs lst) (i 0))
               (cond ((null? xs) 0)
                     ((equal? (car xs) cur) i)
                     (else (loop (cdr xs) (+ i 1)))))))
    (list-ref lst (modulo (+ at (if (< dir 0) -1 1)) n))))

;; Each row: #(label value-thunk act! description)
(define (settings-tab-rows tab-idx cfg)
  (let ((toggle (lambda (label key desc get set! #!optional (on-change #f))
                  (vector label
                          (lambda (cfg) (if (get cfg) "on" "off"))
                          (lambda (ts dir)
                            (let ((cfg (ts-cfg ts)))
                              (set! cfg (not (get cfg)))
                              (when on-change (on-change ts (get cfg)))
                              (handle-exceptions _ #f (save-user-setting! key (get cfg)))))
                          desc))))
    (case tab-idx
      ((0) ;; Appearance (note: spinner is at index 4)
       (list
        (vector "chrome style"
                (lambda (cfg) (symbol->string *style*))
                (lambda (ts dir)
                  (set-style! (cycle-in-list *style-names* *style* dir))
                  (ts-prev-screen-set! ts #f)
                  (handle-exceptions _ #f (save-user-setting! "style" (symbol->string *style*))))
                "Gutter glyphs and transcript chrome: leash, buckle, heel, or choker")
        (vector "palette"
                (lambda (cfg) *palette-name*)
                (lambda (ts dir)
                  (if (= dir 0)
                      (tui-open-palette-picker! ts)
                      (tui-choose-palette! ts (cycle-in-list (available-palette-names) *palette-name* dir))))
                "Base16 color palette, custom Stylix base16, or ANSI-16 terminal colors (enter lists them)")
        (vector "background"
                (lambda (cfg) (if *theme-bg?* "theme" "transparent"))
                (lambda (ts dir)
                  (set! *theme-bg?* (not *theme-bg?*))
                  (ts-prev-screen-set! ts #f)
                  (handle-exceptions _ #f (save-user-setting! "themeBackground" *theme-bg?*)))
                "Keep terminal background transparent (btop-style) or paint palette base00")
        (vector "panel chrome"
                (lambda (cfg) (symbol->string *panel-style*))
                (lambda (ts dir)
                  (set! *panel-style* (cycle-in-list *panel-styles* *panel-style* dir))
                  (ts-prev-screen-set! ts #f)
                  (handle-exceptions _ #f (save-user-setting! "panel" (symbol->string *panel-style*))))
                "Prompt & dock divider: frameless (default), hairline (─), dotted (┄), or recessed")
        (vector "spinner"
                (lambda (cfg) (let ((s (or (cfg-spinner cfg) "random"))) (if (string=? s "random") "shuffle" s)))
                (lambda (ts dir)
                  (if (= dir 0)
                      (tui-open-spinner-picker! ts)
                      (tui-choose-spinner! ts (cycle-in-list (cons "random" (spinner-all-names))
                                                             (or (cfg-spinner (ts-cfg ts)) "random") dir))))
                "Working animation frames (enter lists them)")
        (vector "thinking label"
                (lambda (cfg) (let ((s (or (cfg-spinner-label cfg) "random"))) (if (string=? s "random") "shuffle" s)))
                (lambda (ts dir)
                  (if (= dir 0)
                      (tui-open-label-picker! ts)
                      (tui-choose-label! ts (cycle-in-list (cons "random" (thinking-all-labels (cfg-nsfw (ts-cfg ts))))
                                                           (or (cfg-spinner-label (ts-cfg ts)) "random") dir))))
                "Working status phrase shown next to the spinner (enter lists them)")
        (toggle "spicy labels" "nsfw" "Include bold phrases when shuffling thinking labels" cfg-nsfw cfg-nsfw-set!)
        (vector "measure"
                (lambda (cfg) (if *measure* (string-append (number->string *measure*) " cols") "terminal width"))
                (lambda (ts dir)
                  (let ((next (cycle-in-list '(#f 80 100 120) *measure* dir)))
                    (set! *measure* next)
                    (ts-prev-screen-set! ts #f)
                    (handle-exceptions _ #f (save-user-setting! "width" (or next 0)))))
                "Maximum column width for transcript text")))
      ((1) ;; Transcript
       (list
        (vector "commands"
                (lambda (cfg) (list-ref *detail-names* *detail*))
                (lambda (ts dir)
                  (tui-set-detail! ts (+ *detail* (if (< dir 0) -1 1)))
                  (handle-exceptions _ #f (save-user-setting! "detail" (list-ref *detail-names* *detail*))))
                "Default command view cycled by Ctrl+O: collapsed, compact, or expanded")
        (vector "thoughts"
                (lambda (cfg) (if *show-thoughts?* "shown" "hidden"))
                (lambda (ts dir)
                  (tui-set-show-thoughts! ts (not *show-thoughts?*))
                  (handle-exceptions _ #f (save-user-setting! "showThoughts" *show-thoughts?*)))
                "Show model reasoning dimmed inline with ⬩ (toggled by Ctrl+T)")
        (vector "diffs"
                (lambda (cfg) (list-ref *diff-detail-names* *diff-detail*))
                (lambda (ts dir)
                  (tui-set-diff-detail! ts (+ *diff-detail* (if (< dir 0) -1 1)))
                  (handle-exceptions _ #f (save-user-setting! "diffView" (list-ref *diff-detail-names* *diff-detail*))))
                "Default Σ diff view cycled by Ctrl+P: collapsed, files, or expanded")
        (vector "diff renderer"
                (lambda (cfg) (cond ((not (difft-available?)) "unified (difft not on PATH)")
                                    (*diff-by-difft?* "difftastic")
                                    (else "unified")))
                (lambda (ts dir)
                  (set! *diff-by-difft?* (not *diff-by-difft?*))
                  (handle-exceptions _ #f (save-user-setting! "diff" (if *diff-by-difft?* "difftastic" "unified"))))
                "Use difft (Difftastic) when installed, or colorized git unified diff")
        (vector "diff inline limit"
                (lambda (cfg) (string-append (number->string *diff-inline-limit*) " lines"))
                (lambda (ts dir)
                  (let ((next (cycle-in-list *diff-limit-steps* *diff-inline-limit* dir)))
                    (set! *diff-inline-limit* next)
                    (handle-exceptions _ #f (save-user-setting! "diffLimit" next))))
                "Files with more changed lines offer $PAGER / $EDITOR instead of flooding scrollback")
        (vector "debug view"
                (lambda (cfg) (if *debug-view?* "on" "off"))
                (lambda (ts dir)
                  (set! *debug-view?* (not *debug-view?*))
                  (handle-exceptions _ #f (save-user-setting! "debugView" *debug-view?*)))
                "Show persisted tok/s, TTFT, exact ms tool timings, timestamps, and frame paint ms")))
      ((2) ;; Terminal
       (list
        (toggle "copy on select" "copyOnSelect" "Auto-copy mouse drag selections via clipboard / OSC 52"
                cfg-copy-on-select cfg-copy-on-select-set!)
        (toggle "hardware cursor" "showHardwareCursor" "Show terminal cursor in editor instead of reverse block"
                cfg-show-hardware-cursor cfg-show-hardware-cursor-set!)
        (vector "bell"
                (lambda (cfg) (cfg-bell cfg))
                (lambda (ts dir)
                  (let* ((cfg (ts-cfg ts))
                         (next (cycle-in-list *notify-modes* (cfg-bell cfg) dir)))
                    (cfg-bell-set! cfg next)
                    (handle-exceptions _ #f (save-user-setting! "bell" next))))
                "Ring terminal BEL (\\a) on run end and interactive prompts")
        (vector "notifications"
                (lambda (cfg) (cfg-notify cfg))
                (lambda (ts dir)
                  (let* ((cfg (ts-cfg ts))
                         (next (cycle-in-list *notify-modes* (cfg-notify cfg) dir)))
                    (cfg-notify-set! cfg next)
                    (handle-exceptions _ #f (save-user-setting! "notify" next))))
                "Desktop notification (OSC 777 / 9 / 99) on run end and interactive prompts")
        (toggle "progress bar" "progress" "Emit OSC 9;4 terminal tab progress while working or waiting"
                cfg-progress? cfg-progress?-set!
                (lambda (ts on?) (unless on? (tui-emit-progress! ts 'clear))))
        (toggle "kitty keyboard" "kittyKeys" "Progressive Kitty keyboard protocol (instant Esc, modified Enter)"
                cfg-kitty-keys? cfg-kitty-keys?-set!
                (lambda (ts on?)
                  (tty-set-kitty-active! on?)
                  (tty-write-all (if on? TERM-KITTY-ON TERM-KITTY-OFF))))))
      ((3) ;; Agent & Safety
       (list
        (vector "model"
                (lambda (cfg) (let ((mp (cfg-display-model-provider cfg))) (string-append (car mp) " · " (cdr mp))))
                (lambda (ts dir) (tui-open-models-panel! ts ""))
                "Active provider and model (opens /models; Alt+N cycles favourites)")
        (vector "thinking effort"
                (lambda (cfg) (or (cfg-thinking cfg) "off"))
                (lambda (ts dir) (tui-open-thinking-panel! ts))
                "Reasoning effort level (opens /thinking slider)")
        (vector "command timeout"
                (lambda (cfg) (fmt-duration (cfg-default-timeout-s cfg)))
                (lambda (ts dir)
                  (let* ((cfg (ts-cfg ts))
                         (next (cycle-in-list *timeout-steps* (cfg-default-timeout-s cfg) dir)))
                    (cfg-default-timeout-s-set! cfg next)
                    (handle-exceptions _ #f (save-user-setting! "defaultTimeoutS" next))))
                "Default timeout_s for shell tool commands")
        (vector "session budget"
                (lambda (cfg) (let ((b (cfg-budget cfg)))
                                (if (and (number? b) (> b 0)) (string-append "$" (fmt-fixed b 2)) "unlimited")))
                (lambda (ts dir)
                  (let* ((cfg (ts-cfg ts))
                         (next (cycle-in-list *budget-steps* (cfg-budget cfg) dir)))
                    (cfg-budget-set! cfg next)
                    (when (ts-session ts) (ss-budget-set! (ts-session ts) next))
                    (handle-exceptions _ #f (save-user-setting! "budget" next))))
                "Pause before dispatching a turn once session spend reaches this USD cap")
        (vector "egress secret gate"
                (lambda (cfg) (cfg-egress-gate cfg))
                (lambda (ts dir)
                  (let* ((cfg (ts-cfg ts))
                         (next (cycle-in-list *egress-gate-modes* (cfg-egress-gate cfg) dir)))
                    (cfg-egress-gate-set! cfg next)
                    (handle-exceptions _ #f (save-user-setting! "egressGate" next))))
                "Check tool output for secrets before sending to remote APIs (ask, redact, off)")
        (vector "landlock leash"
                (lambda (cfg) (if (sys-landlock-supported?)
                                  (cfg-leash cfg)
                                  (string-append (cfg-leash cfg) " (unsupported kernel)")))
                (lambda (ts dir)
                  (let* ((cfg (ts-cfg ts))
                         (next (cycle-in-list *leash-modes* (cfg-leash cfg) dir)))
                    (cfg-leash-set! cfg next)
                    (handle-exceptions _ #f (save-user-setting! "leash" next))))
                "Linux Landlock child-shell sandbox (off allows local setuid sudo; vault-shield blocks ~/.ssh etc.)")))
      (else (provider-rows cfg)))))

(define (tui-open-settings! ts #!optional (tab 0))
  (tui-close-panels! ts)
  (set! *provider-form* #f)
  (set! *provider-delete* #f)
  (set! *settings-query* "")
  (ts-settings-set! ts (cons tab 0))
  (ts-dirty?-set! ts #t))

;; Typed text. While it is not empty the panel shows the rows of every tab whose label
;; holds its letters in order, then the rows whose description holds it.
(define *settings-query* "")

;; The rows shown, as (tab . row).
(define (settings-shown-rows tab cfg)
  (let ((q *settings-query*))
    (if (string=? q "")
        (map (lambda (r) (cons tab r)) (settings-tab-rows tab cfg))
        (let* ((all (let loop ((t (- (length *settings-tab-names*) 1)) (acc '()))
                      (if (< t 0)
                          acc
                          (loop (- t 1) (append (map (lambda (r) (cons t r)) (settings-tab-rows t cfg)) acc)))))
               (by-label (filter (lambda (tr) (fuzzy-score q (vector-ref (cdr tr) 0))) all)))
          (append by-label
                  (filter (lambda (tr) (and (not (memq tr by-label))
                                            (str-contains? (string-downcase (vector-ref (cdr tr) 3))
                                                           (string-downcase q))))
                          all))))))

(define (settings-render ts width)
  (let* ((st (ts-settings ts))
         (tab (car st))
         (q *settings-query*)
         (shown (settings-shown-rows tab (ts-cfg ts)))
         (n (length shown))
         (idx (max 0 (min (cdr st) (- n 1))))
         (cur (and (> n 0) (list-ref shown idx)))
         (dim (lambda (s) (theme-fg 'dim s)))
         (label-w (list-max (map (lambda (tr) (string-length (vector-ref (cdr tr) 0))) shown) 0))
         (desc (cond ((not cur) "")
                     ((and *provider-delete* (equal? *provider-delete* (vector-ref (cdr cur) 0)))
                      (string-append "Delete again deletes " *provider-delete* " and its stored key"))
                     ((string=? q "") (vector-ref (cdr cur) 3))
                     (else (string-append (list-ref *settings-tab-names* (car cur)) " · " (vector-ref (cdr cur) 3)))))
         (tab-rows (render-tab-bar "Settings" *settings-tab-names* (if (string=? q "") tab -1) width)))
    (wrap-panel-chrome
     (map (lambda (l) (truncate-to-width l width "…"))
          (append
           (cons "" tab-rows)
           (list "")
           (if *provider-form*
               (provider-form-lines)
               (append
                 (if (string=? q "")
                     '()
                     (list (string-append " " (theme-fg 'accent "┃ ") q "\x1b[7m \x1b[27m")))
                 (if (= n 0)
                     (list (string-append "   " (dim "No setting matches")))
                     '())
                 (let loop ((rs (map cdr shown)) (i 0) (acc '()))
                   (if (null? rs)
                       (reverse acc)
                       (let* ((r (car rs)) (sel? (= i idx)) (label (vector-ref r 0)))
                         (loop (cdr rs) (+ i 1)
                               (cons (string-append " " (if sel? (theme-fg 'accent "›") " ") " "
                                                    (theme-fg (if sel? 'accent 'text) label)
                                                    (make-string (+ 3 (- label-w (string-length label))) #\space)
                                                    (theme-fg (if sel? 'strong 'muted) ((vector-ref r 1) (ts-cfg ts))))
                                     acc)))))
                 (list ""
                       (string-append "   " (theme-fg 'muted desc)))))))
     width)))

(define (tui-handle-settings-key! ts key)
  (let* ((st (ts-settings ts))
         (tab (car st))
         (ntabs (length *settings-tab-names*))
         (q *settings-query*)
         (shown (settings-shown-rows tab (ts-cfg ts)))
         (n (length shown))
         (idx (max 0 (min (cdr st) (- n 1))))
         (cur (and (> n 0) (list-ref shown idx)))
         (act! (if cur (vector-ref (cdr cur) 2) (lambda (ts dir) #f)))
         (label (and cur (vector-ref (cdr cur) 0)))
         (deleting *provider-delete*)
         (query! (lambda (s) (set! *settings-query* s) (ts-settings-set! ts (cons tab 0)))))
    (set! *provider-delete* #f)
    (cond
      ((eq? key 'ctrl-v) (tui-paste-clipboard! ts))
      (*provider-form* (tui-handle-provider-form-key! ts key))
      ((and (eq? key 'delete) cur (= (car cur) 4) (assoc label (user-providers)))
       (if (equal? deleting label)
           (provider-delete! ts label)
           (set! *provider-delete* label)))
      ((and (eq? key 'esc) (not (string=? q ""))) (query! ""))
      ((or (eq? key 'esc) (eq? key 'ctrl-c)) (ts-settings-set! ts #f))
      ((memq key '(tab shift-tab))
       (set! *settings-query* "")
       (ts-settings-set! ts (cons (modulo ((if (eq? key 'tab) + -) tab 1) ntabs) 0)))
      ((eq? key 'backspace)
       (when (> (string-length q) 0)
         (query! (substring q 0 (utf8-prev-index q (string-length q))))))
      ((and (equal? key " ") (string=? q "")) (act! ts 1))
      ((string? key) (query! (string-append q key)))
      ((not cur) #f)
      ((eq? key 'up)        (ts-settings-set! ts (cons tab (modulo (- idx 1) n))))
      ((eq? key 'down)      (ts-settings-set! ts (cons tab (modulo (+ idx 1) n))))
      ((eq? key 'left)      (act! ts -1))
      ((or (eq? key 'right) (eq? key 'enter)) (act! ts (if (eq? key 'enter) 0 1))))
    (ts-dirty?-set! ts #t)))

;;; ---------------------------------------------------------------------------
;;; Settings: Providers tab
;;; ---------------------------------------------------------------------------

(define *builtin-providers* '("anthropic" "openai" "openrouter" "codex" "claude-code"))
(define *provider-apis* '("openai-chat" "openai-responses" "anthropic"))

;; The add or edit form: #(field name api base-url key editing error), field 0..3,
;; editing the name of the saved provider being changed or #f.
(define *provider-form* #f)
;; The saved provider a first `d` selected for deletion.
(define *provider-delete* #f)

(define (provider-stored-key? name)
  (let ((a (auth-get name)))
    (and a (string? (sexp-ref a 'key #f)) #t)))

(define (provider-key-label name pc)
  (let ((nonempty (lambda (k) (let ((v (sexp-ref pc k #f))) (and (string? v) (> (string-length v) 0) v)))))
    (cond ((nonempty "apiKey")         "key")
          ((nonempty "apiKeyFile")     "key file")
          ((nonempty "apiKeyEnv")      => identity)
          ((provider-stored-key? name) "key")
          (else                        #f))))

(define (provider-rows cfg)
  (let* ((saved (user-providers))
         (env-key? (lambda (var) (let ((k (cfg-secret-or-env cfg var))) (and k (> (string-length k) 0)))))
         (signed-in? (lambda (name) (and (auth-get name) #t)))
         (login (lambda (name)
                  (lambda (ts dir)
                    (when (= dir 0)
                      (ts-settings-set! ts #f)
                      (tui-start-login! ts name))))))
    (append
     (list
      (vector "anthropic"
              (lambda (cfg) (if (env-key? "ANTHROPIC_API_KEY") "ANTHROPIC_API_KEY" "no key"))
              (lambda (ts dir) #f)
              "Key from ANTHROPIC_API_KEY, in secretEnv or the environment")
      (vector "openai"
              (lambda (cfg) (if (env-key? "OPENAI_API_KEY") "OPENAI_API_KEY" "no key"))
              (lambda (ts dir) #f)
              "Key from OPENAI_API_KEY, in secretEnv or the environment")
      (vector "openrouter"
              (lambda (cfg) (cond ((signed-in? "openrouter") "signed in")
                                  ((env-key? "OPENROUTER_API_KEY") "OPENROUTER_API_KEY")
                                  (else "not signed in")))
              (login "openrouter")
              "Enter signs in. /usage shows the credits")
      (vector "codex"
              (lambda (cfg) (if (signed-in? "codex") "signed in" "not signed in"))
              (login "codex")
              "Enter signs in with ChatGPT")
      (vector "claude-code"
              (lambda (cfg) (if (signed-in? "claude-code") "claude CLI" "not set up"))
              (login "claude-code")
              "Enter signs the claude CLI in. /usage shows the plan, or that the CLI is signed out"))
     (map (lambda (p)
            (let ((name (car p)) (pc (cdr p)) (mine? (assoc (car p) saved)))
              (vector name
                      (lambda (cfg)
                        (let ((kl (provider-key-label name pc)))
                          (string-append (sexp-ref pc "api" "openai-chat") " · " (sexp-ref pc "baseUrl" "")
                                         (if kl (string-append " · " kl) ""))))
                      (lambda (ts dir)
                        (when (and mine? (= dir 0))
                          (set! *provider-form*
                                (vector 0 name (sexp-ref pc "api" "openai-chat") (sexp-ref pc "baseUrl" "")
                                        "" name #f))))
                      (if mine?
                          "Enter edits. Delete twice deletes"
                          "Declared outside config.sexp. Change it there"))))
          (filter (lambda (p) (and (pair? p) (string? (car p)) (list? (cdr p))
                                   (not (member (car p) *builtin-providers*))))
                  (cfg-providers cfg)))
     (list (vector "+ add" (lambda (cfg) "")
                   (lambda (ts dir)
                     (when (= dir 0)
                       (set! *provider-form* (vector 0 "" "openai-chat" "" "" #f #f))))
                   "A server that speaks the OpenAI or Anthropic API")))))

(define (provider-name-ok? s)
  (and (> (string-length s) 0)
       (not (any (lambda (c) (not (or (char-alphabetic? c) (char-numeric? c) (memv c '(#\. #\_ #\-)))))
                 (string->list s)))))

;; Why the form's current field cannot be accepted, or #f.
(define (provider-form-error f cfg)
  (let ((name (vector-ref f 1)) (url (vector-ref f 3)))
    (case (vector-ref f 0)
      ((0) (cond ((not (provider-name-ok? name)) "A name of letters, digits, . _ or -")
                 ((member name *builtin-providers*) "That is the name of a built-in provider")
                 ((and (not (equal? name (vector-ref f 5))) (assoc name (cfg-providers cfg)))
                  "A provider of that name exists")
                 (else #f)))
      ((2) (if (and (or (str-prefix? "http://" url) (str-prefix? "https://" url))
                    (not (any char-whitespace? (string->list url))))
               #f
               "A URL that starts with http:// or https://"))
      (else #f))))

(define (provider-form-lines)
  (let* ((f *provider-form*)
         (field (vector-ref f 0))
         (editing (vector-ref f 5))
         (prev (and editing (let ((p (assoc editing (user-providers)))) (and p (cdr p)))))
         (key-src (and editing (provider-key-label editing (or prev '()))))
         (key (vector-ref f 4))
         (shown (vector (vector-ref f 1)
                        (if (= field 1) (string-append "‹ " (vector-ref f 2) " ›") (vector-ref f 2))
                        (vector-ref f 3)
                        (cond ((> (string-length key) 0) (str-repeat "•" (string-length key)))
                              ((= field 3) "")
                              ((equal? key-src "key") "stored")
                              (key-src key-src)
                              (else "none"))))
         (help (vector "The name /models and --provider use"
                       "Left and Right choose the API the server speaks"
                       "The URL the API paths go under, such as https://host/v1"
                       (if key-src
                           "Stored in auth.sexp, not config.sexp. Empty keeps the current key"
                           "Stored in auth.sexp, not config.sexp. Empty: no key, as for a local server")))
         (row (lambda (i label)
                (let ((on? (= i field)))
                  (string-append " " (if on? (theme-fg 'accent "›") " ") " "
                                 (theme-fg (if on? 'accent 'text) label)
                                 (make-string (- 12 (string-length label)) #\space)
                                 (theme-fg (if on? 'strong 'muted) (vector-ref shown i))
                                 (if (and on? (not (= i 1))) "\x1b[7m \x1b[27m" ""))))))
    (list (row 0 "name") (row 1 "api") (row 2 "base URL") (row 3 "key")
          ""
          (string-append "   " (if (vector-ref f 6)
                                   (theme-fg 'error (vector-ref f 6))
                                   (theme-fg 'muted (vector-ref help field)))))))

(define (tui-handle-provider-form-key! ts key)
  (let* ((f *provider-form*)
         (field (vector-ref f 0))
         (slot (case field ((0) 1) ((2) 3) ((3) 4) (else #f))))
    (vector-set! f 6 #f)
    (cond
      ((or (eq? key 'esc) (eq? key 'ctrl-c)) (set! *provider-form* #f))
      ((and (= field 1) (memq key '(left right)))
       (vector-set! f 2 (cycle-in-list *provider-apis* (vector-ref f 2) (if (eq? key 'left) -1 1))))
      ((eq? key 'up) (when (> field 0) (vector-set! f 0 (- field 1))))
      ((or (eq? key 'enter) (eq? key 'down))
       (let ((err (provider-form-error f (ts-cfg ts))))
         (cond (err (vector-set! f 6 err))
               ((< field 3) (vector-set! f 0 (+ field 1)))
               ((eq? key 'enter) (provider-save! ts f)))))
      ((not slot) #f)
      ((eq? key 'backspace)
       (let ((s (vector-ref f slot)))
         (when (> (string-length s) 0)
           (vector-set! f slot (substring s 0 (utf8-prev-index s (string-length s)))))))
      ((eq? key 'ctrl-u) (vector-set! f slot ""))
      ((string? key)
       (vector-set! f slot (string-append (vector-ref f slot)
                                          (list->string (filter (lambda (c) (char>? c #\space))
                                                                (string->list key)))))))))

;; Write the form to config.sexp and the key to auth.sexp, then use the providers as
;; the files now have them.
(define (provider-save! ts f)
  (let* ((cfg (ts-cfg ts))
         (name (vector-ref f 1))
         (key (vector-ref f 4))
         (old (vector-ref f 5))
         (renamed? (and old (not (string=? old name))))
         (ups (user-providers))
         (prev (if old (cdr (or (assoc old ups) (cons old '()))) '()))
         (drop-keys (if (> (string-length key) 0)
                        '("api" "baseUrl" "apiKey" "apiKeyFile" "apiKeyEnv")
                        '("api" "baseUrl")))
         (entry (cons name (append `(("api" . ,(vector-ref f 2)) ("baseUrl" . ,(vector-ref f 3)))
                                   (filter (lambda (kv) (not (member (car kv) drop-keys))) prev))))
         (next (if (and old (assoc old ups))
                   (map (lambda (p) (if (equal? (car p) old) entry p)) ups)
                   (append ups (list entry)))))
    (handle-exceptions exn
      (vector-set! f 6 (string-append "Not saved: " (condition->message exn)))
      (save-user-providers! next)
      (cond ((> (string-length key) 0) (auth-save! name `((key . ,key))))
            ((and renamed? (provider-stored-key? old)) (auth-save! name (auth-get old))))
      (when (and renamed? (auth-get old)) (auth-delete! old))
      (cfg-providers-set! cfg (layered-providers))
      (when (and renamed? (equal? (cfg-provider cfg) old))
        (cfg-provider-set! cfg name))
      (when (and (ts-session ts)
                 (eq? (ts-phase ts) 'idle)
                 (or (equal? (cfg-provider cfg) name)
                     (equal? (ss-provider (ts-session ts)) (or old name))))
        (session-refresh-endpoint! (ts-session ts) cfg))
      (set! *provider-form* #f))))

(define (provider-delete! ts name)
  (handle-exceptions exn
    (tui-flash! ts (string-append "Not deleted: " (condition->message exn)) 3000 #t)
    (save-user-providers! (filter (lambda (p) (not (equal? (car p) name))) (user-providers)))
    (when (auth-get name) (auth-delete! name))
    (cfg-providers-set! (ts-cfg ts) (layered-providers))))

;;; ---------------------------------------------------------------------------
;;; Secrets, SUDO_ASKPASS / SSH_ASKPASS FIFO prompt, and Outbound Egress Gate
;;; ---------------------------------------------------------------------------

;; What a command printed, as the screen shows it: safe to draw, and without the
;; session's secrets or active ephemeral askpass passwords.
(define (tui-shown-output ts sj)
  (let* ((ss (ts-session ts))
         (raw (shell-job-output-string sj))
         (all-sec (append (ts-ephemeral-secrets ts)
                          (if ss (secrets-read (ss-dir ss)) '()))))
    (display-safe-text (if (pair? all-sec) (secrets-redact raw all-sec) raw))))

(define *asks-scanned-ms* 0)

(define (tui-secret-answer! req-path answer)
  (handle-exceptions _ #f (delete-file req-path))
  (handle-exceptions _ #f
    (write-file-atomic! (string-append (substring req-path 0 (- (string-length req-path) 4)) ".done")
                        (string-append answer "\n") #o600)))

(define (tui-askpass-answer! ap ok? secret)
  (let ((fifo (vector-ref ap 1))
        (req  (vector-ref ap 2)))
    (handle-exceptions _ #f (when (file-exists? req) (delete-file req)))
    (sys-write-fifo-nb! fifo (if ok? (string-append "1" secret "\n") "0\n"))))

;; The commands running now: the model's, then yours.
(define (tui-running-commands ts)
  (append (if (ts-tool-job ts) (list (car (ts-tool-job ts))) '())
          (if (ts-user-job ts) (list (vector-ref (ts-user-job ts) 0)) '())))

;; Keep paragraphs but do not let requests style or control the terminal.
(define (credential-text text)
  (str-trim (str-join (map terminal-label (str-split-lines text)) "\n")))

;; A running command may be waiting for a secret (*.req) or password (*.askpass).
(define (tui-asks-tick! ts now)
  (let ((ss (ts-session ts))
        (sc (ts-secret ts))
        (ap (ts-askpass ts))
        (commands (tui-running-commands ts)))
    (cond
      ((and sc (null? commands))
       (tui-secret-answer! (vector-ref sc 2) "refused")
       (ts-secret-set! ts #f)
       (ts-dirty?-set! ts #t))
      ((and ap (null? commands))
       (tui-askpass-answer! ap #f "")
       (ts-askpass-set! ts #f)
       (ts-dirty?-set! ts #t))
      ((and ss (not sc) (not ap) (pair? commands) (>= (- now *asks-scanned-ms*) 200))
       (set! *asks-scanned-ms* now)
       (let* ((dir (asks-dir (ss-dir ss)))
              (entries (if (directory-exists? dir) (handle-exceptions _ '() (directory dir)) '()))
              (ask (find (lambda (f) (str-suffix? ".askpass" f)) entries))
              (req (find (lambda (f) (str-suffix? ".req" f)) entries)))
         (cond
           (ask
            (let* ((path (make-pathname dir ask))
                   (raw (read-request-file path *ask-request-limit*)))
              (if (not raw)
                  (handle-exceptions _ #f (delete-file path))
                  (let* ((fifo (string-append (substring path 0 (- (string-length path) 8)) ".fifo"))
                         (prompt (credential-text raw))
                         ;; If two commands run, either may be the one that asks.
                         (cmd (str-join (map (lambda (sj) (string-append "$ " (credential-text (sj-command sj)))) commands)
                                        "\n")))
                    (ts-askpass-set! ts (vector (if (string=? prompt "") "Password:" prompt) fifo path "" 0 cmd))
                    (tui-emit-progress! ts 'paused)
                    (tui-alert! ts (string-append (tui-project-name) ": needs your password")
                                (one-line-summary cmd 160))
                    (ts-dirty?-set! ts #t)))))
           (req
            (let* ((path (make-pathname dir req))
                   (raw (read-request-file path *ask-request-limit*))
                   (nl (and raw (str-index-of raw "\n")))
                   (name (and nl (str-trim (substring raw 0 nl)))))
              (if (and name (secret-allowed-name? name))
                  (let ((why (credential-text (substring raw (+ nl 1)))))
                    (ts-secret-set! ts (vector name why path "" 0))
                    (tui-emit-progress! ts 'paused)
                    (tui-alert! ts (string-append (tui-project-name) ": needs a secret")
                                (one-line-summary (if (string=? why "") name (string-append name ": " why)) 160))
                    (ts-dirty?-set! ts #t))
                  (tui-secret-answer! path "refused"))))))))))

(define (credential-page-size rows)
  (max 1 (- rows 7)))

(define (credential-render ts width rows)
  (let* ((ap (ts-askpass ts))
         (ask (or ap (ts-secret ts)))
         (inner (max 1 (- width 3)))
         (wrap (lambda (text slot)
                 (if (string=? text "") '()
                     (map (lambda (line) (string-append "   " (theme-fg slot line)))
                          (wrap-text-with-ansi text inner)))))
         (details (if ap
                      (append (wrap (vector-ref ap 5) 'text) (wrap (vector-ref ap 0) 'strong))
                      (wrap (vector-ref ask 1) 'muted)))
         (total (length details))
         (page (credential-page-size rows))
         (last-top (max 0 (- total page)))
         (top (min last-top (vector-ref ask 4)))
         (dim (lambda (s) (theme-fg 'dim s)))
         (typed (vector-ref ask 3))
         (dots (let loop ((i 0) (n 0))
                 (if (or (>= i (string-length typed)) (>= n (- width 4)))
                     (str-repeat "•" n)
                     (receive (_ next) (utf8-decode-at typed i) (loop next (+ n 1))))))
         (input (string-append " " (theme-fg (if ap 'warning 'change) "┃") " " dots "\x1b[7m \x1b[27m"))
         (scroll-hint (if (> last-top 0)
                          (string-append "↑↓ scroll (" (number->string (+ top 1)) "–"
                                         (number->string (min total (+ top page))) "/"
                                         (number->string total) ") · ")
                          ""))
         (lines (append
                 (list (string-append "   "
                                      (if ap (theme-fg 'warning (theme-bold "Password prompt"))
                                          (string-append (dim "Secret · ") (theme-fg 'strong (vector-ref ask 0))))))
                 (take (drop details top) page)
                 (if (>= rows 8)
                     (list (string-append "   " (dim (if ap "Sent once, never stored." "Stored for later commands."))))
                     '())
                 (list input)
                 (if (>= rows 7)
                     (list (string-append "   " (dim (string-append scroll-hint
                                                                  (if ap "enter send once · esc cancel" "enter store · esc refuse")))))
                     '()))))
    (vector-set! ask 4 top)
    (let ((clipped (map (lambda (line) (truncate-to-width line width "…")) lines)))
      (if (> rows 5) (wrap-panel-chrome clipped width) clipped))))

(define (tui-handle-secret-key! ts key)
  (let* ((sc (ts-secret ts))
         (typed (vector-ref sc 3)))
    (cond
      ((or (eq? key 'esc) (eq? key 'ctrl-c))
       (tui-secret-answer! (vector-ref sc 2) "refused")
       (ts-secret-set! ts #f)
       (tui-emit-progress! ts 'indeterminate))
      ((eq? key 'enter)
       (when (> (string-length typed) 0)
         (tui-secret-answer! (vector-ref sc 2)
                             (if (secret-store! (ss-dir (ts-session ts)) (vector-ref sc 0) typed) "ok" "refused"))
         (ts-secret-set! ts #f)
         (tui-emit-progress! ts 'indeterminate)))
      ((eq? key 'backspace)
       (when (> (string-length typed) 0)
         (vector-set! sc 3 (substring typed 0 (utf8-prev-index typed (string-length typed))))))
      ((eq? key 'ctrl-u) (vector-set! sc 3 ""))
      ((string? key) (vector-set! sc 3 (string-append typed key))))
    (ts-dirty?-set! ts #t)))

(define (tui-handle-askpass-key! ts key)
  (let* ((ap (ts-askpass ts))
         (typed (vector-ref ap 3)))
    (cond
      ((or (eq? key 'esc) (eq? key 'ctrl-c))
       (tui-askpass-answer! ap #f "")
       (ts-askpass-set! ts #f)
       (tui-emit-progress! ts 'indeterminate))
      ((eq? key 'enter)
       (when (> (string-length typed) 0)
         (ts-ephemeral-secrets-set! ts (cons (cons "password" typed) (ts-ephemeral-secrets ts))))
       (tui-askpass-answer! ap #t typed)
       (ts-askpass-set! ts #f)
       (tui-emit-progress! ts 'indeterminate))
      ((eq? key 'backspace)
       (when (> (string-length typed) 0)
         (vector-set! ap 3 (substring typed 0 (utf8-prev-index typed (string-length typed))))))
      ((eq? key 'ctrl-u) (vector-set! ap 3 ""))
      ((string? key) (vector-set! ap 3 (string-append typed key))))
    (ts-dirty?-set! ts #t)))

(define (egress-gate-render ts width)
  (let* ((eg (ts-egress-gate ts))
         (findings (vector-ref eg 0))
         (n (length findings))
         (ss (ts-session ts))
         (dest (if ss (ss-base-url ss) "remote API"))
         (dim (lambda (s) (theme-fg 'dim s)))
         (shown (take findings (min 5 n)))
         (extra (max 0 (- n 5)))
         (rows (map (lambda (f)
                      (string-append "   " (theme-fg 'warning "• ")
                                     (theme-fg 'text (ef-label f)) "   "
                                     (theme-fg 'muted (ef-masked f))))
                    shown)))
    (wrap-panel-chrome
     (map (lambda (l) (truncate-to-width l width "…"))
          (append
           (list ""
                 (string-append "   " (theme-fg 'warning (theme-bold "Outbound Egress Gate"))
                                (dim (string-append " · " (number->string n)
                                                    (if (= n 1) " potential secret" " potential secrets")
                                                    " before sending to " dest)))
                 "")
           rows
           (if (> extra 0) (list (string-append "     " (dim (string-append "… +" (number->string extra) " more")))) '())
           (list ""
                 (string-append "   "
                                (theme-fg 'accent "[r]") (dim " redact & send   ")
                                (theme-fg 'change "[s]") (dim " send anyway (allow this session)   ")
                                (theme-fg 'error "[c]") (dim " cancel turn")))))
     width)))

(define (tui-finish-tool-batch! ts results edit-st steer?)
  (let ((ss (ts-session ts)))
    (when (pair? results)
      (session-append-tool-results! ss results (and (string? edit-st) edit-st)))
    (ts-reverted-once?-set! ts #f)
    (if steer?
        (tui-deliver-steering! ts)
        (tui-start-llm-turn! ts))))

(define (tui-handle-egress-gate-key! ts key)
  (let* ((eg (ts-egress-gate ts))
         (findings (vector-ref eg 0))
         (results  (vector-ref eg 1))
         (edit-st  (vector-ref eg 2))
         (steer?   (vector-ref eg 3)))
    (cond
      ((or (equal? key "r") (equal? key "R") (eq? key 'enter))
       (let ((redacted (map (lambda (kv) (cons (car kv) (egress-redact (cdr kv) findings))) results)))
         (ts-egress-gate-set! ts #f)
         (tui-emit-progress! ts 'indeterminate)
         (tui-flash! ts (string-append "egress · redacted " (number->string (length findings))) 1800)
         (tui-finish-tool-batch! ts redacted edit-st steer?)))
      ((or (equal? key "s") (equal? key "S"))
       (ts-egress-allowed-set! ts (append (map ef-raw findings) (ts-egress-allowed ts)))
       (ts-egress-gate-set! ts #f)
       (tui-emit-progress! ts 'indeterminate)
       (tui-flash! ts "egress · allowed for this session" 1800)
       (tui-finish-tool-batch! ts results edit-st steer?))
      ((or (equal? key "c") (equal? key "C") (eq? key 'esc) (eq? key 'ctrl-c))
       (let ((redacted (map (lambda (kv) (cons (car kv) (egress-redact (cdr kv) findings))) results))
             (ss (ts-session ts)))
         (ts-egress-gate-set! ts #f)
         (when (and ss (pair? redacted))
           (session-append-tool-results! ss redacted (and (string? edit-st) edit-st)))
         (ts-phase-set! ts 'idle)
         (tui-run-end! ts #t))))
    (ts-dirty?-set! ts #t)))

;; Evaluate outbound tool results before dispatching the next LLM turn:
;; 1. Always hard-redact collar's own API keys.
;; 2. For non-local API URLs, enforce cfg-egress-gate ("ask" | "redact" | "off").
(define (tui-egress-check-and-continue! ts results edit-st steer?)
  (let* ((cfg (ts-cfg ts))
         (ss (ts-session ts))
         (own-secs (handle-exceptions _ '() (cfg-own-secrets cfg)))
         (own-hits 0)
         (clean-results
          (map (lambda (kv)
                 (let ((hits (egress-scan-own (cdr kv) own-secs)))
                   (if (pair? hits)
                       (begin
                         (set! own-hits (+ own-hits (length hits)))
                         (cons (car kv) (egress-redact (cdr kv) hits)))
                       kv)))
               results)))
    (when (> own-hits 0)
      (tui-flash! ts "egress · scrubbed own API key" 2200))
    (let ((mode (cfg-egress-gate cfg)))
      (if (or (local-url? (ss-base-url ss)) (string=? mode "off"))
          (tui-finish-tool-batch! ts clean-results edit-st steer?)
          (let ((findings (append-map (lambda (kv) (egress-scan-patterns (cdr kv) (ts-egress-allowed ts)))
                                      clean-results)))
            (cond
              ((null? findings)
               (tui-finish-tool-batch! ts clean-results edit-st steer?))
              ((string=? mode "redact")
               (let ((redacted (map (lambda (kv) (cons (car kv) (egress-redact (cdr kv) findings))) clean-results)))
                 (tui-flash! ts (string-append "egress · redacted " (number->string (length findings))) 1800)
                 (tui-finish-tool-batch! ts redacted edit-st steer?)))
              (else
               (ts-egress-gate-set! ts (vector findings clean-results edit-st steer?))
               (tui-emit-progress! ts 'paused)
               (tui-alert! ts (string-append (tui-project-name) ": held a message")
                           (one-line-summary (string-append "It may contain a secret: " (str-join (delete-duplicates (map ef-label findings)) ", ")) 160))
               (ts-dirty?-set! ts #t))))))))

;;; ---------------------------------------------------------------------------
;;; Images in the prompt
;;; ---------------------------------------------------------------------------

;; An image stands in the prompt as a pill, [Image #1], with a row above the prompt
;; that says what it is. It goes with the message if its pill is still in the text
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
       (let* ((dims (image-dimensions (or (file-head path 65536) "")))
              (detail (string-append (pathname-strip-directory path) " · " (fmt-bytes size)
                                     (if dims
                                         (string-append " · " (number->string (car dims)) "×" (number->string (cdr dims)))
                                         "")))
              (ch (tui-pill-add! ts 'image path media detail)))
         (if ch
             (begin
               (editor-insert! (ts-editor ts) ch)
               (ts-dirty?-set! ts #t))
             (tui-flash! ts "no room for another attachment" 1400)))))))

;; One row per image in the prompt, and one more when the model's catalog says it
;; reads no images. The row follows a model switch, so it shows before enter.
(define (render-image-rows ts width)
  (let* ((text (ed-text (ts-editor ts)))
         (rows (filter-map (lambda (e)
                             (and (eq? (vector-ref e 1) 'image)
                                  (str-contains? text (vector-ref e 0))
                                  (truncate-to-width
                                   (string-append (gutter-pad) (theme-fg 'accent "▣") " " (theme-fg 'muted (vector-ref e 5))
                                                  " " (theme-fg 'dim (vector-ref e 6)))
                                   width "…")))
                           (reverse (ts-pills ts))))
         (ss (ts-session ts)))
    (if (and (pair? rows) ss (eq? (me-images (ss-model-entry ss)) #f))
        (append rows
                (list (truncate-to-width
                       (string-append (gutter-pad) (theme-fg 'warning (string-append (ss-model ss) " reads no images")))
                       width "…")))
        rows)))

;; Ctrl+V pastes the text on the clipboard as the terminal would paste it. When the
;; clipboard holds an image and no text, the image becomes a file and is attached.
;; Spreadsheet cells come as both, and paste as their text. The text never goes to disk.
(define (tui-paste-clipboard! ts)
  (let* ((wl (get-environment-variable "WAYLAND_DISPLAY"))
         (wl? (and wl (> (string-length wl) 0) (find-in-path "wl-paste")))
         (x? (and (not wl?) (find-in-path "xclip")))
         (run (lambda (command env)
                (let ((sj (shell-job-start! "clipboard" "sh" command 3 env)))
                  (let wait () (unless (shell-job-pump! sj) (sleep-ms 15) (wait)))
                  sj)))
         (types (if (or wl? x?)
                    (str-split-lines (shell-job-output-string
                                      (run (if wl? "wl-paste --list-types 2>/dev/null"
                                               "xclip -selection clipboard -t TARGETS -o 2>/dev/null")
                                           '())))
                    '()))
         (text-type (find (lambda (t) (member t types))
                          '("text/plain;charset=utf-8" "UTF8_STRING" "text/plain" "STRING" "TEXT"))))
    (cond
      ((not (or wl? x?))
       (tui-flash! ts "no wl-paste or xclip to read the clipboard with" 2000))
      (text-type
       (let* ((sj (run (string-append (if wl? "wl-paste --no-newline --type" "xclip -selection clipboard -o -t")
                                      " \"$COLLAR_CLIPBOARD_TYPE\" 2>/dev/null")
                       `(("COLLAR_CLIPBOARD_TYPE" . ,text-type))))
              (text (shell-job-output-string sj)))
         (cond
           ((> (sj-total-bytes sj) *shell-max-mem-bytes*)
            (tui-flash! ts "the text on the clipboard is over 2 MiB" 2000))
           ((and (eqv? (sj-exit-code sj) 0) (> (string-length text) 0))
            (tui-take-paste! ts (str-replace-all (str-replace-all text "\r\n" "\n") "\r" "\n")))
           (else
            (tui-flash! ts "nothing on the clipboard" 1400)))))
      ((and (member "image/png" types) (not (ts-settings ts)))
       (let* ((dir (make-pathname (if (ts-session ts) (ss-dir (ts-session ts)) (collar-state-dir)) "images"))
              (path (make-pathname dir (string-append "clipboard-" (number->string (now-ms)) ".png"))))
         (if (not (mkdir-p-mode! dir #o700))
             (tui-flash! ts "nowhere to keep the image" 1600)
             (let ((sj (run (string-append (if wl? "wl-paste --type image/png" "xclip -selection clipboard -t image/png -o")
                                           " > \"$COLLAR_CLIPBOARD_FILE\" 2>/dev/null")
                            `(("COLLAR_CLIPBOARD_FILE" . ,path)))))
               (if (and (eqv? (sj-exit-code sj) 0)
                        (> (or (handle-exceptions _ 0 (file-size path)) 0) 0))
                   (tui-attach-image! ts path)
                   (begin
                     (handle-exceptions _ #f (delete-file path))
                     (tui-flash! ts "the image on the clipboard could not be read" 1600)))))))
      (else
       (tui-flash! ts "nothing on the clipboard" 1400)))))

;; Pasted text, from the terminal or from Ctrl+V, goes where typing goes: a dock or panel
;; that reads text gets it as one line, the prompt gets it as a paste.
(define (tui-take-paste! ts text)
  (when (ts-outcome ts)
    (ts-outcome-set! ts #f)
    (ts-dirty?-set! ts #t))
  (cond
    ((ts-askpass ts) (tui-handle-askpass-key! ts (str-replace-all text "\n" "")))
    ((ts-secret ts) (tui-handle-secret-key! ts (str-replace-all text "\n" "")))
    ((ts-settings ts) (tui-handle-settings-key! ts (str-replace-all text "\n" "")))
    ((or (ts-jobs-panel ts) (ts-usage-panel ts) (ts-egress-gate ts) (ts-dir-prompt ts)) #f)
    ((ts-resume-panel ts) (tui-handle-resume-panel-key! ts (str-replace-all text "\n" " ")))
    ((ts-tree-panel ts) (tui-handle-tree-panel-key! ts (str-replace-all text "\n" " ")))
    ((ts-model-panel ts) (tui-handle-model-panel-key! ts (str-replace-all text "\n" " ")))
    ((ts-picker ts) (tui-handle-picker-key! ts (str-replace-all text "\n" " ")))
    (else (tui-paste-text! ts text))))

;; Text pasted into the prompt: a path of an image attaches it, a long text folds to a note.
(define (tui-paste-text! ts text)
  (let ((image (and (not (ts-shell-mode ts)) (not (ts-login-session ts))
                    (pasted-image-path text))))
    (if image
        (tui-attach-image! ts image)
        (let* ((ed (ts-editor ts))
               (before (ed-text ed))
               (before-cursor (ed-cursor ed)))
          (editor-insert! ed (tui-fold-paste! ts text))
          (editor-note-change! ed 'paste before before-cursor)
          (tui-absorb-shell-prefix! ts))))
  (ts-dirty?-set! ts #t))

;; The images whose pills are in this message, read and encoded.
(define (tui-take-images! ts ss text)
  (filter-map (lambda (e)
                (and (eq? (vector-ref e 1) 'image)
                     (str-contains? text (vector-ref e 0))
                     (let ((bytes (handle-exceptions _ #f (read-file-string (vector-ref e 3)))))
                       (if bytes
                           (cons (vector-ref e 4) (base64-encode bytes))
                           (begin
                             (tui-append-item! ts (vector 'notice (string-append "Could not read `" (vector-ref e 3) "`.") #t))
                             #f)))))
              (reverse (ts-pills ts))))

;; Your message: shown and sent with its pastes in full and its images.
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
                                        (string-append "The provider refused the conversation as it stood, too long or too large. It is kept in `"
                                                       (pathname-strip-directory record)
                                                       "`, beside the transcript, and the model goes on from a pointer to it.")
                                        #f))
           #t))))

(define (tui-send-user! ts ss text)
  (tui-take-up-edit! ts ss)
  (tui-append-item! ts (vector 'user (str-trim (tui-pills-expand ts text 'display)) #f))
  (session-append-user! ss (tui-pills-expand ts text 'model) #t (tui-take-images! ts ss text)))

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
  (tty-write-all (tui-enter-alt-seq (ts-cfg ts)))
  (let ((sz (tty-size)))
    (ts-cols-set! ts (car sz))
    (ts-rows-set! ts (cdr sz)))
  (ts-prev-screen-set! ts #f)
  (ts-in-buf-set! ts "")
  (ts-away-set! ts #f)
  (ts-dirty?-set! ts #t))

;; Ctrl+Z: the shell gets the terminal until fg. A command collar runs is not stopped.
(define (tui-suspend! ts)
  (tty-leave-raw!)
  (sys-suspend!)
  (tui-take-terminal-back! ts))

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
                  (handle-exceptions _ #f (begin (write-file-atomic! path (tui-pills-expand ts (ed-text ed) 'editor) #o600) #t))))
        (tui-append-item! ts (vector 'notice "Could not write the prompt to a file for the editor." #t))
        (tui-lend-terminal!
         ts
         (list "sh" "-c" "exec ${VISUAL:-${EDITOR:-vi}} \"$1\"" "collar" path)
         (lambda (rc)
           (let ((text (handle-exceptions _ #f (read-file-string path))))
             (handle-exceptions _ #f (delete-file path))
             (if (and (= rc 0) text)
                 (let ((t (tui-pills-fold ts (drop-trailing-blank text))))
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

(define (tui-snap-dir ts)
  (let ((ss (ts-session ts)))
    (make-pathname (if ss (ss-dir ss) (collar-state-dir)) "snap")))

;; Open a file-change diff in $PAGER (using difftastic or git unified diff via read-only overlay).
(define (tui-open-diff-in-pager! ts file)
  (let ((vcs (ts-vcs ts)))
    (if (not (and (vector? vcs) file))
        (tui-flash! ts "no diff selected" 1400)
        (let* ((dcmd (vcs-diff-command vcs (tui-snap-dir ts) file (and *diff-by-difft?* (difft-available?))))
               (cmd (string-append "export LESS=\"${LESS:--R}\"; ( " dcmd " ) | ${PAGER:-less}")))
          (tui-lend-terminal! ts (list "sh" "-c" cmd) (lambda (_rc) #f))))))

;; Open a file-change target path in $VISUAL / $EDITOR.
(define (tui-open-file-in-editor! ts file)
  (let ((vcs (ts-vcs ts)))
    (if (not (and (vector? vcs) file (pair? (change-paths file))))
        (tui-flash! ts "no file selected" 1400)
        (let ((full (make-pathname (vcs-root vcs) (last (change-paths file)))))
          (tui-lend-terminal!
           ts
           (list "sh" "-c" "exec ${VISUAL:-${EDITOR:-vi}} \"$1\"" "collar" full)
           (lambda (_rc) #f))))))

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
;;; A snapshot owns its run's display item until it finishes, even if the model
;;; has already answered or the next run has started.
;;; ---------------------------------------------------------------------------

(define *difft-path* 'unknown)

(define (difft-available?)
  (when (eq? *difft-path* 'unknown)
    (set! *difft-path* (find-in-path "difft")))
  (and *difft-path* #t))

(define (tui-snap-start! ts kind changes #!optional (tool-item #f))
  (when (vector? (ts-vcs ts))
    (let* ((sdir (tui-snap-dir ts))
           (command (if (eq? kind 'names)
                        (vcs-names-command (ts-vcs ts) sdir (vector-ref changes 1) (vector-ref changes 2))
                        (vcs-snapshot-command (ts-vcs ts) sdir))))
      (ts-snap-set! ts (vector (shell-job-start! "changes" "sh" command 10 '()) kind changes tool-item)))))

;; Pin the active run's changes item directly beneath the latest transcript item
;; (so post-turn Σ renders below the final assistant message).
(define (tui-pin-changes-at-end! ts)
  (let ((changes (and (ts-run ts) (vector-ref (ts-run ts) 6))))
    (when (and changes (string? (vector-ref changes 1)))
      (ts-items-set! ts (append (filter (lambda (it) (not (eq? it changes))) (ts-items ts))
                                (list changes)))
      (ts-dirty?-set! ts #t))))

;; Keep expanded paths open, but never keep a patch from the previous comparison.
(define (tui-replace-files! ts changes files)
  (let ((old (vector-ref changes 3)))
    (ts-flips-set! ts
      (filter-map (lambda (f)
                    (if (and (memq (car f) '(file file-force)) (memq (cdr f) old))
                        (let ((next (find (lambda (file) (equal? (change-paths file) (change-paths (cdr f)))) files)))
                          (and next (cons (car f) next)))
                        f))
                  (ts-flips ts)))
    (vector-set! changes 3 files)))

;; Effective open state of a Σ diff section and each file row under *diff-detail* (XOR per-item click flips).
(define (tui-changes-open? ts changes)
  (not (eq? (>= *diff-detail* 1) (flipped? (ts-flips ts) 'changes changes))))

(define (tui-file-open? ts file)
  (not (eq? (>= *diff-detail* 2) (flipped? (ts-flips ts) 'file file))))

(define (tui-patch-wanted? ts file)
  (let ((owner (find (lambda (it)
                       (and (eq? (vector-ref it 0) 'changes)
                            (memq file (vector-ref it 3))))
                     (ts-items ts))))
    (if owner
        (and (tui-changes-open? ts owner) (tui-file-open? ts file))
        (flipped? (ts-flips ts) 'file file))))

(define (tui-patch-eligible? ts file)
  (and (not (change-patch file))
       (or (<= (file-change-line-count file) *diff-inline-limit*)
           (flipped? (ts-flips ts) 'file-force file))))

(define (tui-next-patch-file ts)
  (or (let loop ((items (ts-items ts)))
        (if (null? items)
            #f
            (let ((it (car items)))
              (or (and (eq? (vector-ref it 0) 'changes)
                       (tui-changes-open? ts it)
                       (find (lambda (f)
                               (and (tui-file-open? ts f)
                                    (tui-patch-eligible? ts f)))
                             (vector-ref it 3)))
                  (loop (cdr items))))))
      (let ((hit (find (lambda (f)
                         (and (eq? (car f) 'file)
                              (not (any (lambda (it)
                                          (and (eq? (vector-ref it 0) 'changes)
                                               (memq (cdr f) (vector-ref it 3))))
                                        (ts-items ts)))
                              (tui-patch-eligible? ts (cdr f))))
                       (ts-flips ts))))
        (and hit (cdr hit)))))

(define (tui-changes-tick! ts)
  (let ((sn (ts-snap ts)))
    (when (and sn (shell-job-pump! (vector-ref sn 0)))
      (let* ((sj (vector-ref sn 0))
             (kind (vector-ref sn 1))
             (changes (vector-ref sn 2))
             (t-item (and (> (vector-length sn) 3) (vector-ref sn 3)))
             (out (shell-job-output-string sj))
             (base (vector-ref changes 1)) (latest (vector-ref changes 2))
             (result (and (eqv? (sj-exit-code sj) 0) (not (sj-timed-out? sj))
                          (<= (sj-total-bytes sj) *shell-max-mem-bytes*)
                          (if (eq? kind 'names) (vcs-files out base latest)
                              (let ((id (str-trim out))) (and (vcs-id? id) id))))))
        (ts-snap-set! ts #f)
        (cond
          ((not result)
           (vector-set! changes 1 'failed)
           (tui-replace-files! ts changes '())
           (tui-append-item! ts (vector 'notice "Could not read working-copy changes for this run." #t)))
          ((eq? kind 'base) (vector-set! changes 1 result))
          ((eq? kind 'names) (tui-replace-files! ts changes result))
          (else
           ;; 'after snapshot for a completed tool call
           (when (and t-item (> (vector-length t-item) 13))
             (vector-set! t-item 12 result)
             (when (and (ts-session ts) (string? (vector-ref t-item 11)))
               (session-log-event! (ss-dir (ts-session ts)) "snapshot"
                                   `(("call_id" . ,(or (vector-ref t-item 1) 'null))
                                     ("before" . ,(vector-ref t-item 11))
                                     ("after" . ,result))))
             (when (equal? (vector-ref t-item 11) result)
               (vector-set! t-item 13 '())))
           (when (not (equal? latest result))
             (vector-set! changes 2 result)
             (if (string=? base result)
                 (tui-replace-files! ts changes '())
                 (tui-snap-start! ts 'names changes)))))
        (ts-dirty?-set! ts #t)
        (when (and (not (ts-snap ts)) (eq? (ts-phase ts) 'tool) (not (ts-tool-job ts)) (not (ts-egress-gate ts)))
          (tui-start-next-tool! ts)))))
  ;; Lazy per-tool file delta (only computed for expanded tool calls whose tree changed)
  (let ((td (ts-tool-delta-job ts)))
    (when (and td (shell-job-pump! (car td)))
      (let* ((sj (car td)) (it (cdr td))
             (ok? (and (eqv? (sj-exit-code sj) 0) (not (sj-timed-out? sj))))
             (files (and ok? (vcs-files (shell-job-output-string sj) (vector-ref it 11) (vector-ref it 12)))))
        (vector-set! it 13 (if (list? files) files '()))
        (ts-tool-delta-job-set! ts #f)
        (ts-dirty?-set! ts #t))))
  (when (and (not (ts-tool-delta-job ts)) (vector? (ts-vcs ts)))
    (let ((need (find (lambda (it)
                        (and (eq? (vector-ref it 0) 'tool)
                             (> (vector-length it) 13)
                             (not (vector-ref it 13))
                             (string? (vector-ref it 11))
                             (string? (vector-ref it 12))
                             (not (string=? (vector-ref it 11) (vector-ref it 12)))
                             (or (= *detail* 2) (flipped? (ts-flips ts) 'tool it))))
                      (ts-items ts))))
      (when need
        (let ((cmd (vcs-names-command (ts-vcs ts) (tui-snap-dir ts) (vector-ref need 11) (vector-ref need 12))))
          (ts-tool-delta-job-set! ts (cons (shell-job-start! "tdelta" "sh" cmd 8 '()) need))))))
  ;; Patch reads never delay commands. Only expanded files within inline limit (or forced) need a reader.
  (let ((job (ts-patch-job ts)))
    (when job
      (let ((sj (car job)) (file (cdr job)))
        (cond
          ((not (tui-patch-wanted? ts file))
           (shell-job-abort! sj)
           (ts-patch-job-set! ts #f))
          ((shell-job-pump! sj)
           (change-patch-set! file
             (cond ((or (sj-timed-out? sj) (not (eqv? (sj-exit-code sj) 0))) "Could not read this patch.")
                   ((> (sj-total-bytes sj) *shell-max-mem-bytes*) "Patch exceeds the 2 MiB display limit.")
                   (else (drop-trailing-blank (diff-without-its-title (tui-shown-output ts sj) (last (change-paths file)))))))
           (ts-patch-job-set! ts #f)
           (ts-dirty?-set! ts #t))))))
  (when (and (not (ts-patch-job ts)) (vector? (ts-vcs ts)))
    (let ((next (tui-next-patch-file ts)))
      (when next
        (let ((cmd (vcs-diff-command (ts-vcs ts) (tui-snap-dir ts) next
                                     (and *diff-by-difft?* (difft-available?)))))
          (ts-patch-job-set! ts (cons (shell-job-start! "patch" "sh" cmd 10 '()) next)))))))

(define (tui-start-llm-turn! ts)
  (tui-apply-held-model! ts)
  (tui-run-begin! ts)
  (let ((ss (tui-ensure-session! ts)))
    (session-ingest-child-costs! ss)
    (session-ingest-name! ss)
    (if (session-over-budget? ss)
        (begin
          (tui-append-item! ts (vector 'notice
                                       (string-append "Session budget reached ($" (fmt-fixed (ss-total-cost ss) 4)
                                                      " / $" (fmt-fixed (ss-budget ss) 2)
                                                      "). Raise or clear the budget in `/settings` → `Agent & Safety` to continue.")
                                       #t))
          (tui-flash! ts "budget reached" 2500 #t)
          (ts-phase-set! ts 'idle)
          (tui-run-end! ts #f #t))
        (begin
          ;; Refresh Codex OAuth token lazily if expired before sending
          (when (eq? (ss-proto ss) 'codex)
            (session-refresh-endpoint! ss (ts-cfg ts)))
          (tui-rotate-spinner! ts)
          (tui-emit-progress! ts 'indeterminate)
          (ts-turn-start-ms-set! ts (now-ms))
          (model-used! (ss-provider ss) (ss-model ss))
          ;; Add streaming assistant placeholder item
          (let* ((asst (vector 'assistant "" "" (ts-sp-label ts)))
                 (sync (vector asst #f #f 0))
                 (sys-p (build-system-prompt (ss-shell-name ss) (ss-transcript-path ss)
                                             (ss-proto ss) #f (cfg-default-memory (ts-cfg ts))))
                 (req (prov-build-request (ss-proto ss) (ss-model ss) sys-p
                                          (ss-items-vec ss) (ss-shell-name ss)
                                          provider: (ss-provider ss)
                                          thinking: (ss-thinking ss)
                                          session-id: (session-id ss))))
            (let ((ps (handle-exceptions exn
                        (begin
                          (tui-append-item! ts (vector 'notice (string-append "Request error: " (condition->message exn)) #t))
                          (ts-phase-set! ts 'idle)
                          (tui-run-end! ts #f #t)
                          #f)
                        (prov-start-stream!
                         (ss-proto ss) (ss-base-url ss) (ss-api-key ss) req (ss-dir ss)
                         extra-headers: (ss-extra-headers ss)
                         on-text: (lambda (d)
                                    (tui-run-delta! ts d)
                                    (vector-set! sync 1 #t))
                         on-thinking: (lambda (d)
                                        (tui-run-delta! ts d)
                                        (vector-set! sync 2 #t))))))
              (when ps
                (vector-set! (ts-run ts) 5 (now-ms))
                (tui-append-item! ts asst)
                (tui-pin-changes-at-end! ts)
                (ts-stream-set! ts ps)
                (ts-stream-sync-set! ts sync)
                (ts-phase-set! ts 'streaming))))))))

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
        (changes (vector-ref (ts-run ts) 6))
        (ss (ts-session ts)))
    (when (and (pair? tcs) (eq? (ts-vcs ts) 'unknown))
      (ts-vcs-set! ts (handle-exceptions _ #f (vcs-detect (current-directory)))))
    (cond
      ;; Steering arrived while running tools: skip remaining unexecuted tool calls cleanly
      ((pair? (ts-steer-queue ts))
       (when (pair? tcs)
         (for-each (lambda (tc)
                     (let* ((cid (vector-ref tc 0))
                            (args (vector-ref tc 2))
                            (cmd (tool-call-command args))
                            (to (tool-call-timeout args (cfg-default-timeout-s (ts-cfg ts))))
                            (t-item (make-tool-item cid (ss-shell-name ss) cmd to 'skipped "[skipped due to user steering]" #f #f)))
                       (tui-append-item! ts t-item)
                       (ts-tool-results-set! ts (cons (cons cid "[skipped due to user steering]")
                                                      (ts-tool-results ts)))))
                   tcs)
         (ts-pending-tcs-set! ts '()))
       (let ((edit-st (session-check-transcript-edit! ss))
             (res-list (reverse (ts-tool-results ts))))
         (when (eq? edit-st 'adopted)
           (tui-flash! ts "transcript · edited by the model" 1500))
         (when (string? edit-st)
           (tui-append-item! ts (vector 'notice edit-st #t)))
         (ts-tool-results-set! ts '())
         (tui-egress-check-and-continue! ts res-list edit-st #t)))
      ((null? tcs)
       ;; All tool calls in turn finished: check transcript edit, run egress gate, dispatch next LLM turn
       (let ((edit-st (session-check-transcript-edit! ss))
             (res-list (reverse (ts-tool-results ts))))
         (when (eq? edit-st 'adopted)
           (tui-flash! ts "transcript · edited by the model" 1500))
         (when (string? edit-st)
           (tui-append-item! ts (vector 'notice edit-st #t)))
         (ts-tool-results-set! ts '())
         (tui-egress-check-and-continue! ts res-list edit-st #f)))
      ((ts-snap ts) (ts-phase-set! ts 'tool))
      ((and (vector? (ts-vcs ts)) (not (vector-ref changes 1)))
       (tui-snap-start! ts 'base changes)
       (ts-phase-set! ts 'tool))
      (else
       (let* ((tc (car tcs))
              (cid (vector-ref tc 0))
              (args (vector-ref tc 2))
              (cmd (tool-call-command args))
              (to (tool-call-timeout args (cfg-default-timeout-s (ts-cfg ts))))
              (sh (ss-shell-name ss))
              (t-item (make-tool-item cid sh cmd to 'pending "" #f))
              (before-snap (or (and (string? (vector-ref changes 2)) (vector-ref changes 2))
                               (and (string? (vector-ref changes 1)) (vector-ref changes 1)))))
         (vector-set! t-item 11 before-snap)
         (ts-pending-tcs-set! ts (cdr tcs))
         (tui-append-item! ts t-item)
         (tui-pin-changes-at-end! ts)
         (let ((sj (shell-job-start! cid sh cmd to
                                     (session-child-env ss (ts-cfg ts))
                                     (session-sandbox-spec (ts-cfg ts) ss))))
           (ts-tool-job-set! ts (cons sj t-item))
           (ts-phase-set! ts 'tool)))))))

(define (tui-cancel-active! ts #!optional (discard? #f))
  (when (ts-stream ts)
    (tui-flush-stream! ts (ts-stream ts) (now-ms) #t)
    (prov-abort! (ts-stream ts))
    (ts-stream-set! ts #f)
    (ts-stream-sync-set! ts #f))
  (when (ts-askpass ts)
    (tui-askpass-answer! (ts-askpass ts) #f "")
    (ts-askpass-set! ts #f))
  (when (ts-secret ts)
    (tui-secret-answer! (vector-ref (ts-secret ts) 2) "refused")
    (ts-secret-set! ts #f))
  (when (ts-egress-gate ts)
    (ts-egress-gate-set! ts #f))
  (when (ts-tool-job ts)
    (let ((sj (car (ts-tool-job ts)))
          (it (cdr (ts-tool-job ts))))
      (shell-job-abort! sj)
      (vector-set! it 5 'error)
      (vector-set! it 6 (tui-shown-output ts sj))
      (vector-set! it 7 #t)
      (vector-set! it 9 (- (now-ms) (sj-start-ms sj)))
      (vector-set! it 10 'cancelled)
      (let ((changes (and (ts-run ts) (vector-ref (ts-run ts) 6))))
        (when (and (not discard?) changes (string? (vector-ref changes 1)))
          (tui-snap-start! ts 'after changes it)))))
  ;; Providers require one result per call, even if we quit during a batch.
  (when (eq? (ts-phase ts) 'tool)
    (let* ((ss (ts-session ts))
           (sj (and (ts-tool-job ts) (car (ts-tool-job ts))))
           (results (append (reverse (ts-tool-results ts))
                            (if sj
                                (list (cons (sj-call-id sj)
                                            (shell-job-format-result sj (ss-dir ss) (session-next-cmd-seq! ss) (ts-ephemeral-secrets ts))))
                                '())
                            (map (lambda (tc) (cons (vector-ref tc 0) "[cancelled before execution]"))
                                 (ts-pending-tcs ts))))
           (edit (session-check-transcript-edit! ss)))
      (session-append-tool-results! ss results (and (string? edit) edit))))
  (ts-tool-job-set! ts #f)
  ;; Leaving, or another session: your command stops too, or its output would land there.
  (when (and discard? (ts-user-job ts)) (tui-cancel-user-job! ts))
  (unless (ts-user-job ts) (ts-ephemeral-secrets-set! ts '()))
  (when (ts-login-session ts)
    (login-abort! (ts-login-session ts))
    (ts-login-session-set! ts #f))
  (when (and (ts-snap ts) (or discard? (eq? (vector-ref (ts-snap ts) 1) 'base)))
    (shell-job-abort! (vector-ref (ts-snap ts) 0))
    (ts-snap-set! ts #f))
  (when (and discard? (ts-tool-delta-job ts))
    (shell-job-abort! (car (ts-tool-delta-job ts)))
    (ts-tool-delta-job-set! ts #f))
  (when (and discard? (ts-patch-job ts))
    (shell-job-abort! (car (ts-patch-job ts)))
    (ts-patch-job-set! ts #f))
  (ts-pending-tcs-set! ts '())
  (ts-tool-results-set! ts '())
  (ts-phase-set! ts 'idle)
  (tui-run-end! ts #t)
  (when discard? (ts-outcome-set! ts #f))
  (when (tui-has-queued? ts)
    (tui-dequeue-to-editor! ts)))

;;; ---------------------------------------------------------------------------
;;; Slash commands
;;; ---------------------------------------------------------------------------

;; `thinking` is a level chosen for this model now, which the model then remembers, or
;; #f for the level the model has already.
;; During a turn the transcript holds a call whose result is not in yet, and the next
;; reply comes in the format of the model that runs. So a model chosen then is held,
;; and runs from the next request on, or from the end of the turn.
(define (tui-apply-model! ts prov id thinking save?)
  (if (eq? (ts-phase ts) 'idle)
      (tui-switch-model! ts prov id thinking save?)
      (begin
        (ts-held-model-set! ts (list prov id thinking save?))
        (tui-flash! ts (string-append "model · " id " · from the next request") 2000))))

(define (tui-apply-held-model! ts)
  (let ((h (ts-held-model ts)))
    (when h
      (ts-held-model-set! ts #f)
      (apply tui-switch-model! ts h))))

(define (tui-switch-model! ts prov id thinking save?)
  (let ((cfg (ts-cfg ts)))
    (unless (and (not thinking) (equal? prov (cfg-provider cfg)) (equal? id (cfg-model cfg)))
      (cfg-thinking-set! cfg thinking))
    (cfg-provider-set! cfg prov)
    (cfg-model-set! cfg id)
    ;; Clear stale --base-url override when switching to a different provider
    (cfg-base-url-set! cfg #f)
    (if (ts-session ts)
        (session-refresh-endpoint! (ts-session ts) cfg)
        (cfg-resolve-thinking! cfg prov id))
    (when thinking
      (handle-exceptions _ #f (model-used-put! prov id (cfg-thinking cfg))))
    (when save?
      (handle-exceptions _ #f (save-user-defaults! prov id)))
    (tui-flash! ts
                (string-append (if save? (string-append "default · " prov "/") "model · ")
                               id " · " (cfg-thinking cfg))
                2000)))

;; The model in use remembers `level`. With #f it forgets, and is back at its own level.
(define (tui-apply-thinking! ts level)
  (let* ((cfg (ts-cfg ts))
         (ss (ts-session ts))
         (cur (if ss (cons (ss-model ss) (ss-provider ss)) (cfg-display-model-provider cfg))))
    (handle-exceptions _ #f (model-used-put! (cdr cur) (car cur) level))
    (cfg-thinking-set! cfg level)
    (let ((th (cfg-resolve-thinking! cfg (cdr cur) (car cur))))
      (when ss (ss-thinking-set! ss th))
      (tui-flash! ts (string-append (if level "thinking · " "thinking · reset · ") th) 1600))))

;; Split "provider/model-id" at the first '/' so OpenRouter ids ("openrouter/a/b") stay intact.
(define (split-model-key k)
  (let ((sl (str-index-of k "/")))
    (and sl (> sl 0) (< (+ sl 1) (string-length k))
         (cons (substring k 0 sl) (substring k (+ sl 1))))))

;; Alt+N: cycle through favourite models (or recent models if no favourites are starred).
(define (tui-cycle-model! ts)
  (let* ((cfg (ts-cfg ts))
         (ss (ts-session ts))
         (cur (if ss (cons (ss-model ss) (ss-provider ss)) (cfg-display-model-provider cfg)))
         (cur-key (model-key (cdr cur) (car cur)))
         (pool (cond
                 ((pair? *favourites*) *favourites*)
                 (else
                  (let ((rec (map car (handle-exceptions _ '() (models-used-read)))))
                    (if (>= (length rec) 2)
                        (take rec (min 8 (length rec)))
                        (map (lambda (m) (model-key (me-provider m) (me-id m)))
                             (collect-available-models cfg (cdr cur) (car cur)))))))))
    (if (< (length pool) 2)
        (tui-flash! ts "star models in /models (ctrl+f) to cycle" 1800)
        (let* ((n (length pool))
               (at (let loop ((xs pool) (i 0))
                     (cond ((null? xs) -1)
                           ((string=? (car xs) cur-key) i)
                           (else (loop (cdr xs) (+ i 1))))))
               (next-key (list-ref pool (modulo (+ at 1) n)))
               (parts (split-model-key next-key)))
          (when parts
            (tui-apply-model! ts (car parts) (cdr parts) #f #f))))))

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
         (raw-models (collect-available-models cfg cur-prov cur-model))
         ;; when each model was last used; the one in use counts as used now
         (used (let* ((rows (handle-exceptions _ '() (models-used-read)))
                      (key (model-key cur-prov cur-model))
                      (row (assoc key rows)))
                 (cons (cons key (cons (now-epoch) (if row (cddr row) '())))
                       rows)))
         ;; Older than five minutes: ask every provider. Otherwise ask only those that
         ;; have no list yet, which is the provider you have just signed in to.
         (jobs (handle-exceptions _ '()
                 (if (catalog-stale?)
                     (begin (catalog-mark!) (catalog-start-refreshes! cfg))
                     (catalog-start-refreshes! cfg #t))))
         (mp (make-model-panel raw-models '() 0 (or initial-query "")
                               cur-prov cur-model saved-prov saved-model (cfg-default-thinking cfg)
                               (cfg-thinking cfg) #f
                               jobs
                               (if (pair? jobs) "Refreshing model catalogs…" #f)
                               'dim
                               'custom used)))
    (unless *open-providers* (set! *open-providers* (list cur-prov)))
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
         (m (model-lookup-entry (cdr mp) (car mp)))
         (levels (me-levels m))
         (cur (cfg-resolve-thinking! cfg (cdr mp) (car mp)))
         ;; where the model is when it remembers no level
         (saved (entry-resolve-thinking m #f #f (cfg-default-thinking cfg)))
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
                                             (string-append "Logged in to `claude-code` (" (or who "claude.ai") "). Open `/models` (`Ctrl+L`) to select a Claude model.")
                                             #f))
                (tui-flash! ts "logged in · claude-code"))
              ;; Suspend alt-screen & raw TTY cleanly, run `claude auth login` interactively, then restore TUI.
              (begin
                (tty-leave-raw!)
                (let ((rc (proc-run-fg (list cbin "auth" "login") (claude-subscription-env-unset))))
                  (tty-enter-raw!)
                  (tty-set-alt-active! #t)
                  (tty-write-all (tui-enter-alt-seq (ts-cfg ts)))
                  (ts-prev-screen-set! ts #f)
                  (ts-dirty?-set! ts #t)
                  (receive (ok2? who2 detail2) (claude-auth-status)
                    (if ok2?
                        (begin
                          (auth-save! "claude-code" `((type . "claude-cli") (account . ,(or who2 "claude.ai"))))
                          (tui-append-item! ts (vector 'notice
                                                       (string-append "Logged in to `claude-code` (" (or who2 "claude.ai") "). Open `/models` (`Ctrl+L`) to select a Claude model.")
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
                   (tui-append-item! ts (vector 'notice (string-append "Login failed to start: " (condition->message exn)) #t))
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
                        (vector "codex"       "codex"       (tag "codex"       "Sign in with ChatGPT") #f))))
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
                            (let ((warn (auth-logout! val)))
                              (if warn
                                  (tui-append-item! ts (vector 'notice warn #t))
                                  (tui-flash! ts (string-append "logged out · " val)))))
                          (ts-dirty?-set! ts #t))))))))

;; A setting's choices in the picker, over /settings: Enter keeps the one under the cursor,
;; Esc keeps what was, and either goes back to /settings where it was. on-move shows the
;; choice under the cursor as you move.
(define (tui-open-setting-picker! ts title choices current choose! #!optional (on-move #f))
  (let ((back (ts-settings ts)))
    (tui-close-panels! ts)
    (ts-picker-set!
     ts
     (picker-open title choices current
                  (lambda (val)
                    (ts-picker-set! ts #f)
                    (ts-settings-set! ts back)
                    (cond (val (choose! val))
                          (on-move (on-move current)))
                    (ts-dirty?-set! ts #t))
                  #f on-move))))

(define (tui-choose-spinner! ts val)
  (cfg-spinner-set! (ts-cfg ts) val)
  (handle-exceptions _ #f (save-user-setting! "spinner" val))
  (tui-rotate-spinner! ts))

(define (tui-choose-label! ts val)
  (cfg-spinner-label-set! (ts-cfg ts) val)
  (handle-exceptions _ #f (save-user-setting! "spinnerLabel" val))
  (tui-rotate-spinner! ts))

(define (tui-show-palette! ts name)
  (set-palette! name)
  (ts-prev-screen-set! ts #f))

(define (tui-choose-palette! ts name)
  (tui-show-palette! ts name)
  (handle-exceptions _ #f (save-user-setting! "palette" *palette-name*)))

(define (tui-open-spinner-picker! ts)
  (let ((names (spinner-all-names)))
    (tui-open-setting-picker!
     ts "spinner"
     (cons (vector "random" "shuffle"
                   (string-append "random from all " (number->string (length names)) " spinners every turn")
                   #f)
           (map (lambda (n)
                  (let ((idx (spinner-find-index n)))
                    (vector n n (spinner-preview idx 5) idx)))
                names))
     (or (cfg-spinner (ts-cfg ts)) "random")
     (lambda (val) (tui-choose-spinner! ts val)))))

(define (tui-open-label-picker! ts)
  (tui-open-setting-picker!
   ts "thinking label"
   (cons (vector "random" "shuffle" "random thinking label every turn" #f)
         (map (lambda (l) (vector l l #f #f)) (thinking-all-labels (cfg-nsfw (ts-cfg ts)))))
   (or (cfg-spinner-label (ts-cfg ts)) "random")
   (lambda (val) (tui-choose-label! ts val))))

(define (tui-open-palette-picker! ts)
  (tui-open-setting-picker!
   ts "palette"
   (map (lambda (n) (vector n n (palette-swatches n) #f)) (available-palette-names))
   *palette-name*
   (lambda (name) (tui-choose-palette! ts name))
   (lambda (name) (tui-show-palette! ts name))))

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
                 "`esc` cancel · `esc` twice on empty prompt: session tree (`/tree`)\n"
                 "`ctrl+c` clear prompt (twice to leave) · `ctrl+d` leave\n"
                 "`ctrl+o` cycle commands: collapsed · compact · expanded · `ctrl+t` toggle thoughts\n"
                 "`ctrl+p` cycle `Σ` diffs: collapsed · files · expanded\n"
                 "click a command for output & file delta, or `Σ` for post-turn diffs\n"
                 "`ctrl+l` models · `alt+n` cycle favourite models · `tab` complete a command\n"
                 "`ctrl+g` write prompt in `$EDITOR` · `down` in empty prompt: jobs\n"
                 "`alt+o` last command output in `$PAGER` · `alt+p` / `alt+e` open active diff in pager/editor\n"
                 "`ctrl+v` paste the clipboard, text or image · or paste an image file path\n\n"
                 "`!` your shell: the model gets the command and its output with your next message\n"
                 "`!!` your shell, and the model sees none of it\n\n"
                 "`/` commands: "
                 (str-join (map (lambda (e) (string-append "`" (car e) "`")) *slash-commands*) " "))
                #f)))
      ((string=? cmd "/jobs")
       (tui-open-jobs-panel! ts))
      ((string=? cmd "/usage")
       (tui-open-usage-panel! ts))
      ((string=? cmd "/settings")
       (tui-open-settings! ts))
      ((string=? cmd "/debug")
       (set! *debug-view?* (not *debug-view?*))
       (handle-exceptions _ #f (save-user-setting! "debugView" *debug-view?*))
       (ts-dirty?-set! ts #t)
       (tui-flash! ts (if *debug-view?* "debug · on" "debug · off") 1400))
      ((string=? cmd "/models")
       (tui-open-models-panel! ts arg))
      ((string=? cmd "/thinking")
       (let* ((ss (ts-session ts))
              (cur (if ss (cons (ss-model ss) (ss-provider ss)) (cfg-display-model-provider (ts-cfg ts))))
              (levels (model-thinking-levels (cdr cur) (car cur))))
         (cond
           ((= (string-length arg) 0) (tui-open-thinking-panel! ts))
           ((string=? arg "reset") (tui-apply-thinking! ts #f))
           ((member arg levels) (tui-apply-thinking! ts arg))
           (else
            (tui-append-item! ts (vector 'notice
                                         (string-append "`" (car cur) "` has no thinking level `" arg
                                                        "`. It has: `" (str-join levels "`, `")
                                                        "`. `/thinking reset` forgets the level chosen for it.")
                                         #t))))))
      ((string=? cmd "/login")
       (if (= (string-length arg) 0)
           (tui-open-login-picker! ts)
           (tui-start-login! ts arg)))
      ((string=? cmd "/logout")
       (if (= (string-length arg) 0)
           (tui-open-logout-picker! ts)
           (let ((warn (auth-logout! arg)))
             (if warn
                 (tui-append-item! ts (vector 'notice warn #t))
                 (tui-flash! ts (string-append "logged out · " arg))))))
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
                 (tui-resume-or-ask-dir! ts dir)
                 (tui-append-item! ts (vector 'notice (string-append "No session matches `" arg "`") #t))))))
      ((string=? cmd "/tree")
       (tui-open-tree-panel! ts))
      ((string=? cmd "/name")
       (let ((ss (tui-ensure-session! ts)))
         (if (> (string-length arg) 0)
             (begin
               (ss-name-set! ss arg)
               (ss-named?-set! ss #t)
               (if (file-exists? (ss-transcript-path ss))
                   (session-write-meta! ss)
                   (session-write-transcript! ss))
               (ts-dirty?-set! ts #t))
             (tui-append-item! ts (vector 'notice (string-append "`" (session-id ss) "` " (ss-name ss)) #f)))))
      ((or (string=? cmd "/clear") (string=? cmd "/new"))
       (ts-steer-queue-set! ts '())
       (ts-followup-queue-set! ts '())
       (tui-cancel-active! ts #t)
       (ts-last-dir-set! ts (tui-saved-dir ts))
       (ts-session-set! ts #f)
       (ts-items-set! ts '())
       (ts-flips-set! ts '())
       (tui-clear-selection! ts)
       (ts-scroll-top-set! ts 0)
       (ts-follow-end?-set! ts #t)
       (ts-dirty?-set! ts #t))
      (else
       (tui-append-item! ts (vector 'notice (string-append "Unknown command: `" cmd "` (try `/help`)") #t))))))

;; Run a command of your own in the session's shell, beside whatever the model does. It
;; starts no turn. queue is where a ! command's output goes if the model still works when
;; it ends: 'steer, with the next request (Enter), or 'followup, after the run (Alt+Enter).
(define (tui-run-user-shell! ts cmd private? queue)
  (let* ((to (cfg-default-timeout-s (ts-cfg ts)))
         (ss (handle-exceptions _ #f (tui-ensure-session! ts)))
         (it (make-tool-item "user" (if private? "!!" "!") cmd to 'pending "" #f)))
    (tui-append-item! ts it)
    (when (eq? (ts-phase ts) 'idle)
      (tui-rotate-spinner! ts)
      (ts-turn-start-ms-set! ts (now-ms)))
    (ts-user-job-set! ts (vector (shell-job-start! "user" (cfg-shell (ts-cfg ts)) cmd to
                                                   (if ss (session-child-env ss (ts-cfg ts)) '())
                                                   (and ss (session-sandbox-spec (ts-cfg ts) ss)))
                                 it queue))))

;; The number of a command's log, taken when the command ends: your command and the
;; model's can run at once, and must not share one.
(define (session-next-cmd-seq! ss)
  (ss-cmd-seq-set! ss (+ (ss-cmd-seq ss) 1))
  (ss-cmd-seq ss))

;; Your command, ended or stopped: its item shows how, and the slot is free again.
(define (tui-end-user-job! ts status code)
  (let* ((sj (vector-ref (ts-user-job ts) 0))
         (it (vector-ref (ts-user-job ts) 1)))
    (vector-set! it 5 status)
    (vector-set! it 6 (tui-shown-output ts sj))
    (vector-set! it 7 (eq? status 'error))
    (vector-set! it 9 (- (now-ms) (sj-start-ms sj)))
    (vector-set! it 10 code)
    (ts-user-job-set! ts #f)
    (ts-dirty?-set! ts #t)))

;; Stop your command: what it printed stays on screen, the model gets none of it.
(define (tui-cancel-user-job! ts)
  (shell-job-abort! (vector-ref (ts-user-job ts) 0))
  (tui-end-user-job! ts 'error 'cancelled)
  (ts-outcome-set! ts 'stopped)
  (unless (ts-tool-job ts) (ts-ephemeral-secrets-set! ts '())))

;; Your command has ended. !! keeps its output from the model. A ! command's output goes
;; to the model while it works, by the queue chosen when it started, or else into the
;; transcript for your next message.
(define (tui-finish-user-job! ts)
  (let* ((job (ts-user-job ts))
         (sj (vector-ref job 0))
         (code (or (sj-exit-code sj) 0))
         (err? (or (not (= code 0)) (sj-timed-out? sj)))
         (private? (string=? (vector-ref (vector-ref job 1) 2) "!!"))
         (ephem (ts-ephemeral-secrets ts)))
    (tui-end-user-job! ts (if err? 'error 'success) (if (sj-timed-out? sj) 'timeout code))
    (unless (ts-tool-job ts) (ts-ephemeral-secrets-set! ts '())) ; a password may be for the model's
    (when (ts-session ts) (session-ingest-name! (ts-session ts)))
    (tui-jobs-look-now! ts)
    (unless private?
      (handle-exceptions exn
        (tui-append-item! ts (vector 'notice (format "Not added to the transcript: ~A" exn) #t))
        (let* ((ss (tui-ensure-session! ts))
               (msg (string-append "I ran this myself:\n```\n$ " (sj-command sj) "\n"
                                   (shell-job-format-result sj (ss-dir ss) (session-next-cmd-seq! ss) ephem)
                                   "\n```")))
          (cond
            ((eq? (ts-phase ts) 'idle)
             (tui-take-up-edit! ts ss)       ; the command may have been an edit of the transcript
             (session-append-user! ss msg #f))
            ((eq? (vector-ref job 2) 'followup)
             (ts-followup-queue-set! ts (append (ts-followup-queue ts) (list msg))))
            (else
             (ts-steer-queue-set! ts (append (ts-steer-queue ts) (list msg))))))))))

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
      ((and mode (ts-user-job ts))
       (tui-flash! ts "a command of yours is running" 1400))
      (else
       (editor-history-push! ed text (eq? mode 'private) (tui-pills-expand ts text 'editor))
       (ed-hist-idx-set! ed -1)
       (ed-undo-set! ed '())
       (ed-typing?-set! ed #f)
       (ed-text-set! ed "")
       (ed-cursor-set! ed 0)
       (ed-scroll-top-set! ed 0)
       (ts-shell-mode-set! ts #f)
       (ts-comp-set! ts #f)
       (ts-follow-end?-set! ts #t)
       (tui-clear-selection! ts)
       (cond
         (mode
          (tui-run-user-shell! ts (tui-pills-expand ts typed 'model) (eq? mode 'private) queue-mode))
         ((slash-command-text? text)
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
;;   0  count commands, show failures and anything running for at least a second
;;   1  each command with the end of its output, as under a run you have unfolded
;;   2  each command in full with forty lines of its output
;; Changed files and thoughts (Ctrl+T) are independent of command detail.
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
        (block '())               ; consecutive commands, newest first
        (block-thoughts 0))       ; hidden thoughts folded into the current work block
    (define (row! r) (set! rows (cons r rows)) (set! n (+ n 1)))
    ;; The rows of one part of an item: kept ones when nothing they are drawn from has
    ;; changed, else what `draw` gives (rows, or rows and handle offsets/pairs).
    ;; Each handle entry in `hs` is either an integer row-offset (using `kind`) or (offset . handle-kind).
    (define (part! it part kind key draw)
      (let* ((key (cons width (cons *style* (cons *palette-name* (cons *diff-inline-limit* (cons *debug-view?* key))))))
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
        (for-each (lambda (h)
                    (if (pair? h)
                        (set! handles (cons (cons (+ n (car h)) (cons (cdr h) it)) handles))
                        (set! handles (cons (cons (+ n h) (cons kind it)) handles))))
                  (vector-ref e 4))
        (for-each row! (vector-ref e 3))
        (vector-ref e 3)))
    (define (tool-part! it)
      (let ((mode (cond
                    ((flipped? flips 'tool-all it) 'all)
                    ((= *detail* 2) (if (flipped? flips 'tool it) 'all 'open))
                    ((flipped? flips 'tool it) 'open)
                    (else 'compact))))
        (part! it 'tool 'tool
               (list mode (vector-ref it 5) (vector-ref it 6) (vector-ref it 9) (vector-ref it 10)
                     (and (> (vector-length it) 13) (vector-ref it 13))
                     (and (eq? (vector-ref it 5) 'pending) (quotient now 1000)))
               (lambda ()
                 (receive (rs hs) (tool-item-rows it mode width now)
                   (values rs (map (lambda (off) (if (= off 0) '(0 . tool) (cons off 'tool-all))) hs)))))))
    (define (file-part! file #!optional (indent ""))
      (let ((open? (tui-file-open? ts file))
            (force? (flipped? flips 'file-force file)))
        (part! file 'file 'file (list open? force? (change-patch file) indent)
               (lambda () (file-rows file open? force? width indent)))))
    ;; A part that stands by itself, after a blank row.
    (define (alone! it part key draw)
      (row! "")
      (part! it part #f key draw))
    (define (close-block!)
      (let ((join-th (if (and (= *detail* 0) (not *show-thoughts?*)) block-thoughts 0)))
        (set! block-thoughts 0)
        (when (or (pair? block) (> join-th 0))
          (let* ((tools (reverse block))
                 (head (if (pair? tools) (car tools) 'thoughts-only))
                 (open? (or (> *detail* 0) (and (pair? tools) (flipped? flips 'block head)))))
            (set! block '())
            (row! "")
            (when (= *detail* 0)
              (set! handles (cons (cons n (cons 'block head)) handles))
              (row! (block-row tools join-th open? width)))
            (let loop ((rest tools) (apart? #f))
              (when (pair? rest)
                (let* ((it (car rest)) (status (vector-ref it 5))
                       (running? (and (eq? status 'pending) (vector-ref it 8) (>= (- now (vector-ref it 8)) 1000))))
                  (cond
                    (open?
                     (when apart? (row! ""))
                     (let ((rs (tool-part! it))) (loop (cdr rest) (and (pair? rs) (pair? (cdr rs))))))
                    (running?
                     (if (flipped? flips 'tool it) (tool-part! it)
                         (part! it 'now 'tool (list (quotient now 1000))
                                (lambda () (receive (hd _cut) (tool-head-row it width now) (values (list hd) '(0))))))
                     (loop (cdr rest) #f))
                    (else (loop (cdr rest) apart?))))))))))
    (if (null? (ts-items ts))
        (for-each row! (render-startup-header (cfg-name (ts-cfg ts)) width))
        (for-each
         (lambda (it)
           (case (vector-ref it 0)
             ((tool)
              (if (tool-mine it)
                  (begin (close-block!) (row! "") (tool-part! it))
                  (set! block (cons it block))))
             ((run-stats)
              (when *debug-view?*
                (close-block!)
                (part! it 'run-stats #f '() (lambda () (list (render-run-stats-row it width))))))
             ((changes)
              (close-block!)
              (let ((files (vector-ref it 3)))
                (when (pair? files)
                  (let ((open? (tui-changes-open? ts it)))
                    (row! "")
                    (set! handles (cons (cons n (cons 'changes it)) handles))
                    (row! (changes-head-row files open? width))
                    (when open?
                      (for-each (lambda (f) (file-part! f "  ")) files))))))
             ((assistant)
              (let ((text (vector-ref it 1))
                    (th (vector-ref it 2)))
                (when (and (string? th) (not (string=? (str-trim th) "")))
                  (if *show-thoughts?*
                      (begin
                        (close-block!)
                        (row! "")
                        (let ((full? (not (flipped? flips 'thought it))))
                          (part! it 'thought 'thought (list full? th)
                                 (lambda () (values (thought-rows th full? width) '(0))))))
                      (set! block-thoughts (+ block-thoughts 1))))
                (when (> (string-length text) 0)
                  (close-block!)
                  ;; Guaranteed blank padding row before the assistant answer (via alone!).
                  (alone! it 'answer (list text (and (str-contains? text "![") *images-version*))
                          (lambda () (render-markdown text width (gutter-width)))))))
             ((user)
              (close-block!)
              (alone! it 'user '() (lambda () (cdr (render-user-item (vector-ref it 1) (vector-ref it 2) width)))))
             ((notice)
              (close-block!)
              (alone! it 'notice '() (lambda () (cdr (render-notice-item (vector-ref it 1) (vector-ref it 2) width)))))))
         (ts-items ts)))
    (close-block!)
    (when (tui-working? ts)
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

;; A click on a burst, Σ diff header, file, large-diff offer, command or thought acts on it.
(define (tui-click-row! ts row #!optional (col 0))
  (let ((h (assv row *row-handles*)))
    (and h
         (let* ((f (cdr h))
                (kind (car f))
                (target (cdr f))
                (same? (lambda (x) (and (eq? (car x) kind) (eq? (cdr x) target)))))
           (cond
             ((and (eq? kind 'block) (eq? target 'thoughts-only))
              (tui-set-show-thoughts! ts #t)
              (handle-exceptions _ #f (save-user-setting! "showThoughts" *show-thoughts?*))
              #t)
             ((eq? kind 'file-offer)
              (ts-active-diff-file-set! ts target)
              (let* ((cv (ts-content-vec ts))
                     (plain (if (and (>= row 0) (< row (vector-length cv)))
                                (strip-terminal-sequences (vector-ref cv row))
                                ""))
                     (p-pos (str-index-of plain "[p] $PAGER"))
                     (e-pos (str-index-of plain "[e] $EDITOR")))
                (cond
                  ((and p-pos (>= col p-pos) (< col (+ p-pos 10)))
                   (tui-open-diff-in-pager! ts target))
                  ((and e-pos (>= col e-pos) (< col (+ e-pos 11)))
                   (tui-open-file-in-editor! ts target))
                  (else
                   (ts-flips-set! ts (cons (cons 'file-force target) (ts-flips ts)))
                   (ts-follow-end?-set! ts #t)
                   (ts-dirty?-set! ts #t))))
              #t)
             (else
              (let* ((was-flipped? (flipped? (ts-flips ts) kind target))
                     (was-open? (cond
                                  ((eq? kind 'changes) (tui-changes-open? ts target))
                                  ((eq? kind 'file)    (tui-file-open? ts target))
                                  (else was-flipped?)))
                     (opening? (not was-open?)))
                (when (eq? kind 'file)
                  (change-patch-set! target #f)
                  (when opening?
                    (ts-active-diff-file-set! ts target)))
                (ts-flips-set! ts (if was-flipped?
                                      (filter (lambda (x) (not (same? x))) (ts-flips ts))
                                      (cons f (ts-flips ts))))
                ;; Opening Σ or a changed file auto-scrolls to the bottom so expanded files/diffs stay in view.
                (ts-follow-end?-set! ts (and opening? (memq kind '(changes file)) #t))
                (ts-dirty?-set! ts #t)
                #t)))))))

;; Ctrl+O, Ctrl+T, and Ctrl+P reset only their own overrides.
;; Clear selection so shrinking the transcript never leaves stale row coordinates.
(define (tui-set-detail! ts level)
  (set! *detail* (modulo (+ level 3) 3))
  (tui-clear-selection! ts)
  (ts-flips-set! ts (filter (lambda (f) (memq (car f) '(changes file file-force thought))) (ts-flips ts)))
  (ts-dirty?-set! ts #t))

(define (tui-set-show-thoughts! ts on?)
  (set! *show-thoughts?* on?)
  (tui-clear-selection! ts)
  (ts-flips-set! ts (filter (lambda (f) (not (eq? (car f) 'thought))) (ts-flips ts)))
  (ts-dirty?-set! ts #t))

(define (tui-set-diff-detail! ts level)
  (set! *diff-detail* (modulo (+ level 3) 3))
  (tui-clear-selection! ts)
  (ts-flips-set! ts (filter (lambda (f) (not (memq (car f) '(changes file)))) (ts-flips ts)))
  (when (> *diff-detail* 0)
    (ts-follow-end?-set! ts #t))
  (when (= *diff-detail* 2)
    (let ((last-ch (let loop ((xs (ts-items ts)) (found #f))
                     (if (null? xs) found
                         (loop (cdr xs)
                               (if (and (eq? (vector-ref (car xs) 0) 'changes)
                                        (pair? (vector-ref (car xs) 3)))
                                   (car xs) found))))))
      (when last-ch
        (ts-active-diff-file-set! ts (car (vector-ref last-ch 3))))))
  (ts-dirty?-set! ts #t))

;; The directory collar works in, by its last name: ~ for home, / for the root.
(define (tui-project-name)
  (let ((d (shorten-home (current-directory))))
    (if (member d '("~" "/")) d (pathname-strip-directory d))))

;; The window title: a mark, then the project and the session. ? collar waits for you,
;; ◦ it works or a command of yours runs. Then how the last run ended, until you press a
;; key or come back: ✓ done, ▪ stopped by you, × failed.
(define (tui-title ts)
  (let* ((ss (ts-session ts))
         (name (if (and ss (not (string=? (ss-name ss) ""))) (ss-name ss) (cfg-name (ts-cfg ts))))
         (mark (cond ((or (ts-secret ts) (ts-askpass ts) (ts-egress-gate ts)) "? ")
                     ((tui-working? ts) "◦ ")
                     (else (case (ts-outcome ts)
                             ((done) "✓ ")
                             ((stopped) "▪ ")
                             ((failed) "× ")
                             (else ""))))))
    (string-append mark (terminal-label (tui-project-name)) ": "
                   (truncate-to-width (terminal-label name) 80 "…"))))

;; Left: path, session name, context, cost and jobs. Right: shell, model and thinking level.
(define (tui-render-footer ts width)
  (let* ((dim (lambda (s) (theme-fg 'dim s)))
         (dir (terminal-label (shorten-home (current-directory))))
         (loc (if (ts-branch ts) (string-append dir " (" (ts-branch ts) ")") dir))
         (ss (ts-session ts))
         (sname (and ss (not (string=? (ss-name ss) ""))
                     (truncate-to-width (terminal-label (ss-name ss)) 32 "…")))
         (mp (if ss (cons (ss-model ss) (ss-provider ss)) (cfg-display-model-provider (ts-cfg ts))))
         (model-id (car mp))
         (meter
          (if (not ss)
              '()
              (let* ((win (or (me-ctx (ss-model-entry ss)) 0))
                     (ctx-tok (ss-context-tokens ss))
                     ;; A request that went through shows the window is at least that big
                     (pct (if (and (> win 0) (<= ctx-tok win)) (* (/ ctx-tok win) 100.0) 0.0))
                     (ctx-col (cond ((> pct 90.0) 'error) ((> pct 70.0) 'warning) (else 'dim)))
                     (cost (ss-total-cost ss))
                     (budget (ss-budget ss))
                     (cost-col (cond
                                 ((and budget (> budget 0) (>= cost budget)) 'error)
                                 ((and budget (> budget 0) (>= cost (* budget 0.8))) 'warning)
                                 (else 'dim)))
                     (cost-str (cond
                                 ((and budget (> budget 0))
                                  (string-append "$" (fmt-fixed cost 2) " / $" (fmt-fixed budget 2)))
                                 ((> cost 0.0)
                                  (string-append "$" (fmt-fixed cost 2)))
                                 (else #f)))
                     ;; A subscription is not billed by the token: the sum is what the API would charge
                     (cost-str (if (and cost-str (memq (ss-proto ss) '(claude-code codex)))
                                   (string-append cost-str " (sub)")
                                   cost-str)))
                (append
                 (if (> ctx-tok 0)
                     (list (vector 1 (string-append "ctx " (fmt-tokens ctx-tok)) (lambda (s) (theme-fg ctx-col s))))
                     '())
                 (if cost-str (list (vector 2 cost-str (lambda (s) (theme-fg cost-col s)))) '())))))
         (nj (cdr (ts-jobs ts)))
         (dbg-segs (if *debug-view?*
                       (append
                        (if (and (eq? (ts-phase ts) 'idle) (number? (ts-last-tps ts)))
                            (list (vector 2 (string-append (fmt-fixed (ts-last-tps ts) 1) " tok/s")
                                          (lambda (s) (theme-fg 'teal s))))
                            '())
                        (list (vector 4 (string-append (number->string (ts-cols ts)) "×" (number->string (ts-rows ts))
                                                       " · " (fmt-fixed (ts-last-frame-ms ts) 1) "ms")
                                      dim)))
                       '()))
         ;; what still runs is never the part that gives way, and says which key shows it
         (left (append (list (vector 0 loc dim))
                       (if sname (list (vector 3 sname dim)) '())
                       meter
                       dbg-segs
                       (if (> nj 0)
                           (list (vector 0 (string-append (number->string nj) (if (= nj 1) " job ↓" " jobs ↓"))
                                         (lambda (s) (theme-fg 'teal s))))
                           '())))
         (th (or (cfg-thinking (ts-cfg ts)) "off"))
         (sh (cfg-shell (ts-cfg ts)))
         (right (dim (str-join (filter identity
                                       (list (and (not (string=? sh "bash")) sh)
                                             model-id
                                             (and (not (member th '("off" "default"))) th)))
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
    ((or (ts-askpass ts) (ts-secret ts))
     (values (credential-render ts cols rows) #f #f))
    ((ts-egress-gate ts)
     (values (egress-gate-render ts cols) #f #f))
    ((ts-model-panel ts)
     (values (mp-render (ts-model-panel ts) cols (max 8 (- rows 2)) now) #f #f))
    ((ts-thinking-panel ts)
     (values (tp-render (ts-thinking-panel ts) cols now) #f #f))
    ((ts-jobs-panel ts)
     (values (jp-render ts cols (max 8 (- rows 2))) #f #f))
    ((ts-usage-panel ts)
     (values (up-render ts cols) #f #f))
    ((ts-settings ts)
     (values (settings-render ts cols) #f #f))
    ((ts-dir-prompt ts)
     (values (dir-prompt-render ts cols) #f #f))
    ((ts-resume-panel ts)
     (values (rp-render (ts-resume-panel ts) cols (max 8 (- rows 2))) #f #f))
    ((ts-tree-panel ts)
     (values (trp-render (ts-tree-panel ts) cols (max 8 (- rows 2))) #f #f))
    ((ts-picker ts)
     (values (picker-render (ts-picker ts) cols (max 5 (- rows 2)) now) #f #f))
    (else
     (let* ((qrows (render-queued-rail-rows (map (lambda (s) (tui-pills-expand ts s 'label)) (ts-steer-queue ts))
                                            (map (lambda (s) (tui-pills-expand ts s 'label)) (ts-followup-queue ts))
                                            cols (max 3 (quotient rows 3))))
            (matches (tui-completions ts))
            (steps (tui-path-steps ts))
            (crows (cond
                     ((pair? matches)
                      (render-completion-rows matches (tui-completion-index ts matches) cols
                                              (max 3 (min 8 (quotient rows 3)))))
                     (steps
                      ;; each path by what follows the directory they share
                      (let ((dir (let ((s (str-last-index-of (common-prefix (vector-ref steps 2)) "/"))) (if s (+ s 1) 0))))
                        (render-completion-rows (map (lambda (p) (list (substring p dir) "" "")) (vector-ref steps 2))
                                                (vector-ref steps 3) cols (max 3 (min 8 (quotient rows 3))) 'purple)))
                     (else (render-image-rows ts cols)))))
       (receive (ed-lines cur-r cur-c)
           (editor-render (ts-editor ts) cols
                          (not (eq? (ts-phase ts) 'idle))
                          (cfg-show-hardware-cursor (ts-cfg ts))
                          (or (cfg-thinking (ts-cfg ts)) "off")
                          (and (ts-login-session ts) #t)
                          (ts-shell-mode ts)
                          (lambda (ch) (tui-pill-label ts ch))
                          (let ((spans (prompt-path-spans (ed-text (ts-editor ts)))))
                            (lambda (i) (any (lambda (sp) (and (>= i (car sp)) (< i (cdr sp)))) spans))))
         (let* ((sep (dock-separator-row cols))
                (body (append qrows crows ed-lines))
                (styled (if (eq? *panel-style* 'recessed) (wrap-panel-chrome body cols) body)))
           (values (cons sep styled)
                   (and cur-r (+ 1 (length qrows) (length crows) cur-r))
                   cur-c)))))))

;; Text is as wide as the terminal, or as the measure you set if that is less. The scroll
;; bar stays at the terminal's edge.
(define (tui-text-width cols) (if *measure* (min cols *measure*) cols))

(define (tui-render-frame! ts #!optional (lead-seq #f))
  (let* ((frame-t0 (now-ms-f))
         (cols (max 10 (ts-cols ts)))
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
      ;; btop-style background: when *theme-bg?* is #f, terminal default bg stays transparent;
      ;; when *theme-bg?* is #t (and palette != "terminal"), theme base00 owns every row.
      (let* ((prev (ts-prev-screen ts))
             (title (tui-title ts))
             (term-mode? (string=? *palette-name* "terminal"))
             (use-bg? (and *theme-bg?* (not term-mode?)))
             (use-fg? (or use-bg? (and (not term-mode?) (not (string=? *palette-name* "default")))))
             (fg (if use-fg? (theme-code 'text #f) ""))
             (bg (if use-bg? (theme-code 'bg #t) ""))
             (base (string-append fg bg))
             (reset-base (if (or use-fg? use-bg?) (string-append "\x1b[0m" base) "\x1b[0m"))
             (same-cols? (and prev (= (ts-prev-cols ts) cols)))
             (full? (or (not prev) (not same-cols?) (not (= (ts-prev-rows ts) rows))))
             (need-clear? (or (not prev) (and use-bg? (not same-cols?))))
             (buf
              (call-with-output-string
                (lambda (out)
                  (when lead-seq (display lead-seq out))
                  (display TERM-SYNC-BEGIN out)
                  (for-each (lambda (s) (display s out)) (reverse *image-out*))
                  (set! *image-out* '())
                  (unless (and prev (equal? title (ts-prev-title ts)))
                    (display (string-append "\x1b]2;" title "\x1b\\") out)
                    (ts-prev-title-set! ts title))
                  (when need-clear?
                    (when use-bg? (display bg out))
                    (display "\x1b[2J" out))
                  (do ((r 0 (+ r 1)))
                      ((= r rows))
                    (let ((line (vector-ref screen r)))
                      (when (or full?
                                (not (string=? line (vector-ref prev r))))
                        (display "\x1b[" out)
                        (display (+ r 1) out)
                        (display ";1H" out)
                        (when (or use-fg? use-bg?) (display base out))
                        (display "\x1b[2K" out)
                        (when (> (string-length line) 0)
                          (let* ((l1 (if use-fg? (str-replace-all line "\x1b[39m" fg) line))
                                 (l2 (if use-bg? (str-replace-all l1 "\x1b[49m" bg) l1))
                                 (l3 (if (or use-fg? use-bg?)
                                         (str-replace-all l2 "\x1b[0m" reset-base)
                                         l2)))
                            (display l3 out)))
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
        (ts-last-frame-ms-set! ts (max 0.0 (- (now-ms-f) frame-t0)))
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
         (if (and (>= y vp-h) (or (ts-askpass ts) (ts-secret ts)))
             (let ((ask (or (ts-askpass ts) (ts-secret ts))))
               (vector-set! ask 4 (max 0 (+ (vector-ref ask 4) (* dir 3))))
               (ts-dirty?-set! ts #t))
             (tui-scroll-by! ts (* dir (if alt? 15 3))))))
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
       (tui-set-pointer! ts #t)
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
               ;; A click, not a drag, on a link or a handle row: open it, fold/unfold or invoke action
               (if (and (not (ts-sel-dragged? ts))
                        (= (ts-last-click-count ts) 1)
                        (>= y 0) (< y vp-h) (< (+ (ts-scroll-top ts) y) tot)
                        (cond ((tui-link-at ts x y) => (lambda (url) (tui-open-link! ts url) #t))
                              (else (tui-click-row! ts (+ (ts-scroll-top ts) y) (sel-pt-col pt)))))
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
         (ts-dirty?-set! ts #t))
       (let ((clickable? (and motion? (not (tui-any-panel-open? ts))
                              (>= y 0) (< y vp-h)
                              (or (assv (+ (ts-scroll-top ts) y) *row-handles*) (tui-link-at ts x y))
                              #t)))
         (tui-set-pointer! ts clickable?))))))

(define (tui-handle-picker-key! ts key)
  (let* ((pk (ts-picker ts))
         (cnt (length (pk-shown pk))))
    (cond
      ((or (eq? key 'esc) (eq? key 'ctrl-c))
       ((pk-on-done pk) #f))
      ((and (or (eq? key 'tab) (eq? key 'shift-tab)) (pk-other-tab pk))
       (let ((next (pk-other-tab pk)))
         (unless (string=? (pk-query pk) (pk-query next))
           (picker-update-filter! next (pk-query pk)))
         (ts-picker-set! ts next)))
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
    (when (and (pk-on-move pk) (eq? (ts-picker ts) pk) (pair? (pk-shown pk)))
      ((pk-on-move pk) (vector-ref (list-ref (pk-shown pk) (pk-index pk)) 0)))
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
      ((eq? key 'tab)
       (mp-sort-by-set! mp (case (mp-sort-by mp) ((custom) 'recent) ((recent) 'name) ((name) 'provider) (else 'custom)))
       (mp-refilter! mp (mp-selected-row mp)))
      ((eq? key 'shift-tab)
       (mp-sort-by-set! mp (case (mp-sort-by mp) ((custom) 'provider) ((provider) 'name) ((name) 'recent) (else 'custom)))
       (mp-refilter! mp (mp-selected-row mp)))
      ((and (pair? (mp-selected-row mp)) (memq key '(enter left right alt-h alt-l)))
       ;; a provider's row: enter folds or opens it, ← folds it, → opens it
       (let* ((p (car (mp-selected-row mp)))
              (open (or *open-providers* '()))
              (others (filter (lambda (x) (not (string=? x p))) open))
              (open? (if (eq? key 'enter) (not (member p open)) (memq key '(right alt-l)))))
         (set! *open-providers* (if open? (cons p others) others))
         (mp-refilter! mp (mp-selected-row mp))))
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
           (let ((lvl (mp-chosen-for mp m))
                 (save? (eq? key 'ctrl-s)))
             (mp-dispose! mp)
             (ts-model-panel-set! ts #f)
             (tui-apply-model! ts (me-provider m) (me-id m) lvl save?)))))
      ((eq? key 'delete)
       ;; the model forgets its level, and shows the one it has of its own
       (let ((m (mp-selected-model mp)))
         (when m
           (let ((k (model-key (me-provider m) (me-id m))))
             (handle-exceptions _ #f (model-used-put! (me-provider m) (me-id m) #f))
             (mp-chosen-thinking-set! mp #f)
             (mp-used-set! mp (map (lambda (r) (if (string=? (car r) k) (list k (cadr r)) r))
                                   (mp-used mp)))))))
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
      ((eq? key 'enter)
       (let ((lvl (tp-selected-level tp)))
         (ts-thinking-panel-set! ts #f)
         (tui-apply-thinking! ts lvl)))
      ((eq? key 'delete)
       (ts-thinking-panel-set! ts #f)
       (tui-apply-thinking! ts #f))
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
             (tui-apply-thinking! ts lvl))))))
    (ts-dirty?-set! ts #t)))

(define (tui-handle-key! ts key)
  ;; How the last run ended shows in the title until you press a key or come back.
  (when (and (ts-outcome ts) (not (eq? key 'focus-out)))
    (ts-outcome-set! ts #f)
    (ts-dirty?-set! ts #t))
  (cond
    ((eq? key 'focus-in)
     (ts-focused?-set! ts #t))
    ((eq? key 'focus-out)
     (ts-focused?-set! ts #f)
     (ts-sel-press?-set! ts #f)
     (ts-sel-autoscroll-dir-set! ts 0)
     (ts-sb-drag?-set! ts #f))
    ((or (ts-askpass ts) (ts-secret ts))
     (case key
       ((up down page-up page-down)
        (let* ((ask (or (ts-askpass ts) (ts-secret ts)))
               (step (if (memq key '(page-up page-down)) (credential-page-size (ts-rows ts)) 1))
               (delta (if (memq key '(up page-up)) (- step) step)))
          (vector-set! ask 4 (max 0 (+ (vector-ref ask 4) delta)))
          (ts-dirty?-set! ts #t)))
       (else (if (ts-askpass ts) (tui-handle-askpass-key! ts key) (tui-handle-secret-key! ts key)))))
    ((ts-egress-gate ts)
     (tui-handle-egress-gate-key! ts key))
    ((ts-model-panel ts)
     (tui-handle-model-panel-key! ts key))
    ((ts-thinking-panel ts)
     (tui-handle-thinking-panel-key! ts key))
    ((ts-jobs-panel ts)
     (tui-handle-jobs-panel-key! ts key))
    ((ts-usage-panel ts)
     (tui-handle-usage-panel-key! ts key))
    ((ts-settings ts)
     (tui-handle-settings-key! ts key))
    ((ts-dir-prompt ts)
     (tui-handle-dir-prompt-key! ts key))
    ((ts-resume-panel ts)
     (tui-handle-resume-panel-key! ts key))
    ((ts-tree-panel ts)
     (tui-handle-tree-panel-key! ts key))
    ((ts-picker ts)
     (tui-handle-picker-key! ts key))
    (else
      (let* ((ed (ts-editor ts))
             (before (ed-text ed))
             (before-cursor (ed-cursor ed)))
        (unless (memq key '(tab shift-tab)) (set! *path-steps* #f))
        (cond
          ((eq? key 'ctrl-c)
           (cond
             ((or (not (eq? (ts-phase ts) 'idle)) (ts-login-session ts))
              (tui-cancel-active! ts))
             ((ts-user-job ts)
              (tui-cancel-user-job! ts))
             ((> (string-length (ed-text ed)) 0)
              (ed-text-set! ed "") (ed-cursor-set! ed 0) (ts-dirty?-set! ts #t))
             ((ts-shell-mode ts)
              (ts-shell-mode-set! ts #f) (ts-dirty?-set! ts #t))
             ((and (pair? (ts-ctrl-c-ms ts))
                   (eq? (car (ts-ctrl-c-ms ts)) 'ctrl-c)
                   (<= (- (now-ms) (cdr (ts-ctrl-c-ms ts))) 1500))
              (ts-quit?-set! ts #t))
             (else
              (ts-ctrl-c-ms-set! ts (cons 'ctrl-c (now-ms)))
              (tui-flash! ts "ctrl+c again to quit" 1500))))
          ((eq? key 'ctrl-d)
           (when (= (string-length (ed-text ed)) 0)
             (ts-quit?-set! ts #t)))
          ((eq? key 'esc)
           (cond
             ((pair? (tui-completions ts))
              (ts-comp-set! ts (cons (ed-text ed) -1)) (ts-dirty?-set! ts #t))
             ((or (not (eq? (ts-phase ts) 'idle)) (ts-login-session ts)) (tui-cancel-active! ts))
             ((ts-user-job ts) (tui-cancel-user-job! ts))
             ((and (ts-shell-mode ts) (= (string-length (ed-text ed)) 0))
              (ts-shell-mode-set! ts #f) (ts-dirty?-set! ts #t))
             ((ts-sel-anchor ts) (tui-clear-selection! ts) (ts-dirty?-set! ts #t))
             ((= (string-length (ed-text ed)) 0)
              (if (and (pair? (ts-ctrl-c-ms ts))
                       (eq? (car (ts-ctrl-c-ms ts)) 'esc)
                       (<= (- (now-ms) (cdr (ts-ctrl-c-ms ts))) 1500))
                  (begin
                    (ts-ctrl-c-ms-set! ts #f)
                    (tui-open-tree-panel! ts))
                  (when (let ((ss (ts-session ts)))
                          (and ss (or (pair? (ss-tree-nodes ss))
                                      (> (vector-length (ss-items-vec ss)) 0))))
                    (ts-ctrl-c-ms-set! ts (cons 'esc (now-ms)))
                    (tui-flash! ts "esc again for tree" 1500))))))
          ((eq? key 'ctrl-l)
           (tui-open-models-panel! ts ""))
          ((eq? key 'ctrl-g)
           (tui-edit-prompt-externally! ts))
          ((eq? key 'alt-o)
           (tui-page-last-command! ts))
          ((eq? key 'alt-p)
           (tui-open-diff-in-pager! ts (ts-active-diff-file ts)))
          ((eq? key 'alt-e)
           (tui-open-file-in-editor! ts (ts-active-diff-file ts)))
          ((eq? key 'alt-n)
           (tui-cycle-model! ts))
          ((eq? key 'ctrl-v)
           (tui-paste-clipboard! ts))
          ((and (eq? key 'tab) (ts-shell-mode ts))
           (let ((c (tui-shell-history-match ts (ed-text ed))))
             (when c
               (ed-text-set! ed c)
               (ed-cursor-set! ed (string-length c))
               (ts-dirty?-set! ts #t))))
          ((eq? key 'tab)
           (let ((matches (tui-completions ts)))
             (if (pair? matches)
                 (let* ((e (list-ref matches (tui-completion-index ts matches)))
                        (t (if (string=? (cadr e) "") (car e) (string-append (car e) " "))))
                   (ed-text-set! ed t)
                   (ed-cursor-set! ed (string-length t))
                   (ts-comp-set! ts #f)
                   (ts-dirty?-set! ts #t))
                 (tui-complete-path! ts 1))))
          ((and (eq? key 'shift-tab) (not (ts-shell-mode ts)))
           (tui-complete-path! ts -1))
          ((eq? key 'ctrl-o)
           ;; 3 stages: collapsed (0), compact (1, default), expanded (2); persisted in config.sexp
           (tui-set-detail! ts (+ *detail* 1))
           (handle-exceptions _ #f (save-user-setting! "detail" (list-ref *detail-names* *detail*)))
           (tui-flash! ts (string-append "commands · " (list-ref *detail-names* *detail*)) 1200))
          ((eq? key 'ctrl-t)
           ;; strictly 2 states: shown (dimmed inline with ⬩) or hidden; persisted in config.sexp
           (tui-set-show-thoughts! ts (not *show-thoughts?*))
           (handle-exceptions _ #f (save-user-setting! "showThoughts" *show-thoughts?*))
           (tui-flash! ts (if *show-thoughts?* "thoughts · shown" "thoughts · hidden") 1200))
          ((eq? key 'ctrl-p)
           ;; 3 stages: collapsed (0, default), files (1), expanded (2); persisted in config.sexp
           (tui-set-diff-detail! ts (+ *diff-detail* 1))
           (handle-exceptions _ #f (save-user-setting! "diffView" (list-ref *diff-detail-names* *diff-detail*)))
           (tui-flash! ts (string-append "diffs · " (list-ref *diff-detail-names* *diff-detail*)) 1200))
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
          ((eq? key 'ctrl-w)     (editor-delete-space-word-back! ed) (ts-dirty?-set! ts #t))
          ((eq? key 'word-back)  (editor-delete-word-back! ed) (ts-dirty?-set! ts #t))
          ((eq? key 'alt-d)      (editor-delete-word-fwd! ed) (ts-dirty?-set! ts #t))
          ((eq? key 'ctrl-y)     (editor-insert! ed (ed-kill ed)) (ts-dirty?-set! ts #t))
          ((eq? key 'undo)       (editor-undo! ed) (ts-dirty?-set! ts #t))
          ((eq? key 'ctrl-z)     (tui-suspend! ts))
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
          ((and (memq key '(up down)) (pair? (tui-completions ts)))
           (tui-completion-move! ts (tui-completions ts) (if (eq? key 'up) -1 1)))
          ((eq? key 'up)
           (cond
             ((and (= (string-length (ed-text ed)) 0) (tui-has-queued? ts))
              (tui-dequeue-to-editor! ts))
             ((= (editor-line-start ed) 0)
              (tui-history! ts editor-history-prev!))
             (else
              (editor-move-line! ed -1)
              (ts-dirty?-set! ts #t))))
          ;; Down in an empty prompt that is not walking its history: the jobs, if there are any
          ((and (eq? key 'down) (= (string-length (ed-text ed)) 0) (< (ed-hist-idx ed) 0)
                (not (ts-shell-mode ts)) (pair? (tui-jobs-list ts)))
           (tui-open-jobs-panel! ts))
          ((eq? key 'down)
           (let ((le (editor-line-end ed)))
             (if (= le (string-length (ed-text ed)))
                 (tui-history! ts editor-history-next!)
                 (editor-move-line! ed 1)))
           (ts-dirty?-set! ts #t))
          ((string? key)
           (tui-clear-selection! ts)
           (editor-insert! ed key)
           (tui-absorb-shell-prefix! ts)
           (ts-dirty?-set! ts #t)))
        (editor-note-change! ed key before before-cursor)))))

;;; Incremental VT/CSI/SGR-mouse/bracketed-paste input parser

;; Parse Kitty/xterm CSI modifier field `<mod>[:<event>]`.
;; Modifiers bitmask (val - 1): 1=shift, 2=alt, 4=ctrl, 8=super, 16=hyper, 32=meta,
;; 64=caps_lock, 128=num_lock. Returns (cons mods ev-type), or #f on malformed,
;; key-release (:3), or Super/Hyper/Meta. Lock bits (64/128) are allowed and ignored.
(define (parse-kitty-mod-ev field)
  (let* ((subs (string-split field ":" #t))
         (mod-raw (and (pair? subs)
                       (> (string-length (car subs)) 0)
                       (string->number (car subs))))
         (ev-type (cond
                    ((not (pair? subs)) #f)
                    ((null? (cdr subs)) 1)
                    ((null? (cddr subs))
                     (and (> (string-length (cadr subs)) 0)
                          (string->number (cadr subs))))
                    (else #f))))
    (and (integer? mod-raw) (>= mod-raw 1)
         (integer? ev-type) (not (= ev-type 3))
         (let ((mods (- mod-raw 1)))
           (and (= (bitwise-and mods 56) 0)
                (cons mods ev-type))))))

;; Decode Kitty keyboard protocol `CSI <codepoint>[:...][;<modifiers>[:<event>]]u`.
;; Strictly fail-closed on empty/malformed sub-parameters and ignores key-release (:3).
(define (parse-kitty-csi csi)
  (let ((clen (string-length csi)))
    (if (<= clen 1)
        #f
        (let* ((body (substring csi 0 (- clen 1)))
               (parts (string-split body ";" #t))
               (nparts (length parts))
               (p0 (if (pair? parts) (car parts) ""))
               (cp-subs (string-split p0 ":" #t))
               (cp (and (pair? cp-subs)
                        (> (string-length (car cp-subs)) 0)
                        (string->number (car cp-subs))))
               (me (cond
                     ((= nparts 1) (cons 0 1))
                     ((= nparts 2) (parse-kitty-mod-ev (cadr parts)))
                     (else #f))))
          (if (not (and (integer? cp) me))
              #f
              (let* ((mods (car me))
                     (shift? (not (= (bitwise-and mods 1) 0)))
                     (alt?   (not (= (bitwise-and mods 2) 0)))
                     (ctrl?  (not (= (bitwise-and mods 4) 0)))
                     (plain? (and (not shift?) (not alt?) (not ctrl?))))
                (cond
                  ((= cp 27) 'esc)
                  ((= cp 9)  (if shift? 'shift-tab 'tab))
                  ((or (= cp 13) (= cp 57414))
                   (cond (alt? 'alt-enter) ((or shift? ctrl?) 'newline) (else 'enter)))
                  ((= cp 127) (if (or alt? ctrl?) 'word-back 'backspace))
                  ((= cp 57417) (cond (plain? 'left)
                                      ((and (or ctrl? alt?) (not shift?)) 'word-left)
                                      (else #f)))
                  ((= cp 57418) (cond (plain? 'right)
                                      ((and (or ctrl? alt?) (not shift?)) 'word-right)
                                      (else #f)))
                  ((= cp 57419) (cond (plain? 'up)
                                      ((and alt? (not ctrl?) (not shift?)) 'alt-up)
                                      (else #f)))
                  ((= cp 57420) (cond (plain? 'down)
                                      ((and alt? (not ctrl?) (not shift?)) 'alt-down)
                                      (else #f)))
                  ((= cp 57421) (and plain? 'page-up))
                  ((= cp 57422) (and plain? 'page-down))
                  ((= cp 57423) (and plain? 'home))
                  ((= cp 57424) (and plain? 'end))
                  ((= cp 57426) (cond (plain? 'delete)
                                      ((and (or ctrl? alt?) (not shift?)) 'alt-d)
                                      (else #f)))
                  ((and (not ctrl?) (not alt?) (>= cp 57399) (<= cp 57408))
                   (string (integer->char (+ 48 (- cp 57399)))))
                  ((and (not ctrl?) (not alt?) (= cp 57409)) ".")
                  ((and (not ctrl?) (not alt?) (= cp 57410)) "/")
                  ((and (not ctrl?) (not alt?) (= cp 57411)) "*")
                  ((and (not ctrl?) (not alt?) (= cp 57412)) "-")
                  ((and (not ctrl?) (not alt?) (= cp 57413)) "+")
                  ((and (not ctrl?) (not alt?) (= cp 57415)) "=")
                  ((and (>= cp #xe000) (<= cp #xf8ff)) #f)
                  ((and ctrl? (not alt?))
                   (case cp
                     ((97 65)  'home)
                     ((99 67)  'ctrl-c)
                     ((100 68) 'ctrl-d)
                     ((101 69) 'end)
                     ((102 70) 'ctrl-f)
                     ((103 71) 'ctrl-g)
                     ((107 75) 'ctrl-k)
                     ((108 76) 'ctrl-l)
                     ((110 78) 'ctrl-n)
                     ((111 79) 'ctrl-o)
                     ((112 80) 'ctrl-p)
                     ((115 83) 'ctrl-s)
                     ((116 84) 'ctrl-t)
                     ((117 85) 'ctrl-u)
                     ((118 86) 'ctrl-v)
                     ((119 87) 'ctrl-w)
                     ((121 89) 'ctrl-y)
                     ((122 90) 'ctrl-z)
                     ((47)     'undo)
                     (else #f)))
                  ((and alt? (not ctrl?))
                   (case cp
                     ((98 66)  'word-left)
                     ((102 70) 'word-right)
                     ((100 68) 'alt-d)
                     ((110 78) 'alt-n)
                     ((111 79) 'alt-o)
                     ((112 80) 'alt-p)
                     ((101 69) 'alt-e)
                     ((114 82) 'alt-r)
                     ((104 72) 'alt-h)
                     ((108 76) 'alt-l)
                     (else #f)))
                  ((and (not ctrl?) (not alt?) (>= cp 32) (<= cp #x10ffff))
                   (utf8-encode-cp cp))
                  (else #f))))))))

;; Decode CSI key sequences: Kitty CSI u, xterm/Kitty functional keys (A/B/C/D/H/F/Z/~),
;; and modifyOtherKeys (27;<mod>;<cp>~). Masks off Kitty lock bits (caps_lock=64, num_lock=128)
;; so arrow and navigation keys keep working when NumLock or CapsLock is active.
(define (parse-csi-key csi)
  (let ((clen (string-length csi)))
    (if (= clen 0)
        #f
        (let ((final (string-ref csi (- clen 1)))
              (body (substring csi 0 (- clen 1))))
          (cond
            ((char=? final #\u)
             (parse-kitty-csi csi))
            ((memv final '(#\A #\B #\C #\D #\H #\F #\Z))
             (let ((me (if (= (string-length body) 0)
                           (cons 0 1)
                           (let ((parts (string-split body ";" #t)))
                             (and (= (length parts) 2)
                                  (string=? (car parts) "1")
                                  (parse-kitty-mod-ev (cadr parts)))))))
               (and me
                    (let* ((mods (car me))
                           (shift? (not (= (bitwise-and mods 1) 0)))
                           (alt?   (not (= (bitwise-and mods 2) 0)))
                           (ctrl?  (not (= (bitwise-and mods 4) 0)))
                           (plain? (and (not shift?) (not alt?) (not ctrl?))))
                      (case final
                        ((#\A) (cond (plain? 'up)
                                     ((and alt? (not ctrl?) (not shift?)) 'alt-up)
                                     (else #f)))
                        ((#\B) (cond (plain? 'down)
                                     ((and alt? (not ctrl?) (not shift?)) 'alt-down)
                                     (else #f)))
                        ((#\C) (cond (plain? 'right)
                                     ((and (or ctrl? alt?) (not shift?)) 'word-right)
                                     (else #f)))
                        ((#\D) (cond (plain? 'left)
                                     ((and (or ctrl? alt?) (not shift?)) 'word-left)
                                     (else #f)))
                        ((#\H) (and plain? 'home))
                        ((#\F) (and plain? 'end))
                        ((#\Z) (and (not ctrl?) (not alt?) 'shift-tab))
                        (else #f))))))
            ((char=? final #\~)
             (let* ((parts (string-split body ";" #t))
                    (nparts (length parts)))
               (cond
                 ;; xterm modifyOtherKeys: CSI 27 ; <mod> ; <cp> ~
                 ((and (= nparts 3) (string=? (car parts) "27"))
                  (let ((me (parse-kitty-mod-ev (cadr parts)))
                        (cp (and (> (string-length (caddr parts)) 0)
                                 (string->number (caddr parts)))))
                    (and me (integer? cp) (= cp 13)
                         (let* ((mods (car me))
                                (shift? (not (= (bitwise-and mods 1) 0)))
                                (alt?   (not (= (bitwise-and mods 2) 0)))
                                (ctrl?  (not (= (bitwise-and mods 4) 0))))
                           (cond (alt? 'alt-enter)
                                 ((or shift? ctrl?) 'newline)
                                 (else 'enter))))))
                 ;; Standard / Kitty tilde keys: CSI <num>[;<mod>[:<ev>]] ~
                 ((or (= nparts 1) (= nparts 2))
                  (let ((num (and (> (string-length (car parts)) 0)
                                  (string->number (car parts))))
                        (me (if (= nparts 1)
                                (cons 0 1)
                                (parse-kitty-mod-ev (cadr parts)))))
                    (and (integer? num) me
                         (let* ((mods (car me))
                                (shift? (not (= (bitwise-and mods 1) 0)))
                                (alt?   (not (= (bitwise-and mods 2) 0)))
                                (ctrl?  (not (= (bitwise-and mods 4) 0)))
                                (plain? (and (not shift?) (not alt?) (not ctrl?))))
                           (case num
                             ((1 7) (and plain? 'home))
                             ((4 8) (and plain? 'end))
                             ((3)   (cond (plain? 'delete)
                                          ((and (or ctrl? alt?) (not shift?)) 'alt-d)
                                          (else #f)))
                             ((5)   (and plain? 'page-up))
                             ((6)   (and plain? 'page-down))
                             (else  #f))))))
                 (else #f))))
            (else #f))))))

(define (parse-sgr-mouse seq)
  ;; seq is "<btn;x;yM" or "<btn;x;ym"
  (let ((len (string-length seq)))
    (if (< len 3)
        #f
        (let* ((last-ch (string-ref seq (- len 1)))
               (parts (string-split (substring seq 1 (- len 1)) ";")))
          (if (= (length parts) 3)
              (let ((b (string->number (car parts)))
                    (x (string->number (cadr parts)))
                    (y (string->number (caddr parts))))
                (if (and b x y)
                    (vector b (- x 1) (- y 1) (char=? last-ch #\m))
                    #f))
              #f)))))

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
                    (tui-take-paste! ts (str-replace-all (str-replace-all pasted "\r\n" "\n") "\r" "\n"))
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
                             (else
                              (let ((k (parse-csi-key csi)))
                                (when k (tui-handle-key! ts k)))))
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
                   ((char=? (string-ref buf 1) #\escape)
                    ;; Double Esc arriving in the same read chunk (non-Kitty terminals)
                    (ts-in-buf-set! ts (substring buf 1))
                    (ts-esc-pending-ms-set! ts #f)
                    (tui-handle-key! ts 'esc)
                    (loop))
                   (else
                    ;; Alt+key
                    (let ((c1 (string-ref buf 1)))
                      (ts-in-buf-set! ts (substring buf 2))
                      (ts-esc-pending-ms-set! ts #f)
                      (cond
                        ((or (char=? c1 #\return) (char=? c1 #\newline)) (tui-handle-key! ts 'alt-enter))
                        ((or (char=? c1 #\backspace) (= (char->integer c1) 127)) (tui-handle-key! ts 'word-back))
                        ((or (char=? c1 #\b) (char=? c1 #\B)) (tui-handle-key! ts 'word-left))
                        ((or (char=? c1 #\f) (char=? c1 #\F)) (tui-handle-key! ts 'word-right))
                        ((or (char=? c1 #\d) (char=? c1 #\D)) (tui-handle-key! ts 'alt-d))
                        ((or (char=? c1 #\n) (char=? c1 #\N)) (tui-handle-key! ts 'alt-n))
                        ((or (char=? c1 #\o) (char=? c1 #\O)) (tui-handle-key! ts 'alt-o))
                        ((or (char=? c1 #\p) (char=? c1 #\P)) (tui-handle-key! ts 'alt-p))
                        ((or (char=? c1 #\e) (char=? c1 #\E)) (tui-handle-key! ts 'alt-e))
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
                ((= b0 14) (ts-in-buf-set! ts (substring buf 1)) (tui-handle-key! ts 'ctrl-n) (loop))
                ((= b0 15) (ts-in-buf-set! ts (substring buf 1)) (tui-handle-key! ts 'ctrl-o) (loop))
                ((= b0 16) (ts-in-buf-set! ts (substring buf 1)) (tui-handle-key! ts 'ctrl-p) (loop))
                ((= b0 19) (ts-in-buf-set! ts (substring buf 1)) (tui-handle-key! ts 'ctrl-s) (loop))
                ((= b0 20) (ts-in-buf-set! ts (substring buf 1)) (tui-handle-key! ts 'ctrl-t) (loop))
                ((= b0 21) (ts-in-buf-set! ts (substring buf 1)) (tui-handle-key! ts 'ctrl-u) (loop))
                ((= b0 22) (ts-in-buf-set! ts (substring buf 1)) (tui-handle-key! ts 'ctrl-v) (loop))
                ((= b0 23) (ts-in-buf-set! ts (substring buf 1)) (tui-handle-key! ts 'ctrl-w) (loop))
                ((= b0 25) (ts-in-buf-set! ts (substring buf 1)) (tui-handle-key! ts 'ctrl-y) (loop))
                ((= b0 26) (ts-in-buf-set! ts (substring buf 1)) (tui-handle-key! ts 'ctrl-z) (loop))
                ((= b0 31) (ts-in-buf-set! ts (substring buf 1)) (tui-handle-key! ts 'undo) (loop))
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
    (when (or (tui-working? ts) (ts-picker ts))
      (add-deadline! (ts-sp-next-ms ts)))
    (when (ts-model-panel ts) (add-deadline! (+ now 10000)))
    (when (> (cdr (ts-jobs ts)) 0) (add-deadline! (+ now 1000)))
    (when (ts-jobs-panel ts) (add-deadline! (+ now 500)))
    (when (and (ts-usage-panel ts) (usage-pending? (ts-usage-panel ts))) (add-deadline! (+ now 100)))
    (when (images-pending?) (add-deadline! (+ now 50)))
    (when (ts-away ts) (add-deadline! (+ now 100)))
    (when (or (ts-snap ts) (ts-patch-job ts) (ts-tool-delta-job ts)) (add-deadline! (+ now 50)))
    (when (or (mp-slider-moving? (ts-model-panel ts))
              (tp-slider-moving? (ts-thinking-panel ts)))
      (add-deadline! (+ now 40)))
    (when (and (ts-model-panel ts) (pair? (mp-catalog-jobs (ts-model-panel ts))))
      (add-deadline! (+ now 100)))
    (when (ts-login-session ts)
      (add-deadline! (+ now 200)))
    (when (ts-stream-sync ts)
      (let ((sync (ts-stream-sync ts)))
        (when (or (vector-ref sync 1) (vector-ref sync 2))
          (add-deadline! (vector-ref sync 3)))))
    (when (ts-tool-job ts)
      (let ((sj (car (ts-tool-job ts))))
        (add-deadline! (min (+ now 100) (sj-deadline-ms sj)))
        (unless (= (sj-total-bytes sj) (sj-shown-bytes sj))
          (add-deadline! (+ (sj-shown-ms sj) 60)))))
    (when (ts-user-job ts)
      (let ((sj (vector-ref (ts-user-job ts) 0)))
        (add-deadline! (min (+ now 100) (sj-deadline-ms sj)))
        (unless (= (sj-total-bytes sj) (sj-shown-bytes sj))
          (add-deadline! (+ (sj-shown-ms sj) 60)))))
    (if best (max 5 best) -1)))

;; Materialize streamed deltas from prov-stream accumulators at ~30 Hz (and on EOF),
;; avoiding O(N^2) string-append and per-token Markdown re-renders.
(define (tui-flush-stream! ts ps now force?)
  (let ((sync (ts-stream-sync ts)))
    (when (and sync
               (or (vector-ref sync 1) (vector-ref sync 2))
               (or force? (>= now (vector-ref sync 3))))
      (let ((asst (vector-ref sync 0)))
        (when (vector-ref sync 1)
          (vector-set! asst 1 (string-concat-rev (ps-text-acc ps)))
          (vector-set! sync 1 #f))
        (when (vector-ref sync 2)
          (vector-set! asst 2 (string-concat-rev (ps-thinking-acc ps)))
          (vector-set! sync 2 #f))
        (vector-set! sync 3 (+ now 33))
        (ts-dirty?-set! ts #t)))))

;; Format live shell output only when new bytes arrived (throttled ~16 Hz) or on exit,
;; so quiet/long-running commands keep *row-cache* warm across spinner ticks.
(define (tui-pump-shown-output! ts sj it done? now)
  (when (or done?
            (and (not (= (sj-total-bytes sj) (sj-shown-bytes sj)))
                 (>= now (+ (sj-shown-ms sj) 60))))
    (vector-set! it 6 (tui-shown-output ts sj))
    (sj-shown-bytes-set! sj (sj-total-bytes sj))
    (sj-shown-ms-set! sj now)
    (ts-dirty?-set! ts #t)))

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
    (when (and (or (tui-working? ts) (ts-picker ts))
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
    (when (and (ts-usage-panel ts) (usage-pump! (ts-usage-panel ts)))
      (ts-dirty?-set! ts #t))
    (when (images-pump!)
      (set! *images-version* (+ *images-version* 1))
      (ts-dirty?-set! ts #t))
    ;; Background model catalog refresh jobs for open /models panel
    (when (and (ts-model-panel ts) (pair? (mp-catalog-jobs (ts-model-panel ts))))
      (let* ((mp (ts-model-panel ts))
             (sel (mp-selected-row mp))
             (added '())
             (refreshed-provs '())
             (still '()))
        (for-each
         (lambda (cj)
           (let ((res (catalog-job-pump! cj)))
             (if res
                 (when (pair? res)
                   (set! refreshed-provs (cons (cj-provider cj) refreshed-provs))
                   (set! added (append added res)))
                 (set! still (cons cj still)))))
         (mp-catalog-jobs mp))
        (mp-catalog-jobs-set! mp (reverse still))
        (when (pair? added)
          (let* ((kept (filter (lambda (m)
                                 (or (not (member (me-provider m) refreshed-provs))
                                     (mp-same-model? m (mp-cur-prov mp) (mp-cur-model mp))))
                               (mp-all mp)))
                 (merged (dedup-models (append added kept))))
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
      (let* ((ps (ts-stream ts))
             (done? (prov-pump! ps)))
        (tui-flush-stream! ts ps now done?)
        (when done?
          (let* ((res (prov-stream-result ps))
                 (ss (ts-session ts)))
            (ts-stream-set! ts #f)
            (ts-stream-sync-set! ts #f)
            (session-record-usage! ss res)
            (cond
              ;; HTTP 400 rollback on edited transcript
              ((and (not (cdr (assoc 'ok? res)))
                    (= (cdr (assoc 'status res)) 400)
                    (not (ts-reverted-once? ts))
                    (> (vector-length (ss-prev-items-vec ss)) 0))
               (ts-reverted-once?-set! ts #t)
               (session-rollback-transcript! ss)
               (tui-append-item! ts (vector 'notice "API rejected edited transcript.json (HTTP 400); reverted automatically and retrying." #t))
               (tui-start-llm-turn! ts))
              ;; refused as too long: start over from a pointer to the record, and ask again
              ((and (not (cdr (assoc 'ok? res)))
                    (oversize-refusal? (cdr (assoc 'status res)) (cdr (assoc 'error res)))
                    (tui-start-over-and-say! ts ss))
               (tui-start-llm-turn! ts))
              ((not (cdr (assoc 'ok? res)))
               (tui-append-item! ts (vector 'notice (cdr (assoc 'error res)) #t))
               (ts-phase-set! ts 'idle)
               (tui-run-end! ts #f #t))
              (else
               (let ((text (cdr (assoc 'text res)))
                     (thinking (cdr (assoc 'thinking res)))
                     (tcs (cdr (assoc 'tool-calls res)))
                     (tblocks (let ((p (assoc 'thinking-blocks res))) (if p (cdr p) '())))
                     (usage (cdr (assoc 'usage res))))
                 (tui-run-call-end! ts usage)
                 (session-append-assistant! ss text thinking tcs tblocks)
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
                          (tui-run-end! ts #f)
                          (tui-send-user! ts ss next-msg)
                          (tui-start-llm-turn! ts)))
                       (else
                        (ts-phase-set! ts 'idle)))))))))))
    ;; Active shell tool job
    (when (and (eq? (ts-phase ts) 'tool) (ts-tool-job ts))
      (let* ((sj (car (ts-tool-job ts)))
             (it (cdr (ts-tool-job ts)))
             (done? (shell-job-pump! sj)))
        (tui-pump-shown-output! ts sj it done? now)
        (when done?
          (let* ((ss (ts-session ts))
                 (code (or (sj-exit-code sj) 0))
                 (err? (or (not (= code 0)) (sj-timed-out? sj)))
                 (formatted (shell-job-format-result sj (ss-dir ss) (session-next-cmd-seq! ss) (ts-ephemeral-secrets ts))))
            (unless (ts-user-job ts) (ts-ephemeral-secrets-set! ts '()))
            (vector-set! it 5 (if err? 'error 'success))
            (vector-set! it 7 err?)
            (vector-set! it 9 (- (now-ms) (sj-start-ms sj)))
            (vector-set! it 10 (if (sj-timed-out? sj) 'timeout code))
            (ts-tool-results-set! ts (cons (cons (sj-call-id sj) formatted) (ts-tool-results ts)))
            (ts-tool-job-set! ts #f)
            (session-ingest-name! ss)
            (tui-jobs-look-now! ts)
            (let ((changes (vector-ref (ts-run ts) 6)))
              (when (string? (vector-ref changes 1)) (tui-snap-start! ts 'after changes it)))
            (tui-start-next-tool! ts)))))
    ;; A command you ran yourself (! or !!), beside whatever the model does
    (when (ts-user-job ts)
      (let* ((sj (vector-ref (ts-user-job ts) 0))
             (it (vector-ref (ts-user-job ts) 1))
             (done? (shell-job-pump! sj)))
        (tui-pump-shown-output! ts sj it done? now)
        (when done? (tui-finish-user-job! ts))))
    (tui-changes-tick! ts)
    (tui-asks-tick! ts now)
    (when (ts-jobs-panel ts) (ts-dirty?-set! ts #t))
    (when (and (ts-run ts) (eq? (ts-phase ts) 'idle))
      (tui-run-end! ts #f))
    (tui-jobs-tick! ts now)))

(define (tui-saved-dir ts)
  (let ((ss (ts-session ts)))
    (if (and ss (ss-last-hash ss)) (ss-dir ss) (ts-last-dir ts))))

(define (tui-exit-note ts)
  (let ((dir (tui-saved-dir ts)))
    (and dir
         (let* ((path (if (absolute-pathname? dir) dir (make-pathname (current-directory) dir)))
                (id (if (equal? (pathname-directory dir) (sessions-root)) (pathname-strip-directory dir) path)))
           (string-append "Transcript: " (terminal-label (make-pathname path "transcript.json")) "\n"
                          "Continue: " (shell-word (terminal-label (cfg-name (ts-cfg ts))))
                          " -c " (shell-word (terminal-label id)) "\n")))))

(define (tui-main cfg)
  (unless (tty-isatty?)
    (fprintf (current-error-port) "collar: interactive mode requires a TTY (use -p '<prompt>' for headless mode)\n")
    (exit 1))
  ;; A dumb terminal prints escape sequences as text.
  (let ((term (or (get-environment-variable "TERM") "")))
    (when (member term '("" "dumb"))
      (fprintf (current-error-port) "collar: interactive mode cannot draw on TERM=~A (use -p '<prompt>' for headless mode)\n" term)
      (exit 1)))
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
    (define (leave!)
      (tty-leave-raw!)
      (handle-exceptions exn
        (fprintf (current-error-port) "collar: session cleanup failed: ~A\n" exn)
        (begin (tui-close-panels! ts) (tui-cancel-active! ts #t)))
      (let ((note (tui-exit-note ts)))
        (when note (display note (current-error-port)))))
    ;; Enter alt screen & paint frame 0 immediately in one synchronized burst
    (handle-exceptions exn
      (begin
        (leave!)
        (let ((loc (and (condition? exn) (get-condition-property exn 'exn 'location #f))))
          (fprintf (current-error-port) "collar: fatal UI error~A: ~A\n"
                   (if loc (string-append " (" (format "~A" loc) ")") "")
                   (condition->message exn)))
        1)
      (begin
        ;; -c / --continue [id] reopen a session; --resume without an id asks which
        (let ((r (cfg-resume cfg)))
          (cond ((eq? r 'pick) (tui-open-resume-picker! ts))
                (r (let ((dir (session-find (if (string? r) r #t))))
                     (if dir
                         (tui-resume! ts dir)
                         (tui-append-item! ts (vector 'notice "No session to continue." #t)))))))
        (for-each (lambda (p) (tui-append-item! ts (vector 'notice p #t))) *config-problems*)
        (tui-render-frame! ts (tui-enter-alt-seq cfg))
        ;; The thinking level needs the stops of the model, and those are a file
        (let* ((asked (cfg-thinking cfg))
               (ss (ts-session ts))
               (cur (if ss (cons (ss-model ss) (ss-provider ss)) (cfg-display-model-provider cfg)))
               (th (cfg-resolve-thinking! cfg (cdr cur) (car cur))))
          (when (and asked (not (string=? asked th)))
            (tui-append-item! ts (vector 'notice
                                         (string-append "`" (car cur) "` has no thinking level `" asked
                                                        "`. It runs at `" th "`.")
                                         #t)))
          (ts-dirty?-set! ts #t))
        ;; Event loop (with instant first-snap + 60Hz drag coalescing on SIGWINCH)
        (let ((last-resize-ms 0)
              (resize-due-ms #f))
          (let loop ()
            (unless (or (ts-quit? ts) (positive? (tty-exit-signal)))
              (when (and (ts-held-model ts) (eq? (ts-phase ts) 'idle))
                (tui-apply-held-model! ts))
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
                (when (ts-user-job ts)
                  (add-poll-fd! (sj-fd (vector-ref (ts-user-job ts) 0))))
                (when (ts-snap ts) (add-poll-fd! (sj-fd (vector-ref (ts-snap ts) 0))))
                (when (ts-tool-delta-job ts) (add-poll-fd! (sj-fd (car (ts-tool-delta-job ts)))))
                (when (ts-patch-job ts) (add-poll-fd! (sj-fd (car (ts-patch-job ts)))))
                ;; Active OAuth callback listener fd
                (when (ts-login-session ts)
                  (add-poll-fd! (ls-listen-fd (ts-login-session ts))))
                ;; Background model catalog fetch fds
                (when (ts-model-panel ts)
                  (for-each (lambda (cj) (add-poll-fd! (cj-fd cj)))
                            (mp-catalog-jobs (ts-model-panel ts))))
                (let* ((base-to (tui-compute-timeout-ms ts))
                       (to (if resize-due-ms
                               (let ((rem (max 1 (- resize-due-ms (now-ms)))))
                                 (if (or (< base-to 0) (< rem base-to)) rem base-to))
                               base-to)))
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
                ;; The self-pipe wakes poll for both resize and termination.
                ;; First resize snaps in 0ms; continuous window-drag bursts coalesce at ~60Hz.
                (let ((now (now-ms)))
                  (when (and (sigwinch-drain!) (zero? (tty-exit-signal)))
                    (let ((nsz (tty-size)))
                      (ts-cols-set! ts (car nsz))
                      (ts-rows-set! ts (cdr nsz))
                      (if (>= (- now last-resize-ms) 16)
                          (begin
                            (set! last-resize-ms now)
                            (set! resize-due-ms #f)
                            (ts-dirty?-set! ts #t))
                          (set! resize-due-ms (+ last-resize-ms 16)))))
                  (when (and resize-due-ms (>= now resize-due-ms) (zero? (tty-exit-signal)))
                    (let ((nsz (tty-size)))
                      (ts-cols-set! ts (car nsz))
                      (ts-rows-set! ts (cdr nsz))
                      (set! last-resize-ms now)
                      (set! resize-due-ms #f)
                      (ts-dirty?-set! ts #t))))
                ;; Tick async streams, shell tool, spinner, catalog refreshes, OAuth & timers
                (unless (or (ts-quit? ts) (positive? (tty-exit-signal)))
                  (tui-tick-async! ts)
                  (tui-away-tick! ts)
                  (when (and (ts-dirty? ts) (not (ts-away ts)))
                    ;; Re-check size right before painting so we never draw a superseded drag width.
                    (when (and (sigwinch-drain!) (zero? (tty-exit-signal)))
                      (let ((nsz (tty-size)))
                        (ts-cols-set! ts (car nsz))
                        (ts-rows-set! ts (cdr nsz))
                        (set! last-resize-ms (now-ms))
                        (set! resize-due-ms #f)))
                    (tui-render-frame! ts)))
                (loop)))))
        (leave!)
        ;; A job outlives the session that started it. Say so, once, where it will be read.
        (let* ((session (tui-jobs-session ts))
               (n (if session (handle-exceptions _ 0 (car (jobs-status session 'leave))) 0)))
          (when (> n 0)
            (fprintf (current-error-port) "collar: ~A still running (collar jobs -a)\n"
                     (if (= n 1) "1 job" (string-append (number->string n) " jobs")))))
        (if (positive? (tty-exit-signal)) (+ 128 (tty-exit-signal)) 0)))))
