;;;; vt.scm — Terminal sequences, clipboard, inline images, links, adaptive footer, and VT/CSI/SGR parser.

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
    (when (and (not (eq? state (ts-progress-state ts)))
               (or (not (ts-session ts)) (ss-interactive? (ts-session ts))))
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
            (if (handle-exceptions _ #f (and (regular-file? cand) (file-executable? cand)))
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
;; ((key . #(state id png dims box job sent-box)) ...). png gives the bytes; #f once they are sent.
;; key: the file, or "" for a drawing.
(define *shown-images* '())
(define *image-next-id* 1)
(define *images-version* 0)     ; changes when an image draws differently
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
         (label (theme-fg 'accent (truncate-to-width (terminal-label target)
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

;; A new entry for the file: ready when it is a PNG, a converter at work when it is an SVG,
;; else failed. A long session can name many images, so only the start of a PNG is read here.
(define (image-entry-new! key path size)
  (let* ((svg? (string-ci=? (or (pathname-extension path) "") "svg"))
         (head (and (not svg?) (<= size *image-max-file-bytes*) (file-head path 24)))
         (dims (and head (png-bytes? head) (image-dimensions head)))
         (argv (and svg?
                    (cond ((find-in-path "rsvg-convert") => (lambda (b) (list b path)))
                          ((find-in-path "resvg") => (lambda (b) (list b "-c" path)))
                          (else #f))))
         (p (and argv (proc-spawn argv '() #f #f))))
    (image-entry-add! key
                      (cond (p 'converting) (dims 'ready) (else 'failed))
                      (lambda () (handle-exceptions _ #f (read-file-string path)))
                      dims
                      (and p (make-catalog-job "image" 'image (vector-ref p 0) (vector-ref p 1)
                                               #f '() (+ (now-ms) 10000) #f)))))

(define (image-entry-add! key state png dims job)
  (let ((e (vector state *image-next-id* png dims #f job #f)))
    (set! *image-next-id* (+ *image-next-id* 1))
    (set! *shown-images* (cons (cons key e) *shown-images*))
    e))

;; Other bytes for an image: the terminal gets them under the same number.
(define (image-entry-replace! e png dims)
  (vector-set! e 2 (lambda () png))
  (vector-set! e 3 dims)
  (vector-set! e 6 #f))

;; The rows of cells that show an image that is ready.
(define (image-entry-rows e inner)
  (let* ((dims (vector-ref e 3))
         (cell (or (tty-cell-pixels) '(10 . 20)))
         (box (image-box (car dims) (cdr dims) (car cell) (cdr cell) inner
                         (min *image-max-rows* (max 4 (- (cdr (tty-size)) 8))))))
    (vector-set! e 4 box)
    (image-placeholder-rows (vector-ref e 1) (car box) (cdr box))))

;; The cells that show an image within a line of text, one row high, or #f if it is too wide.
(define (image-entry-line e)
  (let* ((dims (vector-ref e 3))
         (cell (or (tty-cell-pixels) '(10 . 20)))
         (cols (inexact->exact (ceiling (/ (* (car dims) (min 1 (/ (cdr cell) (cdr dims)))) (car cell))))))
    (and (<= cols 40)
         (begin
           (vector-set! e 4 (cons cols 1))
           (car (image-placeholder-rows (vector-ref e 1) cols 1))))))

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
             (append (map (lambda (r) (string-append CC-SKIP r)) (image-entry-rows e inner)) (caption #f))))))))

;; What the terminal needs before it draws `screen`, a vector of rows: each image there that
;; it does not have, and the box of each that has none or another one.
(define (images-to-send screen)
  (define (shown? e)
    (let ((start (image-row-start (vector-ref e 1))))
      (let loop ((r (- (vector-length screen) 1)))
        (and (>= r 0) (or (str-contains? (vector-ref screen r) start) (loop (- r 1)))))))
  (append-map
   (lambda (kv)
     (let* ((e (cdr kv)) (id (vector-ref e 1)) (png (vector-ref e 2)) (box (vector-ref e 4)))
       (if (and box (or png (not (equal? box (vector-ref e 6)))) (shown? e))
           (let ((bytes (and png (png))))
             (vector-set! e 2 #f)
             (vector-set! e 6 box)
             (append (if bytes (list (kitty-image-transmit id bytes)) '())
                     (list (kitty-image-place id (car box) (cdr box)))))
           '())))
   *shown-images*))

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
                (begin (vector-set! e 0 'ready) (vector-set! e 2 (lambda () out)) (vector-set! e 3 (image-dimensions out)))
                (vector-set! e 0 'failed)))
          (loop (cdr es) (or changed? (and out #t)))))))

(define (images-pending?)
  (any (lambda (kv) (vector-ref (cdr kv) 5)) *shown-images*))

;; Entering the screen again: the terminal may have dropped the images, so they are
;; sent again.
(define (images-forget!)
  (for-each (lambda (kv) (catalog-job-abort! (vector-ref (cdr kv) 5))) *shown-images*)
  (set! *shown-images* '())
  (drawings-forget!)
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

;; 4s, 1m 15s, 2h: every unit that is not zero, or 0s.
(define (fmt-duration secs)
  (let loop ((rem (max 0 secs)) (units '(("d" . 86400) ("h" . 3600) ("m" . 60) ("s" . 1))) (acc '()))
    (if (null? units)
        (str-join (reverse acc) " ")
        (let* ((size (cdar units)) (amount (quotient rem size)))
          (loop (remainder rem size) (cdr units)
                (if (or (> amount 0) (and (= size 1) (null? acc)))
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
                     ((114 82) 'ctrl-r)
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
                ((= b0 18) (ts-in-buf-set! ts (substring buf 1)) (tui-handle-key! ts 'ctrl-r) (loop))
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

