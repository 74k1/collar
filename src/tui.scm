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

(define (fmt-compact-count n)
  (cond
    ((< n 1000) (number->string n))
    ((< n 10000) (string-append (fmt-fixed (/ n 1000.0) 1) "k"))
    ((< n 1000000) (string-append (number->string (quotient n 1000)) "k"))
    ((< n 10000000) (string-append (fmt-fixed (/ n 1000000.0) 1) "M"))
    (else (string-append (number->string (quotient n 1000000)) "M"))))

(define (shorten-home dir)
  (let ((home (or (get-environment-variable "HOME") "")))
    (cond
      ((and (> (string-length home) 0) (string=? dir home)) "~")
      ((and (> (string-length home) 0) (str-prefix? (string-append home "/") dir))
       (string-append "~" (substring dir (string-length home))))
      (else dir))))

(define (format-footer-line left-segs right-str sep width)
  (let* ((rw (visible-width right-str))
         (kept (let loop ((ks left-segs))
                 (let ((lw (visible-width (str-join ks sep))))
                   (if (and (> (length ks) 2) (> (+ lw 2 rw) width))
                       (loop (drop-right ks 1))
                       ks))))
         (ljoined (str-join kept sep))
         (overflow (- (+ (visible-width ljoined) 2 rw) width))
         (kept2 (if (and (> overflow 0) (pair? kept))
                    (let ((s0 (truncate-to-width (car kept) (max 0 (- (visible-width (car kept)) overflow)) "…")))
                      (if (= (visible-width s0) 0) (cdr kept) (cons s0 (cdr kept))))
                    kept))
         (lstr (str-join kept2 sep))
         (gap (make-string (max 2 (- width (visible-width lstr) rw)) #\space)))
    (truncate-to-width (string-append lstr gap right-str) width "")))

;;; ---------------------------------------------------------------------------
;;; Transcript display items & tool rendering (../pi-agent/extensions/tui)
;;; ---------------------------------------------------------------------------

;; Item forms:
;;   (vector 'user text generated?)
;;   (vector 'assistant text thinking thinking-label)
;;   (vector 'tool call-id shell-name command timeout-s status output-text is-error?)
;;     status: 'pending | 'success | 'error
;;   (vector 'notice text is-error?)

(define (one-line-summary s max-w)
  (let* ((collapsed (str-trim (str-replace-all (str-replace-all (str-replace-all s "\r\n" " ") "\n" " ") "\t" " ")))
         (clean (let loop ((cur collapsed))
                  (let ((next (str-replace-all cur "  " " ")))
                    (if (string=? next cur) cur (loop next))))))
    (head-truncate-to-width clean max-w)))

(define (capitalize-first s)
  (if (= (string-length s) 0)
      s
      (string-append (string (char-upcase (string-ref s 0))) (substring s 1))))

(define (render-expanded-tool-io command timeout-s output-text is-error? streaming? width)
  (let* ((dim (lambda (s) (theme-fg 'dim s)))
         (rail (dim " │ "))
         (inner-w (max 8 (- width 5)))
         (body-color (if is-error? 'error 'tool-out))
         (max-out 40)
         (in-lines
          (let* ((cmd-ls (str-split-lines (str-replace-all command "\t" "   ")))
                 (first-l (if (= (length cmd-ls) 1)
                              (list (string-append (dim "command: ") (theme-fg 'muted (car cmd-ls))))
                              (cons (dim "command:")
                                    (map (lambda (l) (theme-fg 'muted (string-append "  " l))) cmd-ls))))
                 (to-l (if (and timeout-s (not (= timeout-s 120)))
                           (list (string-append (dim "timeout_s: ") (theme-fg 'muted (number->string timeout-s))))
                           '())))
            (append-map (lambda (l) (wrap-text-with-ansi l inner-w)) (append first-l to-l))))
         (raw-out (str-trim-right (str-replace-all output-text "\t" "   ")))
         (out-wrapped
          (if (string=? (str-trim raw-out) "")
              (list (dim (if streaming? "Pending…" "Done")))
              (append-map (lambda (l) (wrap-text-with-ansi (theme-fg body-color l) inner-w))
                          (str-split-lines raw-out))))
         (tot-out (length out-wrapped))
         (out-rows
          (if (<= tot-out max-out)
              out-wrapped
              (if streaming?
                  (cons (dim (string-append "… " (number->string (- tot-out max-out)) " earlier lines"))
                        (drop out-wrapped (- tot-out max-out)))
                  (append (take out-wrapped max-out)
                          (list (dim (string-append "… +" (number->string (- tot-out max-out)) " more lines"))))))))
    (append
     (list (string-append (dim " ├ ") (theme-fg 'accent (theme-bold "Input"))))
     (map (lambda (l) (string-append rail l)) in-lines)
     (list (dim " │"))
     (list (string-append (dim " └ ") (theme-fg 'accent (theme-bold "Output"))))
     (map (lambda (l) (string-append "   " l)) out-rows))))

(define (render-single-tool-item item expanded? width)
  (let* ((sh (capitalize-first (vector-ref item 2)))
         (cmd (vector-ref item 3))
         (to (vector-ref item 4))
         (st (vector-ref item 5))
         (out (vector-ref item 6))
         (err? (vector-ref item 7))
         (icon-ch (case st ((success) "✓") ((error) "✗") (else "·")))
         (icon-col (if (or err? (eq? st 'error)) 'error 'accent))
         (icon (theme-fg icon-col icon-ch)))
    (if expanded?
        (let* ((head (string-append " " icon " " (theme-fg 'tool-title (string-append sh " " (one-line-summary cmd (max 16 (- width 8)))))))
               (body (render-expanded-tool-io cmd to out err? (eq? st 'pending) (max 10 (- width 2)))))
          (cons ""
                (append (list (padded-bg-row 'user-bg head width))
                        (map (lambda (l) (padded-bg-row 'user-bg l width)) body))))
        (let* ((head (truncate-to-width
                      (string-append " " icon " "
                                     (theme-fg 'tool-title (string-append sh " " (one-line-summary cmd (max 12 (- width 8))))))
                      width "…"))
               (sub-txt
                (cond
                  ((eq? st 'pending) "Pending…")
                  (err? (let ((ol (one-line-summary out (max 12 (- width 8)))))
                          (if (> (string-length ol) 0) ol "Failed")))
                  (else
                   (let* ((trimmed (str-trim-right out))
                          (nl (if (= (string-length trimmed) 0) 0 (length (str-split-lines trimmed)))))
                     (cond
                       ((= nl 0) "Done")
                       ((= nl 1) "1 line returned")
                       (else (string-append (number->string nl) " lines returned")))))))
               (sub-col (if err? 'error 'muted))
               (sub (theme-fg sub-col (truncate-to-width (string-append "   ↳ " sub-txt) width "…"))))
          (list "" head sub)))))

;; Group consecutive tool rows when collapsed (matching tool-grouping.ts).
(define (render-tool-group items expanded? width)
  (if (= (length items) 1)
      (render-single-tool-item (car items) expanded? width)
      (let* ((pending (length (filter (lambda (x) (eq? (vector-ref x 5) 'pending)) items)))
             (failed  (length (filter (lambda (x) (or (eq? (vector-ref x 5) 'error) (vector-ref x 7))) items)))
             (done    (- (length items) pending failed))
             (overall (cond ((> failed 0) 'error) ((> pending 0) 'pending) (else 'success)))
             (ov-icon (case overall ((error) "✗") ((pending) "·") (else "✓")))
             (ov-col  (if (eq? overall 'error) 'error 'accent))
             (sh      (capitalize-first (vector-ref (car items) 2)))
             (parts
              (filter-map
               (lambda (p) (and (> (car p) 0)
                                (string-append (theme-fg (caddr p) (number->string (car p))) " " (cadr p))))
               `((,pending "running" accent) (,done "done" accent) (,failed "failed" error))))
             (head (truncate-to-width
                    (string-append " " (theme-fg ov-col ov-icon) " "
                                   (theme-fg 'tool-title sh) ": "
                                   (str-join parts (theme-fg 'dim " • ")))
                    width "…"))
             (total (length items)))
        (if expanded?
            (cons ""
                  (cons head
                        (append-map (lambda (it) (cdr (render-single-tool-item it #t width))) items)))
            (let loop ((xs items) (idx 0) (acc (list head "")))
              (if (null? xs)
                  (reverse acc)
                  (let* ((it (car xs))
                         (st (vector-ref it 5))
                         (err? (vector-ref it 7))
                         (branch (if (= idx (- total 1)) "└" "├"))
                         (ic (case st ((success) "✓") ((error) "✗") (else "·")))
                         (col (if (or err? (eq? st 'error)) 'error 'accent))
                         (cmd (one-line-summary (vector-ref it 3) (max 12 (- width 14))))
                         (row (truncate-to-width
                               (string-append " " (theme-fg 'dim branch) " " (theme-fg col ic) " "
                                              (theme-fg 'tool-title (string-append sh " " cmd)))
                               width "…")))
                    (loop (cdr xs) (+ idx 1) (cons row acc)))))))))

(define (render-user-item text generated? width)
  (let* ((rail-col (if generated? 'dim 'accent))
         (prefix (string-append " " (theme-fg rail-col "┃") " "))
         (inner (max 4 (- width 3)))
         (body (render-markdown text inner 0)))
    (cons "" (map (lambda (l) (string-append prefix l)) body))))

(define (render-notice-item text is-error? width)
  (let* ((rail-col (if is-error? 'error 'dim))
         (prefix (string-append " " (theme-fg rail-col "┃") " "))
         (inner (max 4 (- width 3)))
         (body (render-markdown text inner 0)))
    (cons "" (map (lambda (l) (string-append prefix l)) body))))

(define (render-assistant-item text thinking thinking-label thinking-expanded? width)
  (let* ((trimmed-th (if (string? thinking) (str-trim thinking) ""))
         (t-lines
          (if (= (string-length trimmed-th) 0)
              '()
              (let ((raw-lines (str-split-lines trimmed-th)))
                (if thinking-expanded?
                    (let* ((inner-w (max 8 (- width 4)))
                           (wrapped (append-map (lambda (l)
                                                  (if (= (string-length (str-trim l)) 0)
                                                      (list "")
                                                      (wrap-text-with-ansi l inner-w)))
                                                raw-lines)))
                      (cons (string-append " " (theme-fg 'dim "· Thinking"))
                            (map (lambda (l)
                                   (string-append "   " (theme-fg 'thinking (theme-italic l))))
                                 wrapped)))
                    (let ((n (length raw-lines)))
                      (list (string-append
                             " "
                             (theme-fg 'dim
                                       (string-append "· Thinking ("
                                                      (number->string n)
                                                      (if (= n 1) " line" " lines")
                                                      " · Ctrl+T)")))))))))
         (m-lines (if (> (string-length text) 0)
                      (render-markdown text width 1)
                      '())))
    (if (and (null? t-lines) (null? m-lines))
        '()
        (cons "" (append t-lines (if (and (pair? t-lines) (pair? m-lines)) (list "") '()) m-lines)))))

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
                    catalog-jobs status-text status-color)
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
  (status-color    mp-status-color    mp-status-color-set!))

(define (mp-same-model? m prov id)
  (and m (string? prov) (string? id)
       (string=? (me-provider m) prov)
       (string=? (me-id m) id)))

(define (mp-sort-models models cur-prov cur-model saved-prov saved-model)
  (let ((rank (lambda (m)
                (cond ((mp-same-model? m cur-prov cur-model) 0)
                      ((mp-same-model? m saved-prov saved-model) 1)
                      (else 2)))))
    (sort models
          (lambda (a b)
            (let ((ra (rank a)) (rb (rank b)))
              (if (not (= ra rb))
                  (< ra rb)
                  (if (not (string=? (me-provider a) (me-provider b)))
                      (string<? (me-provider a) (me-provider b))
                      (string<? (me-id a) (me-id b)))))))))

(define (mp-refilter! mp #!optional (preferred #f))
  (let* ((q (str-trim (mp-query mp)))
         (all (mp-all mp))
         (sp (mp-saved-prov mp))
         (sm (mp-saved-model mp))
         (filtered
          (if (= (string-length q) 0)
              all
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
         (max-vis (max 1 (min 10 (- max-height 12))))
         (shown (mp-shown mp))
         (cnt (length shown))
         (idx (if (= cnt 0) 0 (max 0 (min (mp-index mp) (- cnt 1)))))
         (start (max 0 (min (- idx (quotient max-vis 2)) (max 0 (- cnt max-vis)))))
         (end (min cnt (+ start max-vis)))
         (vis (take (drop shown start) (max 0 (- end start))))
         (id-w (min (max 12 (if (null? vis) 12 (apply max (map (lambda (m) (visible-width (me-id m))) vis))))
                    (max 10 (quotient inner 2))))
         (q (mp-query mp))
         (qline (string-append " " (acc "┃ ")
                               (if (= (string-length q) 0)
                                   (string-append "\x1b[7m \x1b[27m" (dim "Search…"))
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
                           (ptr (if sel? (acc "› ") "  "))
                           (mk (if cur? (acc "✓ ") "  "))
                           (id (truncate-to-width (me-id m) id-w "…"))
                           (pad (make-string (max 0 (- id-w (visible-width id))) #\space))
                           (details (str-join
                                     (append (list (me-provider m))
                                             (if (and (me-name m) (not (string=? (me-name m) (me-id m))))
                                                 (list (me-name m)) '())
                                             (if def? (list "default") '()))
                                     " · ")))
                      (loop (cdr ms) (+ i 1)
                            (cons (truncate-to-width
                                   (string-append " " ptr mk (if sel? (acc id) id) pad "   " (dim details))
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
         (help "↑↓ move · ←→ thinking · Enter select · Ctrl+S save as default · Esc back"))
    (append
     (list "" (string-append " " (dim "Models")) "" qline "")
     (if (> start 0) (list (string-append "     " (dim (string-append "↑ " (number->string start) " more")))) '())
     rows
     (if (< end cnt) (list (string-append "     " (dim (string-append "↓ " (number->string (- cnt end)) " more")))) '())
     (list "")
     slider-rows
     status-row
     (list "" (truncate-to-width (string-append " " (dim help)) width "…")))))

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
                              " choose · Enter select · Ctrl+S save as default · Esc back")))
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

;; Render queued steering & follow-up messages as dim ┃ rail rows above editor
;; (matching ../pi-agent/extensions/rail/index.ts).
(define (render-queued-rail-rows steer-q followup-q width max-rows)
  (let ((entries (append (map (lambda (s) (cons 'steer s)) steer-q)
                         (map (lambda (s) (cons 'followup (string-append "Follow-up: " s))) followup-q))))
    (if (null? entries)
        '()
        (let* ((inner (max 4 (- width 4)))
               (n (length entries))
               (per-limit (max 1 (min 6 (quotient (max 3 max-rows) n))))
               (dim (lambda (s) (theme-fg 'dim s))))
          (append
           (append-map
            (lambda (e)
              (let* ((raw-lines (str-split-lines (cdr e)))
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
                (map (lambda (l)
                       (truncate-to-width (dim (string-append " ┃ " l)) width ""))
                     clipped)))
            entries)
           (list ""))))))

;; Render rail editor rows + cursor screen offset.
;; Returns (values rendered-lines-list cursor-row-in-editor cursor-col-in-editor).
(define (editor-render ed width busy? show-hw-cursor? #!optional (thinking "off") (login-active? #f))
  (let* ((rail-col (cond
                     (busy? 'dim)
                     ((and (string? thinking) (not (string=? thinking "off")))
                      (thinking-level-slot thinking))
                     (else 'accent)))
         (prefix (string-append " " (theme-fg rail-col "┃") " "))
         (inner (max 4 (- width 3)))
         (text (ed-text ed))
         (cur (ed-cursor ed))
         (placeholder (cond
                        (login-active? "Waiting for OAuth callback… (or paste callback URL / key, Esc to cancel)")
                        (busy? "Steer (Enter) · Follow-up (Alt+Enter) · Cancel (Esc)")
                        (else "Ask anything… (/help, /models, /thinking, Ctrl+L)")))
         (max-vis 6))
    (if (= (string-length text) 0)
        (let* ((ph (truncate-to-width placeholder (max 1 (- inner 1)) "…"))
               (cursor-ch (if show-hw-cursor? " " "\x1b[7m \x1b[27m"))
               (line (string-append prefix cursor-ch (theme-fg 'dim ph))))
          (values (list line "") 0 3))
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
                               (list (string-append "   " (theme-fg 'dim (string-append "↑ " (number->string st2) " more"))))
                               '()))
                 (bot-rem (- tot (+ st2 (length vis))))
                 (bot-more (if (> bot-rem 0)
                               (list (string-append "   " (theme-fg 'dim (string-append "↓ " (number->string bot-rem) " more"))))
                               '())))
            (ed-scroll-top-set! ed st2)
            (values (append top-more
                            (map (lambda (r) (string-append prefix r)) vis)
                            bot-more
                            (list ""))
                    (+ (length top-more) (- cur-row st2))
                    (+ 3 cur-col)))))))

;;; ---------------------------------------------------------------------------
;;; Main TUI state record
;;; ---------------------------------------------------------------------------

(define-record-type tui-state
  (make-tui-state cfg cols rows branch
                  items tools-expanded? thinking-expanded?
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
                  reverted-once? sched-until-ms sched-prompt
                  ;; Spinner state
                  sp-name sp-interval sp-frames sp-frame-idx sp-next-ms sp-label turn-start-ms
                  ;; Input decoder state
                  in-buf paste-mode? paste-buf esc-pending-ms
                  ;; Render cache
                  prev-screen prev-cols prev-rows dirty? quit?)
  tui-state?
  (cfg                ts-cfg)
  (cols               ts-cols               ts-cols-set!)
  (rows               ts-rows               ts-rows-set!)
  (branch             ts-branch             ts-branch-set!)
  (items              ts-items              ts-items-set!)
  (tools-expanded?    ts-tools-expanded?    ts-tools-expanded?-set!)
  (thinking-expanded? ts-thinking-expanded? ts-thinking-expanded?-set!)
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
  (phase              ts-phase              ts-phase-set!) ;; 'idle | 'streaming | 'tool | 'scheduled
  (stream             ts-stream             ts-stream-set!)
  (pending-tcs        ts-pending-tcs        ts-pending-tcs-set!)
  (tool-job           ts-tool-job           ts-tool-job-set!)
  (tool-results       ts-tool-results       ts-tool-results-set!)
  (tool-edit-note     ts-tool-edit-note     ts-tool-edit-note-set!)
  (reverted-once?     ts-reverted-once?     ts-reverted-once?-set!)
  (sched-until-ms     ts-sched-until-ms     ts-sched-until-ms-set!)
  (sched-prompt       ts-sched-prompt       ts-sched-prompt-set!)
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
  (quit?              ts-quit?              ts-quit?-set!))

(define (tui-flash! ts msg #!optional (dur-ms 1600))
  (ts-flash-msg-set! ts msg)
  (ts-flash-until-ms-set! ts (+ (now-ms) dur-ms))
  (ts-dirty?-set! ts #t))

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

(define (tui-ensure-session! ts)
  (or (ts-session ts)
      (let ((ss (session-create! (ts-cfg ts) #t)))
        (ts-session-set! ts ss)
        ss)))

(define (tui-any-panel-open? ts)
  (or (ts-picker ts) (ts-model-panel ts) (ts-thinking-panel ts)))

(define (tui-close-panels! ts)
  (when (ts-model-panel ts)
    (mp-dispose! (ts-model-panel ts))
    (ts-model-panel-set! ts #f))
  (ts-thinking-panel-set! ts #f)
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

(define (tui-start-llm-turn! ts)
  (let ((ss (tui-ensure-session! ts)))
    ;; Refresh Codex OAuth token lazily if expired before sending
    (when (eq? (ss-proto ss) 'codex)
      (session-refresh-endpoint! ss (ts-cfg ts)))
    (tui-rotate-spinner! ts)
    (ts-turn-start-ms-set! ts (now-ms))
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
                              (vector-set! asst 1 (string-append (vector-ref asst 1) d))
                              (ts-dirty?-set! ts #t))
                   on-thinking: (lambda (d)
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
                (tui-append-item! ts (vector 'user msg #f))
                (session-append-user! ss msg))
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
                            (t-item (vector 'tool cid (ss-shell-name ss) cmd to 'error "[skipped due to user steering]" #t)))
                       (tui-append-item! ts t-item)
                       (ts-tool-results-set! ts (cons (cons cid "[skipped due to user steering]")
                                                      (ts-tool-results ts)))))
                   tcs)
         (ts-pending-tcs-set! ts '()))
       (let ((edit-st (session-check-transcript-edit! ss)))
         (when (eq? edit-st 'adopted)
           (tui-flash! ts "transcript.json updated by agent" 1500))
         (when (string? edit-st)
           (tui-append-item! ts (vector 'notice edit-st #t)))
         (when (pair? (ts-tool-results ts))
           (session-append-tool-results! ss (reverse (ts-tool-results ts))
                                         (and (string? edit-st) edit-st)
                                         (eq? edit-st 'adopted))
           (ts-tool-results-set! ts '())))
       (ts-reverted-once?-set! ts #f)
       (tui-deliver-steering! ts))
      ((null? tcs)
       ;; All tool calls in turn finished: check transcript edit & dispatch next LLM turn
       (let ((edit-st (session-check-transcript-edit! ss)))
         (when (eq? edit-st 'adopted)
           (tui-flash! ts "transcript.json updated by agent" 1500))
         (when (string? edit-st)
           (tui-append-item! ts (vector 'notice edit-st #t)))
         (session-append-tool-results! ss (reverse (ts-tool-results ts))
                                       (and (string? edit-st) edit-st)
                                       (eq? edit-st 'adopted))
         (ts-tool-results-set! ts '())
         (ts-reverted-once?-set! ts #f)
         (tui-start-llm-turn! ts)))
      (else
       (let* ((tc (car tcs))
              (cid (vector-ref tc 0))
              (args (vector-ref tc 2))
              (cmd (or (json-alist-ref args "command" #f) ""))
              (to (json-alist-ref args "timeout_s" (cfg-default-timeout-s (ts-cfg ts))))
              (sh (ss-shell-name ss))
              (t-item (vector 'tool cid sh cmd to 'pending "" #f)))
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
      (vector-set! it 6 (string-append (shell-job-output-string sj) "\n[cancelled]"))
      (vector-set! it 7 #t))
    (ts-tool-job-set! ts #f))
  (when (ts-login-session ts)
    (login-abort! (ts-login-session ts))
    (ts-login-session-set! ts #f))
  (ts-pending-tcs-set! ts '())
  (ts-tool-results-set! ts '())
  (ts-sched-until-ms-set! ts #f)
  (ts-sched-prompt-set! ts #f)
  (ts-phase-set! ts 'idle)
  (when (tui-has-queued? ts)
    (tui-dequeue-to-editor! ts))
  (tui-flash! ts "Cancelled" 1400))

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
                      (string-append "Default: " prov "/" id lvl-str)
                      (string-append "Model: " id lvl-str))
                  2000))))

(define (tui-apply-thinking! ts level save?)
  (let ((cfg (ts-cfg ts)))
    (cfg-thinking-set! cfg level)
    (when (ts-session ts)
      (ss-thinking-set! (ts-session ts) level))
    (when save?
      (handle-exceptions _ #f (save-user-defaults! #f #f level)))
    (tui-flash! ts (if save?
                       (string-append "Default thinking · " level)
                       (string-append "Thinking · " level))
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
         (sorted (mp-sort-models raw-models cur-prov cur-model saved-prov saved-model))
         (jobs (handle-exceptions _ '() (catalog-start-refreshes! cfg)))
         (mp (make-model-panel sorted sorted 0 (or initial-query "")
                               cur-prov cur-model saved-prov saved-model saved-th
                               (or (cfg-thinking cfg) "off") #f
                               jobs
                               (if (pair? jobs) "Refreshing model catalogs…" #f)
                               'dim)))
    (mp-refilter! mp (make-model-entry cur-prov cur-model))
    (ts-model-panel-set! ts mp)
    (ts-dirty?-set! ts #t)))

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
                                             (string-append "Logged in to `claude-code` (" (or who "claude.ai") "). Open `/models` (`Ctrl+L`) to select a Claude model.")
                                             #f))
                (tui-flash! ts "Logged in · claude-code"))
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
                                                       (string-append "Logged in to `claude-code` (" (or who2 "claude.ai") "). Open `/models` (`Ctrl+L`) to select a Claude model.")
                                                       #f))
                          (tui-flash! ts "Logged in · claude-code"))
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
         (tui-flash! ts (string-append "Waiting for " prov " login…") 2500))))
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
        (tui-append-item! ts (vector 'notice "No logged-in providers in `~/.local/state/scsh/auth.sexp`." #f))
        (let ((choices (map (lambda (p) (vector p p "remove stored credentials" #f)) logged)))
          (ts-picker-set!
           ts
           (picker-open "logout provider" choices #f
                        (lambda (val)
                          (ts-picker-set! ts #f)
                          (when val
                            (auth-delete! val)
                            (tui-flash! ts (string-append "Logged out · " val)))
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
                 "**scsh commands**\n"
                 "- `/models [filter]` (`Ctrl+L`) — model & thinking picker (`Enter` session, `Ctrl+S` save default)\n"
                 "- `/thinking [level]` (`Alt+T` cycle) — adjust reasoning effort (`off`..`max`)\n"
                 "- `/login [openrouter|claude-code|codex]` — authenticate provider credentials (`0600`)\n"
                 "- `/logout [provider]` — remove stored login credentials\n"
                 "- `/spinner` — pick from all " (number->string (spinner-count)) " spinners (live preview)\n"
                 "- `/label [text]` — pick or set thinking label\n"
                 "- `/shell <name>` — swap the singular shell tool (e.g. `bash`, `nu`, `zsh`)\n"
                 "- `/kb` — inspect symbolic KB facts, rules & conflicts\n"
                 "- `/plan` — show durable workspace plan\n"
                 "- `/goal [clear|status]` — inspect or clear active autonomous goal\n"
                 "- `/transcript` — show editable `transcript.json` path & meter\n"
                 "- `/clear` — start a fresh session\n"
                 "- `/quit` — exit cleanly\n\n"
                 "Keys: `Ctrl+L` models · `Ctrl+T` thinking collapse · `Ctrl+O` tool collapse · `Alt+T` cycle thinking · while working: `Enter` steer, `Alt+Enter` follow-up, `Up`/`Alt+Up` dequeue · mouse drag auto-copies cleanly.")
                #f)))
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
             (tui-flash! ts (string-append "Logged out · " arg)))))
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
      ((string=? cmd "/shell")
       (if (= (string-length arg) 0)
           (tui-append-item! ts (vector 'notice (string-append "Active single tool: `" (cfg-shell (ts-cfg ts)) "`") #f))
           (begin
             (cfg-shell-set! (ts-cfg ts) arg)
             (when (ts-session ts) (ss-shell-name-set! (ts-session ts) arg))
             (tui-flash! ts (string-append "shell tool → " arg)))))
      ((string=? cmd "/kb")
       (let ((out (with-output-to-string (lambda () (kb-main (if (= (string-length arg) 0) '("dump") (string-split arg)))))))
         (tui-append-item! ts (vector 'notice (string-append "```text\n" (str-trim-right out) "\n```") #f))))
      ((string=? cmd "/plan")
       (let ((out (with-output-to-string (lambda () (plan-main (if (= (string-length arg) 0) '("show") (string-split arg)))))))
         (tui-append-item! ts (vector 'notice (string-append "```text\n" (str-trim-right out) "\n```") #f))))
      ((string=? cmd "/goal")
       (let ((out (with-output-to-string (lambda () (goal-main (if (= (string-length arg) 0) '("status") (string-split arg)))))))
         (tui-append-item! ts (vector 'notice (string-append "```text\n" (str-trim-right out) "\n```") #f))))
      ((string=? cmd "/transcript")
       (let ((ss (ts-session ts)))
         (if (not ss)
             (tui-append-item! ts (vector 'notice "No active session yet (created lazily on first prompt)." #f))
             (tui-append-item! ts (vector 'notice
                                          (string-append "`" (ss-transcript-path ss) "`\n" (session-meter-line ss))
                                          #f)))))
      ((string=? cmd "/clear")
       (ts-steer-queue-set! ts '())
       (ts-followup-queue-set! ts '())
       (tui-cancel-active! ts)
       (ts-session-set! ts #f)
       (ts-items-set! ts '())
       (tui-clear-selection! ts)
       (ts-scroll-top-set! ts 0)
       (ts-follow-end?-set! ts #t)
       (tui-flash! ts "Cleared"))
      (else
       (tui-append-item! ts (vector 'notice (string-append "Unknown command: `" cmd "` (try `/help`)") #t))))))

(define (tui-submit-input! ts #!optional (queue-mode 'steer))
  (let* ((ed (ts-editor ts))
         (text (str-trim (ed-text ed))))
    (when (> (string-length text) 0)
      (ed-history-set! ed (cons text (take (ed-history ed) (min 99 (length (ed-history ed))))))
      (ed-hist-idx-set! ed -1)
      (ed-text-set! ed "")
      (ed-cursor-set! ed 0)
      (ed-scroll-top-set! ed 0)
      (ts-follow-end?-set! ts #t)
      (tui-clear-selection! ts)
      (cond
        ((str-prefix? "/" text)
         (tui-handle-slash! ts text))
        ((ts-login-session ts)
         (let* ((ls (ts-login-session ts))
                (res (login-submit-manual! ls text)))
           (ts-login-session-set! ts #f)
           (tui-append-item! ts (vector 'notice (cdr res) (eq? (car res) 'error)))
           (when (eq? (car res) 'ok)
             (tui-flash! ts (string-append "Logged in · " (ls-provider ls)) 2200))))
        ((not (eq? (ts-phase ts) 'idle))
         (if (eq? queue-mode 'followup)
             (begin
               (ts-followup-queue-set! ts (append (ts-followup-queue ts) (list text)))
               (tui-flash! ts "Queued follow-up" 1200))
             (begin
               (ts-steer-queue-set! ts (append (ts-steer-queue ts) (list text)))
               (tui-flash! ts "Queued steering" 1200)))
         (ts-dirty?-set! ts #t))
        (else
         (let ((ss (tui-ensure-session! ts)))
           (tui-append-item! ts (vector 'user text #f))
           (session-append-user! ss text)
           (tui-start-llm-turn! ts)))))))

;;; ---------------------------------------------------------------------------
;;; Frame layout & diffed synchronized rendering
;;; ---------------------------------------------------------------------------

(define (tui-build-transcript-lines ts width)
  (let* ((hdr (render-startup-header (cfg-name (ts-cfg ts)) width))
         (tools-exp? (ts-tools-expanded? ts))
         (think-exp? (ts-thinking-expanded? ts))
         (body
          (let loop ((xs (ts-items ts)) (acc '()))
            (if (null? xs)
                acc
                (let ((it (car xs)))
                  (case (vector-ref it 0)
                    ((user)
                     (loop (cdr xs) (append acc (render-user-item (vector-ref it 1) (vector-ref it 2) width))))
                    ((notice)
                     (loop (cdr xs) (append acc (render-notice-item (vector-ref it 1) (vector-ref it 2) width))))
                    ((assistant)
                     (loop (cdr xs)
                           (append acc (render-assistant-item (vector-ref it 1) (vector-ref it 2)
                                                              (vector-ref it 3) think-exp? width))))
                    ((tool)
                     ;; Group consecutive tool calls
                     (let gather ((ys (cdr xs)) (grp (list it)))
                       (if (and (pair? ys) (eq? (vector-ref (car ys) 0) 'tool))
                           (gather (cdr ys) (cons (car ys) grp))
                           (loop ys (append acc (render-tool-group (reverse grp) tools-exp? width))))))
                    (else (loop (cdr xs) acc)))))))
         (working
          (cond
            ((or (eq? (ts-phase ts) 'streaming) (eq? (ts-phase ts) 'tool))
             (let* ((frames (ts-sp-frames ts))
                    (fr (if (and (vector? frames) (> (vector-length frames) 0))
                            (vector-ref frames (modulo (ts-sp-frame-idx ts) (vector-length frames)))
                            "⠋"))
                    (elapsed (/ (max 0 (- (now-ms) (ts-turn-start-ms ts))) 1000.0))
                    (lbl (or (ts-sp-label ts) "Thinking...")))
               (list ""
                     (truncate-to-width
                      (string-append " " (theme-fg 'accent fr) " "
                                     (theme-fg 'muted lbl)
                                     (theme-fg 'dim (string-append " · " (fmt-fixed elapsed 1) "s")))
                      width "…"))))
            ((eq? (ts-phase ts) 'scheduled)
             (let ((rem (max 0 (quotient (- (or (ts-sched-until-ms ts) (now-ms)) (now-ms)) 1000))))
               (list ""
                     (string-append " " (theme-fg 'accent "◷") " "
                                    (theme-fg 'muted (string-append "Next goal check in " (number->string rem) "s (Esc to cancel)"))))))
            (else '()))))
    (list->vector (append hdr body working))))

(define (tui-render-footer ts width)
  (let* ((dim (lambda (s) (theme-fg 'dim s)))
         (dir (shorten-home (current-directory)))
         (loc (if (ts-branch ts) (string-append dir " (" (ts-branch ts) ")") dir))
         (ss (ts-session ts))
         (mp (if ss (cons (ss-model ss) (ss-provider ss)) (cfg-display-model-provider (ts-cfg ts))))
         (model-id (car mp))
         (prov-id (cdr mp))
         (win (estimate-context-window model-id))
         (ctx-tok (if ss (ss-context-tokens ss) 0))
         (pct (if (and ss (> ctx-tok 0) (> win 0)) (* (/ ctx-tok win) 100.0) #f))
         (ctx-str (string-append (if pct (string-append (fmt-fixed pct 1) "%") "0.0%")
                                 "/" (fmt-compact-count win)))
         (ctx-col (cond ((not pct) 'dim) ((> pct 90.0) 'error) ((> pct 70.0) 'warning) (else 'dim)))
         (left (list (dim loc) (theme-fg ctx-col ctx-str)))
         (left2
          (if (not ss)
              left
              (let* ((in-t (ss-total-in ss))
                     (out-t (ss-total-out ss))
                     (ca-t (ss-total-cached ss))
                     (cost (ss-total-cost ss))
                     (toks (filter identity
                                   (list (and (> in-t 0) (string-append "↑" (fmt-compact-count in-t)))
                                         (and (> out-t 0) (string-append "↓" (fmt-compact-count out-t))))))
                     (ch (if (and (> ca-t 0) (> in-t 0))
                             (string-append "CH" (fmt-fixed (* (/ ca-t in-t) 100.0) 1) "%")
                             #f)))
                (append left
                        (if (pair? toks) (list (dim (str-join toks " "))) '())
                        (if ch (list (dim ch)) '())
                        (if (> cost 0.0) (list (dim (string-append "$" (fmt-fixed cost 3)))) '())))))
         (gp (and ss (goal-summary-pill (ss-dir ss))))
         (pp (plan-summary-pill))
         (left3 (append left2
                        (if gp (list (theme-fg 'accent gp)) '())
                        (if pp (list (theme-fg 'teal pp)) '())))
         (th (or (cfg-thinking (ts-cfg ts)) "off"))
         (right (if (string=? th "off")
                    (dim (string-append (cfg-shell (ts-cfg ts)) " · " model-id " · " prov-id))
                    (string-append (dim (string-append (cfg-shell (ts-cfg ts)) " · " model-id " · "))
                                   (theme-fg (thinking-level-slot th) th)
                                   (dim (string-append " · " prov-id)))))
         (inner (max 10 (- width 2))))
    (string-append " " (format-footer-line left3 right (dim " · ") inner) " ")))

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
    ((ts-model-panel ts)
     (values (mp-render (ts-model-panel ts) cols (max 8 (- rows 2)) now) #f #f))
    ((ts-thinking-panel ts)
     (values (tp-render (ts-thinking-panel ts) cols now) #f #f))
    ((ts-picker ts)
     (values (picker-render (ts-picker ts) cols (max 5 (- rows 2)) now) #f #f))
    (else
     (let ((qrows (render-queued-rail-rows (ts-steer-queue ts) (ts-followup-queue ts)
                                           cols (max 3 (quotient rows 3)))))
       (receive (ed-lines cur-r cur-c)
           (editor-render (ts-editor ts) cols
                          (not (eq? (ts-phase ts) 'idle))
                          (cfg-show-hardware-cursor (ts-cfg ts))
                          (or (cfg-thinking (ts-cfg ts)) "off")
                          (and (ts-login-session ts) #t))
         (values (cons "" (append qrows ed-lines))
                 (and cur-r (+ 1 (length qrows) cur-r))
                 cur-c))))))

(define (tui-render-frame! ts)
  (let* ((cols (max 10 (ts-cols ts)))
         (rows (max 5 (ts-rows ts)))
         (now (now-ms))
         (footer-line (tui-render-footer ts cols)))
    (receive (dock-lines ed-cur-r ed-cur-c)
        (tui-render-dock ts cols rows now)
      (let* ((dock-h (length dock-lines))
             (vp-h (max 1 (- rows dock-h 1)))
             (content-vec (tui-build-transcript-lines ts (max 4 (- cols 1))))
             (tot (vector-length content-vec))
             (max-st (max 0 (- tot vp-h))))
    (ts-content-vec-set! ts content-vec)
    (if (ts-follow-end? ts)
        (ts-scroll-top-set! ts max-st)
        (ts-scroll-top-set! ts (max 0 (min (ts-scroll-top ts) max-st))))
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
      ;; Transient top-right flash ("Copied!", etc.)
      (when (and (ts-flash-msg ts) (< now (ts-flash-until-ms ts)))
        (let* ((badge (theme-bg 'sel-bg (theme-fg 'bright (string-append " " (ts-flash-msg ts) " "))))
               (bw (visible-width badge))
               (base (vector-ref screen 0))
               (cut (max 0 (- cols bw)))
               (left-part (slice-by-column base 0 cut #t))
               (pad (make-string (max 0 (- cut (visible-width left-part))) #\space)))
          (vector-set! screen 0 (string-append left-part pad badge))))
      ;; Clear expired flash
      (when (and (ts-flash-msg ts) (>= now (ts-flash-until-ms ts)))
        (ts-flash-msg-set! ts #f))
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
    (receive (dock-lines _ _) (tui-render-dock ts cols rows (now-ms))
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
               (begin
                 (when (cfg-copy-on-select (ts-cfg ts))
                   (let* ((norm (sel-normalize (ts-sel-anchor ts) (ts-sel-focus ts)))
                          (txt (extract-clean-selection (ts-content-vec ts) (car norm) (cdr norm))))
                     (when txt
                       (let ((ok? (clipboard-copy! txt)))
                         (tui-flash! ts (if ok? "Copied!" "Copy failed") (if ok? 1500 3500))))))
                 (ts-dirty?-set! ts #t))))))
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
              (clicks (if multi? (+ (modulo (ts-last-click-count ts) 3) 1) 1)))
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
      ((or (eq? key 'esc) (eq? key 'ctrl-c))
       (mp-dispose! mp)
       (ts-model-panel-set! ts #f))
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
    ((ts-model-panel ts)
     (tui-handle-model-panel-key! ts key))
    ((ts-thinking-panel ts)
     (tui-handle-thinking-panel-key! ts key))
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
             ((and (ts-ctrl-c-ms ts) (<= (- (now-ms) (ts-ctrl-c-ms ts)) 1500))
              (ts-quit?-set! ts #t))
             (else
              (ts-ctrl-c-ms-set! ts (now-ms))
              (tui-flash! ts "Press Ctrl+C again to exit" 1500))))
          ((eq? key 'ctrl-d)
           (when (= (string-length (ed-text ed)) 0)
             (ts-quit?-set! ts #t)))
          ((eq? key 'esc)
           (cond
             ((or (not (eq? (ts-phase ts) 'idle)) (ts-login-session ts)) (tui-cancel-active! ts))
             ((ts-sel-anchor ts) (tui-clear-selection! ts) (ts-dirty?-set! ts #t))))
          ((eq? key 'ctrl-l)
           (tui-open-models-panel! ts ""))
          ((eq? key 'ctrl-o)
           (let ((next (not (ts-tools-expanded? ts))))
             (ts-tools-expanded?-set! ts next)
             (tui-flash! ts (if next "Tools expanded" "Tools collapsed") 1100)))
          ((eq? key 'ctrl-t)
           (let ((next (not (ts-thinking-expanded? ts))))
             (ts-thinking-expanded?-set! ts next)
             (tui-flash! ts (if next "Thinking shown" "Thinking hidden") 1100)))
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
           (editor-backspace! ed) (ts-dirty?-set! ts #t))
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
          ((eq? key 'ctrl-u)
           (let ((t (ed-text ed)) (s (editor-line-start ed)) (c (ed-cursor ed)))
             (ed-text-set! ed (string-append (substring t 0 s) (substring t c)))
             (ed-cursor-set! ed s)
             (ts-dirty?-set! ts #t)))
          ((eq? key 'alt-up)
           (tui-dequeue-to-editor! ts))
          ((eq? key 'up)
           (cond
             ((and (= (string-length (ed-text ed)) 0) (tui-has-queued? ts))
              (tui-dequeue-to-editor! ts))
             ((= (editor-line-start ed) 0)
              (editor-history-prev! ed)
              (ts-dirty?-set! ts #t))
             (else
              (ed-cursor-set! ed (max 0 (- (editor-line-start ed) 1)))
              (ts-dirty?-set! ts #t))))
          ((eq? key 'down)
           (let ((le (editor-line-end ed)))
             (if (= le (string-length (ed-text ed)))
                 (editor-history-next! ed)
                 (ed-cursor-set! ed (min (string-length (ed-text ed)) (+ le 1)))))
           (ts-dirty?-set! ts #t))
          ((string? key)
           (tui-clear-selection! ts)
           (editor-insert! ed key)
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
                        ((ts-model-panel ts)
                         (tui-handle-model-panel-key! ts (str-replace-all norm "\n" " ")))
                        ((ts-picker ts)
                         (tui-handle-picker-key! ts (str-replace-all norm "\n" " ")))
                        (else
                         (editor-insert! (ts-editor ts) norm)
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
                        ((or (char=? c1 #\h) (char=? c1 #\H)) (tui-handle-key! ts 'alt-h))
                        ((or (char=? c1 #\l) (char=? c1 #\L)) (tui-handle-key! ts 'alt-l)))
                      (loop)))))
                ;; Control bytes
                ((= b0 3)  (ts-in-buf-set! ts (substring buf 1)) (tui-handle-key! ts 'ctrl-c) (loop))
                ((= b0 4)  (ts-in-buf-set! ts (substring buf 1)) (tui-handle-key! ts 'ctrl-d) (loop))
                ((= b0 1)  (ts-in-buf-set! ts (substring buf 1)) (tui-handle-key! ts 'home) (loop))
                ((= b0 5)  (ts-in-buf-set! ts (substring buf 1)) (tui-handle-key! ts 'end) (loop))
                ((= b0 10) (ts-in-buf-set! ts (substring buf 1)) (tui-handle-key! ts 'newline) (loop))
                ((= b0 11) (ts-in-buf-set! ts (substring buf 1)) (tui-handle-key! ts 'ctrl-k) (loop))
                ((= b0 12) (ts-in-buf-set! ts (substring buf 1)) (tui-handle-key! ts 'ctrl-l) (loop))
                ((= b0 13) (ts-in-buf-set! ts (substring buf 1)) (tui-handle-key! ts 'enter) (loop))
                ((= b0 15) (ts-in-buf-set! ts (substring buf 1)) (tui-handle-key! ts 'ctrl-o) (loop))
                ((= b0 19) (ts-in-buf-set! ts (substring buf 1)) (tui-handle-key! ts 'ctrl-s) (loop))
                ((= b0 20) (ts-in-buf-set! ts (substring buf 1)) (tui-handle-key! ts 'ctrl-t) (loop))
                ((= b0 21) (ts-in-buf-set! ts (substring buf 1)) (tui-handle-key! ts 'ctrl-u) (loop))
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
    (when (or (eq? (ts-phase ts) 'streaming) (eq? (ts-phase ts) 'tool) (ts-picker ts))
      (add-deadline! (ts-sp-next-ms ts)))
    (when (or (mp-slider-moving? (ts-model-panel ts))
              (tp-slider-moving? (ts-thinking-panel ts)))
      (add-deadline! (+ now 40)))
    (when (and (ts-model-panel ts) (pair? (mp-catalog-jobs (ts-model-panel ts))))
      (add-deadline! (+ now 100)))
    (when (ts-login-session ts)
      (add-deadline! (+ now 200)))
    (when (ts-tool-job ts)
      (add-deadline! (min (+ now 100) (sj-deadline-ms (car (ts-tool-job ts))))))
    (when (and (eq? (ts-phase ts) 'scheduled) (ts-sched-until-ms ts))
      (add-deadline! (min (+ now 500) (ts-sched-until-ms ts))))
    (if best (max 5 best) -1)))

(define (tui-tick-async! ts)
  (let ((now (now-ms)))
    ;; Disambiguate bare Esc after 25ms
    (when (and (ts-esc-pending-ms ts) (>= now (ts-esc-pending-ms ts)))
      (ts-esc-pending-ms-set! ts #f)
      (when (string=? (ts-in-buf ts) "\x1b")
        (ts-in-buf-set! ts "")
        (tui-handle-key! ts 'esc)))
    ;; Flash expiration
    (when (and (ts-flash-msg ts) (>= now (ts-flash-until-ms ts)))
      (ts-flash-msg-set! ts #f)
      (ts-dirty?-set! ts #t))
    ;; Selection drag edge auto-scroll
    (when (and (ts-sel-press? ts) (not (= (ts-sel-autoscroll-dir ts) 0)))
      (tui-scroll-by! ts (ts-sel-autoscroll-dir ts))
      (tui-update-sel-focus! ts (tui-screen->content-pt ts (ts-sel-drag-x ts) (ts-sel-drag-y ts))))
    ;; Spinner animation tick
    (when (and (or (eq? (ts-phase ts) 'streaming) (eq? (ts-phase ts) 'tool) (ts-picker ts))
               (>= now (ts-sp-next-ms ts)))
      (ts-sp-frame-idx-set! ts (+ (ts-sp-frame-idx ts) 1))
      (ts-sp-next-ms-set! ts (+ now (max 40 (ts-sp-interval ts))))
      (ts-dirty?-set! ts #t))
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
          (let ((merged (mp-sort-models (dedup-models (append (mp-all mp) added))
                                        (mp-cur-prov mp) (mp-cur-model mp)
                                        (mp-saved-prov mp) (mp-saved-model mp))))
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
            (tui-flash! ts (string-append "Logged in · " (ls-provider ls)) 2200)))))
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
              ((not (cdr (assoc 'ok? res)))
               (tui-append-item! ts (vector 'notice (cdr (assoc 'error res)) #t))
               (ts-phase-set! ts 'idle))
              (else
               (let ((text (cdr (assoc 'text res)))
                     (thinking (cdr (assoc 'thinking res)))
                     (tcs (cdr (assoc 'tool-calls res)))
                     (usage (cdr (assoc 'usage res))))
                 (session-record-usage! ss usage)
                 (session-append-assistant! ss text thinking tcs)
                 (ts-dirty?-set! ts #t)
                 (if (pair? tcs)
                     (begin
                       (ts-pending-tcs-set! ts tcs)
                       (ts-tool-results-set! ts '())
                       (tui-start-next-tool! ts))
                     ;; No tool calls: deliver steering, then follow-up, then /goal
                     (cond
                       ((pair? (ts-steer-queue ts))
                        (tui-deliver-steering! ts))
                       ((pair? (ts-followup-queue ts))
                        (let ((next-msg (car (ts-followup-queue ts))))
                          (ts-followup-queue-set! ts (cdr (ts-followup-queue ts)))
                          (tui-append-item! ts (vector 'user next-msg #f))
                          (session-append-user! ss next-msg)
                          (tui-start-llm-turn! ts)))
                       (else
                        (let ((gcheck (goal-verify-and-advance! (ss-dir ss))))
                          (cond
                            ((and (pair? gcheck) (eq? (car gcheck) 'passed))
                             (tui-append-item! ts (vector 'notice (string-append "✓ " (cadr gcheck)) #f))
                             (ts-phase-set! ts 'idle))
                            ((and (pair? gcheck) (eq? (car gcheck) 'exhausted))
                             (tui-append-item! ts (vector 'notice (cadr gcheck) #t))
                             (ts-phase-set! ts 'idle))
                            ((and (pair? gcheck) (eq? (car gcheck) 'continue))
                             (let ((pmsg (cadr gcheck))
                                   (dsec (caddr gcheck)))
                               (if (> dsec 0)
                                   (begin
                                     (ts-sched-prompt-set! ts pmsg)
                                     (ts-sched-until-ms-set! ts (+ (now-ms) (* dsec 1000)))
                                     (ts-phase-set! ts 'scheduled))
                                   (begin
                                     (tui-append-item! ts (vector 'user pmsg #t))
                                     (session-append-user! ss pmsg)
                                     (tui-start-llm-turn! ts)))))
                            (else
                             (ts-phase-set! ts 'idle))))))))))))))
    ;; Active shell tool job
    (when (and (eq? (ts-phase ts) 'tool) (ts-tool-job ts))
      (let* ((sj (car (ts-tool-job ts)))
             (it (cdr (ts-tool-job ts)))
             (done? (shell-job-pump! sj)))
        (vector-set! it 6 (shell-job-output-string sj))
        (ts-dirty?-set! ts #t)
        (when done?
          (let* ((ss (ts-session ts))
                 (code (or (sj-exit-code sj) 0))
                 (err? (or (not (= code 0)) (sj-timed-out? sj)))
                 (formatted (shell-job-format-result sj (ss-dir ss) (ss-cmd-seq ss))))
            (vector-set! it 5 (if err? 'error 'success))
            (vector-set! it 7 err?)
            (ts-tool-results-set! ts (cons (cons (sj-call-id sj) formatted) (ts-tool-results ts)))
            (ts-tool-job-set! ts #f)
            (tui-start-next-tool! ts)))))
    ;; Scheduled goal continuation timer
    (when (and (eq? (ts-phase ts) 'scheduled) (ts-sched-until-ms ts))
      (if (>= now (ts-sched-until-ms ts))
          (let ((ss (ts-session ts))
                (pmsg (ts-sched-prompt ts)))
            (ts-sched-until-ms-set! ts #f)
            (ts-sched-prompt-set! ts #f)
            (tui-append-item! ts (vector 'user pmsg #t))
            (session-append-user! ss pmsg)
            (tui-start-llm-turn! ts))
          (ts-dirty?-set! ts #t)))))

(define (tui-main cfg)
  (unless (tty-isatty?)
    (fprintf (current-error-port) "scsh: interactive mode requires a TTY (use -p '<prompt>' for headless mode)\n")
    (exit 1))
  (tty-enter-raw!)
  (tty-set-alt-active! #t)
  (let* ((winch-fd (sigwinch-init!))
         (sz (tty-size))
         (branch (fast-git-branch))
         (ts (make-tui-state cfg (car sz) (cdr sz) branch
                             '() #f #t
                             0 #t (vector)
                             #f #f 'char #f #f #f 0 0 0
                             #f 0 0 0
                             #f 0 #f
                             (editor-new) #f #f #f #f
                             '() '()
                             #f 0
                             #f
                             #f 'idle #f '() #f '() #f #f #f #f
                             "dots2" 80 #("⣾" "⣽" "⣻" "⢿" "⡿" "⣟" "⣯" "⣷") 0 0 "Thinking..." (now-ms)
                             "" #f "" #f
                             #f 0 0 #t #f))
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
        (fprintf (current-error-port) "scsh: fatal UI error: ~A\n" exn)
        1)
      (begin
        (tty-write-all (string-append TERM-ENTER-ALT TERM-NO-AUTOWRAP TERM-BRACKET-ON
                                      TERM-FOCUS-ON (tui-mouse-enable-seq)
                                      "\x1b[2J\x1b[H" TERM-CURSOR-HIDE))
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
              ;; fd 0: stdin
              (add-poll-fd! 0)
              ;; SIGWINCH self-pipe
              (add-poll-fd! winch-fd)
              ;; Active LLM SSE fd
              (when (ts-stream ts)
                (add-poll-fd! (ps-fd (ts-stream ts))))
              ;; Active shell child fd
              (when (ts-tool-job ts)
                (add-poll-fd! (sj-fd (car (ts-tool-job ts)))))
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
              (when (not (= (bitwise-and (s32vector-ref revs 0) (bitwise-ior POLLIN POLLHUP)) 0))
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
              ;; Paint if dirty
              (when (and (ts-dirty? ts) (not (ts-quit? ts)))
                (tui-render-frame! ts))
              (loop))))
        ;; Clean shutdown
        (tui-close-panels! ts)
        (tui-cancel-active! ts)
        (tty-leave-raw!)
        0))))
