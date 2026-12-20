;;;; transcript.scm — Transcript display items, gutter, and tool/thought/diff row rendering.

(import (chicken base)
        (chicken file)
        (chicken format)
        (chicken pathname)
        (chicken port)
        (chicken process-context)
        (chicken string)
        (srfi 4))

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

