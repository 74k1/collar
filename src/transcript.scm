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

;; The gutter. The first cells of a row say what the row is. Everything else starts in
;; the column after.
(define (gutter-width) 3)
(define (gutter-pad) (make-string (gutter-width) #\space))

(define (gutter kind #!optional (colour 'accent))
  (case kind
    ((you)      (string-append " " (theme-fg colour "┃") " "))
    ((queued)   (string-append " " (theme-fg 'dim "┃") " "))
    ((ok)       (string-append " " (theme-fg 'success "$") " "))
    ((err)      (string-append " " (theme-fg 'error "$") " "))
    ((run)      (string-append " " (theme-fg 'accent "$") " "))
    ((skip)     (string-append " " (theme-fg 'dim "$") " "))
    ((thought)  (string-append " " (theme-fg 'dim "~") " "))
    ((shared)   (string-append " " (theme-fg 'success "!") " "))
    ((private)  (string-append (theme-fg 'change "!!") " "))
    ((note)     (string-append " " (theme-fg 'dim "┃") " "))
    ((note-err) (string-append " " (theme-fg 'error "┃") " "))
    ((shut)     (string-append " " (theme-fg 'dim "+") " "))
    ((open)     (string-append " " (theme-fg 'dim "-") " "))
    (else       "   ")))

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
;;           start-ms run-ms end start-wall)
;;     who:     the shell's name, or "!" / "!!" for a command you ran yourself
;;     status:  'pending | 'success | 'error | 'skipped (you steered before it ran)
;;     end:     exit status, or 'timeout | 'cancelled
;;     start-wall: #f | "HH:MM:SS.mmm" wall-clock timestamp for debug view
;;   (vector 'run-stats wall-hms dur-ms ttft-ms in-tok cached-tok out-tok stream-ms cost-usd calls proto tps)
;;   (vector 'notice text is-error?)

(define (make-tool-item call-id who command timeout-s status output err? #!optional (start-ms (now-ms)))
  (vector 'tool call-id who command timeout-s status output err? start-ms #f #f
          (and start-ms (sys-wall-clock #t))))

(define (one-line-summary s max-w)
  (let* ((collapsed (str-trim (str-replace-all (str-replace-all (str-replace-all s "\r\n" " ") "\n" " ") "\t" " ")))
         (clean (let loop ((cur collapsed))
                  (let ((next (str-replace-all cur "  " " ")))
                    (if (string=? next cur) cur (loop next))))))
    (head-truncate-to-width clean max-w)))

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
         (wall (and (> (vector-length item) 11) (vector-ref item 11)))
         (cid (vector-ref item 1))
         (short-cid (and (string? cid) (> (string-length cid) 0) (not (string=? cid "user"))
                         (if (> (string-length cid) 12)
                             (string-append (substring cid 0 11) "…")
                             cid))))
    (if *debug-view?*
        (let* ((dur (cond
                      ((eq? st 'pending)
                       (let ((el (if start (max 0 (- now start)) 0)))
                         (string-append (fmt-precise-ms el) " / " (fmt-duration (vector-ref item 4)))))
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
                   (theme-fg 'dim (string-append (fmt-duration el) " / " (fmt-duration (vector-ref item 4))))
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

;; The lines a command printed, without the blank ones it leaves at the end.
(define (tool-output-lines item)
  (let ((text (drop-trailing-blank (vector-ref item 6))))
    (if (string=? text "") '() (str-split-lines text))))

;; "!" or "!!" when you ran the command yourself, else #f.
(define (tool-mine item)
  (let ((who (vector-ref item 2)))
    (and (string? who) (or (string=? who "!") (string=? who "!!")) who)))

;; Under a command, in the text column: max-out lines of what it printed. A failure is at
;; the end of the output and so is anything still running, so those show the tail.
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
                         (else (append wrapped (list count-row))))))
    (values
     (map (lambda (r) (truncate-to-width (string-append rail r) width "")) out-rows)
     (and count-row (if tail? 0 (length wrapped))))))

;; Wrapped full command header when expanded and the 1-line compact header had to cut it.
;; Wraps directly from row 0 (after the gutter) onto continuation rail lines, so the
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
         (cmd-col (cond (err? 'strong) ((eq? st 'skipped) 'dim) (else 'tool-title)))
         (inner (max 4 (- width (gutter-width) 1)))
         (note (tool-row-note item err? now))
         (note-w (visible-width note))
         (wrapped-all
          (let ((ls (append-map (lambda (l)
                                  (let ((w (wrap-text-with-ansi (theme-fg cmd-col l) inner)))
                                    (if (null? w) (list "") w)))
                                (str-split-lines cmd))))
            (if (null? ls) (list "") ls)))
         (prefixed
          (cons (string-append mark (car wrapped-all))
                (map (lambda (r) (string-append rail r)) (cdr wrapped-all)))))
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
                  (append prefixed (list (string-append rail note))))))))))

;; A command is a row: in the gutter a $ in the colour of how it went (or the ! or !!
;; you typed), the command, and at the right end how it went.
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
         (note (tool-row-note item err? now))
         (note-w (visible-width note))
         (room (- width (gutter-width) 1 (if (> note-w 0) (+ note-w 2) 0)))
         (flat (one-line-summary cmd (max 1 room)))
         (cut? (or (str-contains? (str-trim cmd) "\n") (not (string=? flat (one-line-summary cmd 100000)))))
         (left (string-append mark (theme-fg (cond (err? 'strong) ((eq? st 'skipped) 'dim) (else 'tool-title)) flat)))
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

;; What a finished thought is called when folded: the title the model gave it, else the label
;; that stood beside the spinner. #f if it has neither.
(define (thought-label it)
  (let* ((th (vector-ref it 2))
         (end (and (str-prefix? "**" th) (str-index-of th "**" 2)))
         (title? (and end (or (= (+ end 2) (string-length th)) (char=? (string-ref th (+ end 2)) #\newline))))
         (label (if title?
                    (past-tense (terminal-label (substring th 2 end)) 1)
                    (past-tense (vector-ref it 3) 3))))
    (and (not (string=? label "")) label)))

;; Thoughts: strictly 2 global states (shown dimmed/italicized in full with ~, or hidden).
;; Clicking an individual thought folds/restores that one thought.
;; -> rows and mark, as markdown-rows gives them. A mark is the start of the last line.
(define (thought-rows thinking full? width #!optional mark label)
  (let* ((t (str-trim thinking))
         (from (if mark (vector-ref mark 0) 0))
         (inner (max 8 (- width (gutter-width) 1))))
    (define (rows-of text first?)
      (let ((rows (append-map (lambda (l) (if (string=? (str-trim l) "") (list "") (wrap-text-with-ansi l inner)))
                              (str-split-lines text))))
        (define (row head l) (string-append head (theme-fg 'thinking (theme-italic l))))
        (cons (row (if first? (gutter 'thought) (gutter-pad)) (car rows))
              (map (lambda (l) (row (gutter-pad) l)) (cdr rows)))))
    (cond
      ((string=? t "") (values '() #f))
      ((not full?) (values (list (string-append (gutter 'shut) (theme-fg 'dim (truncate-to-width (or label "thought") inner "…")))) #f))
      ((str-last-index-of t "\n")
       => (lambda (nl)
            (let* ((last (+ nl 1))
                   (more (if (> last from) (rows-of (substring t from nl) (= from 0)) '())))
              (values (append more (rows-of (substring t last) #f))
                      (vector last (+ (if mark (vector-ref mark 1) 0) (length more)) #f)))))
      (else (values (rows-of t #t) #f)))))

;; Collapsed work burst row. When thoughts are hidden too, it starts with the label of the
;; last one, and counts them if there are more or none has finished.
(define (block-row tools thought-cnt label open? width)
  (let* ((with (lambda (st) (length (filter (lambda (it) (eq? (vector-ref it 5) st)) tools))))
         (failed (with 'error))
         (skipped (with 'skipped))
         (ms (list-sum (map (lambda (it) (or (vector-ref it 9) 0)) tools)))
         (count (lambda (n unit) (theme-fg 'muted (string-append (number->string n) " " unit (if (= n 1) "" "s")))))
         (counts (str-join (filter identity
                                  (list (and (> thought-cnt (if label 1 0)) (count thought-cnt "thought"))
                                        (and (pair? tools) (count (length tools) "command"))
                                        (and (> failed 0) (theme-fg 'error (string-append (number->string failed) " failed")))
                                        (and (> skipped 0) (theme-fg 'dim (string-append (number->string skipped) " skipped")))
                                        (and (>= ms 1000) (theme-fg 'dim (fmt-run-ms ms)))))
                          (theme-fg 'dim " · ")))
         ;; A long label gives way to the counts
         (room (- width (gutter-width) (visible-width counts) 9))
         (name (and label (theme-fg 'muted (truncate-to-width label (max 8 room) "…"))))
         (left (string-append
                (gutter (if open? 'open 'shut))
                (str-join (filter (lambda (s) (and s (not (string=? s "")))) (list name counts))
                          (theme-fg 'dim " · "))))
         ;; A failure is the one thing a closed row hides that you may want at once
         (hint (if (> failed 0) (theme-fg 'dim "^O") ""))
         (lw (visible-width left))
         (hw (visible-width hint)))
    (if (and (not open?) (> (- width lw hw) 3))
        (truncate-to-width (string-append left (make-string (- width 1 lw hw) #\space) hint) width "…")
        (truncate-to-width left width "…"))))

;;; ---------------------------------------------------------------------------
;;; /export: the conversation as Markdown
;;; ---------------------------------------------------------------------------

;; Text in a fence longer than any run of backticks in it.
(define (markdown-fenced text)
  (let loop ((fence "```"))
    (if (str-contains? text fence)
        (loop (string-append fence "`"))
        (string-append fence "\n" text (if (str-suffix? "\n" text) "" "\n") fence))))

;; Prompts, answers, and commands with what they printed; no thoughts and no notices.
(define (items->markdown name items)
  (string-append
   "# " (one-line-summary name 200) "\n"
   (str-join
    (map (lambda (it)
           (case (vector-ref it 0)
             ((user) (string-append "\n## User\n\n" (str-trim (vector-ref it 1)) "\n"))
             ((assistant)
              (let ((text (str-trim (vector-ref it 1))))
                (if (string=? text "") "" (string-append "\n## Model\n\n" text "\n"))))
             ((tool)
              (let ((end (vector-ref it 10)))
                (string-append
                 "\n" (markdown-fenced (string-append "$ " (vector-ref it 3) "\n" (vector-ref it 6))) "\n"
                 (if (or (not end) (eqv? end 0)) ""
                     (string-append "\nexit: " (if (number? end) (number->string end) (symbol->string end)) "\n")))))
             (else "")))
         items)
    "")))
