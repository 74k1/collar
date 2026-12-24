;;;; drawings.scm — Formulas (LaTeX) and diagrams (Mermaid) in answers.
;;;;
;;;; A program on PATH draws the source: as a PNG where the terminal shows images, else as
;;;; text. The source is shown until the drawing is ready, and when there is none.

;; The programs that draw a source, and the pipeline that reads it on stdin and prints the
;; drawing. $1 text colour, $2 background colour, $3 size, $4 columns.
;; resvg takes sans-serif for Arial, and drops the text if that is not installed.
(define *drawing-pipelines*
  '(((math . image) ("render-svg" "resvg")
     "render-svg --stdout --padding 2 --font-size \"$3\" --color \"$1\" | resvg --skip-system-fonts - -c")
    ((inline . image) ("render-svg" "resvg")
     "render-svg --stdout --inline --padding 0 --font-size \"$3\" --color \"$1\" | resvg --skip-system-fonts - -c")
    ((mermaid . image) ("pele-svg" "resvg")
     "pele-svg \"$1\" \"$2\" | resvg --sans-serif-family \"$(fc-match -f '%{family[0]}' Arial || echo Arial)\" -z \"$3\" - -c")
    ((math . text) ("utftex")
     "rows=$(utftex) && printf %s \"$rows\"")
    ((mermaid . text) ("mermaid-ascii")
     "rows=$(mermaid-ascii -f - --max-width \"$4\") && printf %s \"$rows\"")))

(define *drawing-max-source* 32768)     ; fits an empty pipe, so one write takes it
(define *drawing-max-jobs* 8)

;; key: all that the drawing depends on, as one string. number: names it in the marks for
;; copying. look: its kind, and the arguments of its pipeline. source: the text last asked
;; for. open?: the answer may still add to it. drawn: what the last job was given.
;; job: #f, 'due, or the job at work. result: an image entry, a list of rows, or #f.
(define-record-type drawing
  (make-drawing number form look key source open? drawn job result)
  drawing?
  (number drawing-number)
  (form   drawing-form)
  (look   drawing-look)
  (key    drawing-key    drawing-key-set!)
  (source drawing-source drawing-source-set!)
  (open?  drawing-open?  drawing-open?-set!)
  (drawn  drawing-drawn  drawing-drawn-set!)
  (job    drawing-job    drawing-job-set!)
  (result drawing-result drawing-result-set!))

(define *drawings* (make-hash-table string=? 1024))         ; by key
(define *drawings-numbered* (make-hash-table = 1024))
(define *drawing-next-number* 0)
(define *drawing-growing* #f)           ; the last one asked for with an open source
(define *drawings-at-work* '())         ; those with a job, due or started, newest first
(define *drawings-unshown?* #f)         ; is one drawn that no version tells of yet
(define *drawings-shown-ms* 0)
(define *growing-version* 0)            ; as *images-version*, for the answer that streams

;; The pipelines whose programs are all on PATH, looked up once.
(define *drawing-pipelines-found* #f)
(define (drawing-pipelines)
  (unless *drawing-pipelines-found*
    (set! *drawing-pipelines-found*
      (filter (lambda (p) (not (any (lambda (b) (not (find-in-path b))) (cadr p)))) *drawing-pipelines*)))
  *drawing-pipelines-found*)

(define (drawing-script kind form)
  (let ((p (assoc (cons kind form) (drawing-pipelines))))
    (and p (caddr p))))

(define (drawings-supported?)
  (pair? (drawing-pipelines)))

;;; ---------------------------------------------------------------------------
;;; Sources
;;; ---------------------------------------------------------------------------

;; A formula on one line, without its comments: render-svg reads one formula per line.
(define (tex-one-line s)
  (define (uncommented l)
    (let loop ((from 0))
      (let ((i (str-index-of l "%" from)))
        (cond ((not i) l)
              ((and (> i 0) (char=? (string-ref l (- i 1)) #\\)) (loop (+ i 1)))
              (else (substring l 0 i))))))
  (str-trim (str-join (map uncommented (str-split-lines s)) " ")))

;; The start of a formula made whole: an unfinished command at the end is dropped, and what
;; is open is closed. A frame is (closer . arguments that its last command still needs).
(define (tex-close s)
  (define n (string-length s))
  (define (letter? c) (or (and (char>=? c #\a) (char<=? c #\z)) (and (char>=? c #\A) (char<=? c #\Z))))
  (define (word-end i) (if (and (< i n) (letter? (string-ref s i))) (word-end (+ i 1)) i))
  (define (need frames k) (cons (cons (caar frames) (max 0 (+ (cdar frames) k))) (cdr frames)))
  (define (pop frames) (if (pair? (cdr frames)) (need (cdr frames) -1) frames))
  ;; The end of the delimiter after \left or \right, or #f if it is not all there.
  (define (delimiter-end i)
    (cond ((>= i n) #f)
          ((char=? (string-ref s i) #\space) (delimiter-end (+ i 1)))
          ((not (char=? (string-ref s i) #\\)) (+ i 1))
          ((>= (+ i 1) n) #f)
          ((letter? (string-ref s (+ i 1)))
           (let ((e (word-end (+ i 1)))) (and (< e n) e)))
          (else (+ i 2))))
  (define (finish end frames)
    (let loop ((fs frames) (acc (list (substring s 0 end))))
      (let ((acc (cons (caar fs) (cons (str-repeat "{}" (cdar fs)) acc))))
        (if (pair? (cdr fs)) (loop (pop fs) acc) (string-concat-rev acc)))))
  (let loop ((i 0) (frames '(("" . 0))))
    (if (>= i n)
        (finish n frames)
        (let ((c (string-ref s i)))
          (cond
            ((char=? c #\space) (loop (+ i 1) frames))
            ((char=? c #\{) (loop (+ i 1) (cons '("}" . 0) frames)))
            ((char=? c #\}) (loop (+ i 1) (pop frames)))
            ((memv c '(#\^ #\_)) (loop (+ i 1) (need frames 1)))
            ((not (char=? c #\\)) (loop (+ i 1) (need frames -1)))
            ((>= (+ i 1) n) (finish i frames))
            ((not (letter? (string-ref s (+ i 1)))) (loop (+ i 2) (need frames -1)))
            (else
             (let* ((e (word-end (+ i 1))) (word (substring s (+ i 1) e)))
               (cond
                 ((= e n) (finish i frames))
                 ((member word '("begin" "end"))
                  (let ((close (str-index-of s "}" e)))
                    (cond ((not close) (finish i frames))
                          ((string=? word "end") (loop (+ close 1) (pop frames)))
                          (else (loop (+ close 1)
                                      (cons (cons (string-append "\\end" (substring s e (+ close 1))) 0)
                                            frames))))))
                 ((member word '("left" "right"))
                  (let ((d (delimiter-end e)))
                    (cond ((not d) (finish i frames))
                          ((string=? word "right") (loop d (pop frames)))
                          (else (loop d (cons '("\\right." . 0) frames))))))
                 ((member word '("frac" "dfrac" "tfrac" "binom")) (loop e (need (need frames -1) 2)))
                 (else (loop e (need frames -1)))))))))))

;; What a program is given for a source. An open diagram ends at its last whole line.
(define (drawing-input kind source open?)
  (if (eq? kind 'mermaid)
      (let ((end (and open? (str-last-index-of source "\n"))))
        (string-append (cond ((not open?) source) (end (substring source 0 end)) (else "")) "\n"))
      (let ((s (tex-one-line source)))
        ;; Not at the start of the line: render-svg takes a # there for a comment. The rule has
        ;; no width; it gives formulas within a line one height and one baseline.
        (string-append (if (eq? kind 'inline) "\\rule[-0.28em]{0em}{1.25em}" "{}")
                       (if open? (tex-close s) s) "\n"))))

;;; ---------------------------------------------------------------------------
;;; Drawings
;;; ---------------------------------------------------------------------------

;; The drawing of a source. While the source grows, the drawing of what it began with stays
;; until the next is ready.
(define (drawing-of kind form source open? columns)
  ;; render-svg counts in points, 4/3 pixel: 0.6 makes the rule above as high as a cell.
  (let* ((cell-height (cdr (or (tty-cell-pixels) '(10 . 20))))
         (arguments (list (rgb-hex (palette-rgb 'text)) (rgb-hex (palette-rgb 'bg))
                          (number->string (* cell-height (case kind ((math) 0.75) ((inline) 0.6) (else 0.05))))
                          (if (and (eq? kind 'mermaid) (eq? form 'text)) (number->string columns) "")))
         (look-key (str-join (cons (symbol->string form) (cons (symbol->string kind) arguments)) " "))
         (key (string-append look-key (if open? "+" "=") source))
         (g *drawing-growing*))
    (or (hash-table-ref/default *drawings* key #f)
        (let ((d (if (and g (string=? (drawing-key g) (string-append look-key "+" (drawing-source g)))
                          (str-prefix? (drawing-source g) source))
                     g
                     (drawing-new form (cons kind arguments)))))
          (hash-table-delete! *drawings* (drawing-key d))
          (hash-table-set! *drawings* key d)
          (drawing-key-set! d key)
          (drawing-source-set! d source)
          (drawing-open?-set! d open?)
          (cond (open? (set! *drawing-growing* d))
                ((eq? d g) (set! *drawing-growing* #f)))
          ;; Draw a whole source once more: the last try may have failed and kept an older drawing.
          (unless open? (drawing-drawn-set! d #f))
          (unless (drawing-job d)
            (drawing-job-set! d 'due)
            (set! *drawings-at-work* (cons d *drawings-at-work*)))
          d))))

(define (drawing-new form look)
  (set! *drawing-next-number* (+ *drawing-next-number* 1))
  (let ((d (make-drawing *drawing-next-number* form look "" "" #f #f #f #f)))
    (hash-table-set! *drawings-numbered* *drawing-next-number* d)
    d))

(define (rgb-hex rgb)
  (apply string-append "#"
         (map (lambda (v) (string-append (if (< v 16) "0" "") (number->string v 16)))
              (vector->list rgb))))

;; Start the job that is due, unless the drawing is of its source already.
(define (drawing-start! d)
  (let* ((look (drawing-look d))
         (input (drawing-input (car look) (drawing-source d) (drawing-open? d))))
    (drawing-job-set! d #f)
    (unless (or (equal? input (drawing-drawn d)) (> (string-length input) *drawing-max-source*))
      (drawing-drawn-set! d input)
      (let* ((script (drawing-script (car look) (drawing-form d)))
             (p (proc-spawn (append (list (sys-default-bash) "-c" script "collar") (cdr look)) '() #f #t)))
        (when p
          (let ((job (make-catalog-job "drawing" 'drawing (vector-ref p 0) (vector-ref p 1)
                                       #f '() (+ (now-ms) 10000) #f))
                (written (fd-write-nb (vector-ref p 2) input 0)))
            (fd-close! (vector-ref p 2))
            (if (= written (string-length input))
                (drawing-job-set! d job)
                (catalog-job-abort! job))))))))

;; Take what a job printed. The start of a source that cannot be drawn keeps the drawing it
;; had; a whole one is shown as its source.
(define (drawing-finish! d out)
  (let ((old (drawing-result d)))
    (cond
      ((and (eq? (drawing-form d) 'image) (png-bytes? out) (image-dimensions out))
       => (lambda (dims)
            (if old
                (image-entry-replace! old out dims)
                (drawing-result-set! d (image-entry-add! "" 'ready (lambda () out) dims #f)))))
      ((and (eq? (drawing-form d) 'text) (not (string=? out "")))
       (drawing-result-set! d (map terminal-label (str-split-lines out))))
      ((not (drawing-open? d)) (drawing-result-set! d #f)))
    (drawing-job-set! d 'due)))

;; Take what the jobs printed and start those that are due. -> 'all when answers are to be
;; drawn again, 'growing when only the one that streams is, else #f. A session full of
;; formulas is drawn again ten times a second, not for each of them.
(define (drawings-pump!)
  (let ((growing? #f) (started 0))
    (for-each
     (lambda (d)
       (when (catalog-job? (drawing-job d))
         (let ((out (cj-pump-output! (drawing-job d))) (first? (not (drawing-result d))))
           (cond (out
                  (drawing-finish! d out)
                  (if (or first? (not (drawing-open? d))) (set! *drawings-unshown?* #t) (set! growing? #t)))
                 (else (set! started (+ started 1)))))))
     *drawings-at-work*)
    (for-each
     (lambda (d)
       (when (and (eq? (drawing-job d) 'due) (< started *drawing-max-jobs*))
         (drawing-start! d)
         (when (drawing-job d) (set! started (+ started 1)))))
     *drawings-at-work*)
    (set! *drawings-at-work* (filter drawing-job *drawings-at-work*))
    (cond ((and *drawings-unshown?*
                (or (null? *drawings-at-work*) (>= (- (now-ms) *drawings-shown-ms*) 100)))
           (set! *drawings-unshown?* #f)
           (set! *drawings-shown-ms* (now-ms))
           'all)
          (growing? 'growing)
          (else #f))))

(define (drawings-pending?)
  (or (pair? *drawings-at-work*) *drawings-unshown?*))

(define (drawings-forget!)
  (for-each (lambda (d) (when (catalog-job? (drawing-job d)) (catalog-job-abort! (drawing-job d))))
            *drawings-at-work*)
  (set! *drawings-at-work* '())
  (set! *drawing-growing* #f)
  (set! *drawings* (make-hash-table string=? 1024))
  (set! *drawings-numbered* (make-hash-table = 1024)))

;; The rows that show a formula or diagram, or #f to show its source.
(define (drawing-rows kind source open? inner)
  (let ((form (cond ((and (terminal-shows-images?) (drawing-script kind 'image)) 'image)
                    ((drawing-script kind 'text) 'text)
                    (else #f))))
    (and form
         (not (string=? (str-trim source) ""))
         (let* ((d (drawing-of kind form source open? inner))
                (r (drawing-result d))
                (rows (cond ((vector? r) (image-entry-rows r inner))
                            ((and r (<= (apply max (map visible-width r)) inner))
                             (map (lambda (row) (theme-fg 'text row)) r))
                            (else #f)))
                (id (string-append "drawing-" (number->string (drawing-number d)))))
           (and rows
                (let loop ((rows rows) (i 0))
                  (if (null? rows)
                      '()
                      (cons (string-append (cc-table-mark id i) (car rows)) (loop (cdr rows) (+ i 1))))))))))

;; A formula within a line, if one row can show it, or #f.
(define (drawing-in-line source)
  (let* ((d (cond ((and (terminal-shows-images?) (drawing-script 'inline 'image))
                   (drawing-of 'inline 'image source #f 0))
                  ((drawing-script 'math 'text) (drawing-of 'math 'text source #f 0))
                  (else #f)))
         (r (and d (drawing-result d)))
         (cells (cond ((vector? r) (image-entry-line r))
                      ;; no-break spaces: a line does not wrap inside a formula
                      ((and r (null? (cdr r))) (str-replace-all (car r) " " "\u00a0"))
                      (else #f))))
    (and cells
         (string-append *formula-mark* (number->string (drawing-number d)) ";\x07" cells *formula-end*))))

;;; ---------------------------------------------------------------------------
;;; Copying
;;; ---------------------------------------------------------------------------

;; Around a drawn formula within a line, as the CC- marks are.
(define *formula-mark* "\x1b]8;id=pcf")
(define *formula-end* "\x1b]8;id=pcg;\x07")

;; What to copy for the rows with table mark `id`: the source of the drawing, or #f if it is none.
(define (drawing-copy id)
  (let ((d (and (str-prefix? "drawing-" id) (hash-table-ref/default *drawings-numbered* (string->number (substring id 8)) #f))))
    (and d (if (eq? (car (drawing-look d)) 'mermaid)
               (drawing-source d)
               (string-append "$$" (drawing-source d) "$$")))))

;; The text in columns [from, to) of a row, with the source of each drawn formula it touches.
(define (copy-columns line from to)
  (define (text s from to) (strip-terminal-sequences (slice-by-column s from (- to from) #t)))
  (let ((at (str-index-of line *formula-mark*)))
    (if (not at)
        (text line from to)
        (let* ((cells (+ 2 (str-index-of line ";\x07" at)))
               (end (or (str-index-of line *formula-end* cells) (string-length line)))
               (left (visible-width (substring line 0 at)))
               (right (+ left (visible-width (substring line cells end))))
               (n (string->number (substring line (+ at (string-length *formula-mark*)) (- cells 2))))
               (d (hash-table-ref/default *drawings-numbered* n #f)))
          (string-append
           (text (substring line 0 at) from (min to left))
           (if (and d (< from right) (> to left)) (string-append "$" (drawing-source d) "$") "")
           (if (> to right)
               (copy-columns (substring line (min (string-length line) (+ end (string-length *formula-end*))))
                             (max 0 (- from right)) (- to right))
               ""))))))
