;;;; editor.scm — Multiline prompt editor, history, path completion, paste/image pills, and $EDITOR.

(import (chicken base)
        (chicken file)
        (chicken format)
        (chicken pathname)
        (chicken port)
        (chicken process-context)
        (chicken string)
        (srfi 4))

;;; ---------------------------------------------------------------------------
;;; Multiline ┃ rail prompt editor
;;; ---------------------------------------------------------------------------

(define-record-type editor-state
  (make-editor-state text cursor history walk hist-idx saved-draft scroll-top
                     undo typing? kill history-loaded?)
  editor-state?
  (text        ed-text        ed-text-set!)
  (cursor      ed-cursor      ed-cursor-set!)
  (history     ed-history     ed-history-set!)
  ;; what Up and Down walk, newest first, and where in it; -1 is the draft
  (walk        ed-walk        ed-walk-set!)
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
  (make-editor-state "" 0 '() '() -1 "" 0 '() #f "" #f))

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

;; One entry back. The first step fixes the list, newest first, for the whole walk.
(define (editor-history-prev! ed entries)
  (when (= (ed-hist-idx ed) -1) (ed-walk-set! ed entries))
  (let ((hist (ed-walk ed)))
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
      (let ((txt (if (< next 0) (ed-saved-draft ed) (list-ref (ed-walk ed) next))))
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
(define (editor-render ed width busy? show-hw-cursor? #!optional (login #f) (shell-mode #f) (pill-label #f) (path-at? #f) (hint #f))
  (let* ((rail-col (if busy? 'dim 'accent))
         ;; In shell mode the gutter is the mark the row will carry: ! or !!
         (prefix (cond ((eq? shell-mode 'private) (gutter 'private))
                       (shell-mode (gutter 'shared))
                       (else (gutter 'you rail-col))))
         (normal? (and *vim-keys?* *vim-pending*))
         (selection (and normal? (vim-selection ed)))
         (selected? (lambda (i) (and selection (<= (car selection) i) (< i (cadr selection)))))
         (prefix (if normal?
                     (string-append (theme-fg 'accent (if selection "V" "N")) (substring prefix 1))
                     prefix))
         (inner (max 4 (- width (gutter-width))))
         (text (ed-text ed))
         (cur (ed-cursor ed))
         (placeholder (cond
                        ((grok-login? login)
                         (if (gl-user login)
                             (string-append (gl-user login) " · " *grok-verify-url* " · esc cancels")
                             "requesting Grok code · esc cancels"))
                        (login "waiting for the browser · or paste the callback url or a key · esc cancels")
                        ((eq? shell-mode 'private) "your shell · the model does not see this")
                        (shell-mode "your shell · the model gets the output with your next message")
                        (hint hint)
                        (normal? (string-append "i types · j k scroll · / finds" (if busy? " · ctrl+c cancels" "")))
                        (busy? (string-append "enter steers · alt+enter queues · " (if *vim-keys?* "ctrl+c" "esc") " cancels"))
                        (else "")))
         (max-vis 6))
    (if (or (grok-login? login) (= (string-length text) 0))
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
                                  (if (or (and at-cur? (not show-hw-cursor?)) (selected? i))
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
                                  ((and path-at? (path-at? i)) (theme-fg 'accent (substring text i next)))
                                  (else (substring text i next))))
                        (cw (if label (visible-width label) (max 1 (char-wcwidth cp))))
                        (at-cur? (= i cur))
                        (disp (if (or (and at-cur? (not show-hw-cursor?)) (selected? i))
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

;; The words of text written as a path, from /, ./, ../ or ~/, that name a file or
;; directory, as (start . end) without the punctuation around them. Slashes alone are
;; a path only in quotes: "/" is the root, a / b is two words. Kept for the text it was
;; found for, so redrawing the same prompt looks nothing up.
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
                                   e)))
                          (w (substring text s e))
                          (quoted? (and (> s i) (< e end) (char=? (string-ref text (- s 1)) (string-ref text e))))
                          (path? (and (or (str-prefix? "/" w) (str-prefix? "./" w)
                                          (str-prefix? "../" w) (str-prefix? "~/" w))
                                      (or quoted? (not (string=? w (make-string (string-length w) #\/))))
                                      (handle-exceptions _ #f (file-exists? (expand-home w))))))
                     (loop end (if path? (cons (cons s e) acc) acc))))))))))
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
    ((ts-question ts) (tui-handle-question-key! ts text #t))
    ((ts-askpass ts) (tui-handle-askpass-key! ts (str-replace-all text "\n" "")))
    ((ts-secret ts) (tui-handle-secret-key! ts (str-replace-all text "\n" "")))
    ((ts-settings ts) (tui-handle-settings-key! ts (str-replace-all text "\n" "")))
    ((or (ts-jobs-panel ts) (ts-usage-panel ts) (ts-egress-gate ts) (ts-dir-prompt ts) (ts-choice-prompt ts)) #f)
    ((ts-resume-panel ts) (tui-handle-resume-panel-key! ts (str-replace-all text "\n" " ")))
    ((ts-tree-panel ts) (tui-handle-tree-panel-key! ts (str-replace-all text "\n" " ")))
    ((ts-model-panel ts) (tui-handle-model-panel-key! ts (str-replace-all text "\n" " ")))
    ((ts-picker ts) (tui-handle-picker-key! ts (str-replace-all text "\n" " ")))
    (*find* (tui-find-key! ts (str-replace-all text "\n" " ")))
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
  (let ((snap (tui-capture-snapshot! ts)))
    (tui-append-item! ts (vector 'user (str-trim (tui-pills-expand ts text 'display)) #f))
    (session-append-user! ss (tui-pills-expand ts text 'model) #t (tui-take-images! ts ss text) #t snap)))

;; Only local prompts can return to the editor. Command output is on screen already.
(define (tui-send-queued! ts ss m)
  (cond ((vector? m) (tui-send-user! ts ss (vector-ref m 0)))
        ((eq? (car m) 'rpc)
         (tui-take-up-edit! ts ss)
         (tui-append-item! ts (vector 'user (string-append "rpc · " (cdr m)) #f))
         (session-append-user! ss (cdr m) #t '() #t (tui-capture-snapshot! ts) #t))
        (else
         (tui-take-up-edit! ts ss)
         (session-append-user! ss (cdr m) #f))))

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

(define (tui-ensure-vcs! ts)
  (when (eq? (ts-vcs ts) 'unknown)
    (ts-vcs-set! ts (handle-exceptions _ #f (vcs-detect (current-directory)))))
  (ts-vcs ts))

(define (tui-capture-snapshot! ts)
  (let ((vcs (tui-ensure-vcs! ts)))
    (and (vector? vcs)
         (handle-exceptions _ #f (vcs-capture-snapshot vcs (tui-snap-dir ts))))))
