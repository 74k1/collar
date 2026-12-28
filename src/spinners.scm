;;;; spinners.scm — All 98 pi-agent spinners + SFW/NSFW thinking labels.
;;;;
;;;; Backed by read-only C static arrays (spinners_data.h) for 0ms startup
;;;; and zero Scheme heap allocation until a turn actually starts.

(import (chicken base)
        (chicken foreign)
        (chicken random)
        (chicken string))

(foreign-declare "#include \"spinners_data.h\"")

(define *min-spinner-interval-ms* 40)

(define spinner-count
  (foreign-lambda* int () "C_return(collar_spinner_count);"))

(define spinner-name-at
  (foreign-lambda* c-string ((int idx))
    "C_return((idx >= 0 && idx < collar_spinner_count) ? collar_spinners[idx].name : NULL);"))

(define spinner-interval-at
  (foreign-lambda* int ((int idx))
    "C_return((idx >= 0 && idx < collar_spinner_count) ? collar_spinners[idx].interval_ms : 80);"))

(define spinner-frame-count-at
  (foreign-lambda* int ((int idx))
    "C_return((idx >= 0 && idx < collar_spinner_count) ? collar_spinners[idx].frame_count : 0);"))

(define spinner-frame-at
  (foreign-lambda* c-string ((int idx) (int f))
    "if (idx >= 0 && idx < collar_spinner_count && f >= 0 && f < collar_spinners[idx].frame_count)
         C_return(collar_spinners[idx].frames[f]);
     C_return(NULL);"))

(define sfw-label-count
  (foreign-lambda* int () "C_return(collar_sfw_label_count);"))

(define nsfw-label-count
  (foreign-lambda* int () "C_return(collar_nsfw_label_count);"))

(define sfw-label-at
  (foreign-lambda* c-string ((int idx))
    "C_return((idx >= 0 && idx < collar_sfw_label_count) ? collar_sfw_labels[idx] : NULL);"))

(define nsfw-label-at
  (foreign-lambda* c-string ((int idx))
    "C_return((idx >= 0 && idx < collar_nsfw_label_count) ? collar_nsfw_labels[idx] : NULL);"))

;; Seed PRNG once lazily (only when picking random spinner/label)
(define *spinner-prng-seeded?* #f)
(define (spinner-rand-int n)
  (unless *spinner-prng-seeded?*
    (set! *spinner-prng-seeded?* #t)
    (set-pseudo-random-seed!
     (string-append (number->string (now-ms)) ":" (number->string (sys-getpid)))))
  (if (<= n 1) 0 (pseudo-random-integer n)))

;; Find spinner index by exact name (binary search on sorted table).
(define (spinner-find-index name)
  (let loop ((lo 0) (hi (- (spinner-count) 1)))
    (if (> lo hi)
        #f
        (let* ((mid (quotient (+ lo hi) 2))
               (cur (spinner-name-at mid)))
          (cond
            ((string=? cur name) mid)
            ((string<? cur name) (loop (+ mid 1) hi))
            (else (loop lo (- mid 1))))))))

;; Return list of all spinner names (sorted).
(define (spinner-all-names)
  (let ((n (spinner-count)))
    (let loop ((i (- n 1)) (acc '()))
      (if (< i 0) acc (loop (- i 1) (cons (spinner-name-at i) acc))))))

;; How a spinner is paced: every step-th frame, each for interval ms, so that no frame
;; is drawn for less than *min-spinner-interval-ms*. -> (values interval step)
;; Matches paceSpinner() in ../pi-agent/extensions/spinner-lab/spinner-catalog.ts.
(define (spinner-pace idx)
  (let* ((raw-int (spinner-interval-at idx))
         (interval (if (or (not (integer? raw-int)) (<= raw-int 0))
                       *min-spinner-interval-ms*
                       raw-int))
         (step (if (>= interval *min-spinner-interval-ms*)
                   1
                   (inexact->exact (ceiling (/ *min-spinner-interval-ms* interval))))))
    (values (* interval step) step)))

;; Materialize a paced spinner: (cons interval-ms frame-vector).
(define (spinner-load-paced idx)
  (receive (interval step) (spinner-pace idx)
    (let ((fc (spinner-frame-count-at idx)))
      (let loop ((i 0) (acc '()))
        (if (>= i fc)
            (cons interval (list->vector (reverse acc)))
            (loop (+ i step) (cons (spinner-frame-at idx i) acc)))))))

;; The frame a paced spinner shows ms into its run, so a preview keeps its pace.
(define (spinner-frame-at-ms idx ms)
  (receive (interval step) (spinner-pace idx)
    (let ((shown (quotient (+ (spinner-frame-count-at idx) step -1) step)))
      (spinner-frame-at idx (* step (modulo (quotient ms interval) (max 1 shown)))))))

;; Preview first `max-n` frames joined by two spaces (for the spinner picker).
(define (spinner-preview idx #!optional (max-n 6))
  (let ((fc (min max-n (spinner-frame-count-at idx))))
    (let loop ((i 0) (acc '()))
      (if (>= i fc)
          (str-join (reverse acc) "  ")
          (loop (+ i 1) (cons (spinner-frame-at idx i) acc))))))

;;; Thinking labels
(define (thinking-label-total nsfw?)
  (+ (sfw-label-count) (if nsfw? (nsfw-label-count) 0)))

(define (thinking-label-at idx nsfw?)
  (let* ((sc (sfw-label-count))
         (total (thinking-label-total nsfw?))
         (raw (cond
                ((< idx 0) "Thinking...")
                ((< idx sc) (sfw-label-at idx))
                ((and nsfw? (< (- idx sc) (nsfw-label-count)))
                 (nsfw-label-at (- idx sc)))
                (else "Thinking..."))))
    (if (str-contains? raw "{total}")
        (str-replace-all raw "{total}" (number->string total))
        raw)))

(define (thinking-all-labels nsfw?)
  (let ((total (thinking-label-total nsfw?)))
    (let loop ((i (- total 1)) (acc '()))
      (if (< i 0) acc (loop (- i 1) (cons (thinking-label-at i nsfw?) acc))))))

;; The label the config names, or any one.
(define (spinner-label cfg)
  (let ((lbl (cfg-spinner-label cfg)) (nsfw? (cfg-nsfw cfg)))
    (if (or (not lbl) (string=? lbl "random") (string=? lbl "__random__"))
        (thinking-label-at (spinner-rand-int (thinking-label-total nsfw?)) nsfw?)
        lbl)))

;; Rotate active spinner & label according to config ("random" shuffles).
;; Returns (values interval-ms frames-vec label-string).
(define (spinner-rotate cfg)
  (let* ((sp-cfg (cfg-spinner cfg))
         (idx (if (or (not sp-cfg) (string=? sp-cfg "random") (string=? sp-cfg "__random__"))
                  (spinner-rand-int (spinner-count))
                  (or (spinner-find-index sp-cfg)
                      (spinner-find-index "dots2")
                      0)))
         (paced (spinner-load-paced idx)))
    (values (car paced) (cdr paced) (spinner-label cfg))))

;;; What was being done, once it is done: "Reading the file..." -> "Read the file"

;; #f: a word that is not a verb, or a label that has none
(define *past-forms*
  '(("beginning" . "began") ("being" . "was") ("bending" . "bent") ("binding" . "bound") ("biting" . "bit")
    ("blowing" . "blew") ("breaking" . "broke") ("breeding" . "bred") ("bringing" . "brought")
    ("building" . "built") ("buying" . "bought") ("catching" . "caught") ("choosing" . "chose")
    ("coming" . "came") ("cumming" . "came") ("becoming" . "became") ("cutting" . "cut") ("digging" . "dug")
    ("doing" . "did") ("drawing" . "drew") ("driving" . "drove") ("feeding" . "fed") ("feeling" . "felt")
    ("fighting" . "fought") ("finding" . "found") ("forgetting" . "forgot") ("gatekeeping" . "gatekept") ("getting" . "got")
    ("giving" . "gave") ("going" . "went") ("grinding" . "ground") ("having" . "had") ("hiding" . "hid")
    ("hitting" . "hit") ("holding" . "held") ("keeping" . "kept") ("kneeling" . "knelt") ("knowing" . "knew")
    ("leading" . "led") ("leaving" . "left") ("letting" . "let") ("losing" . "lost") ("lying" . "lay")
    ("making" . "made") ("meeting" . "met") ("overriding" . "overrode") ("overthinking" . "overthought")
    ("overwriting" . "overwrote") ("paying" . "paid") ("putting" . "put") ("quitting" . "quit")
    ("reading" . "read") ("rebuilding" . "rebuilt") ("redoing" . "redid") ("rereading" . "reread")
    ("resetting" . "reset") ("rethinking" . "rethought") ("rewriting" . "rewrote") ("running" . "ran")
    ("saying" . "said") ("seeing" . "saw") ("seeking" . "sought") ("selling" . "sold") ("sending" . "sent")
    ("setting" . "set") ("shedding" . "shed") ("shooting" . "shot") ("shutting" . "shut") ("sitting" . "sat")
    ("speaking" . "spoke") ("speedrunning" . "speedran") ("spending" . "spent") ("spinning" . "spun") ("splitting" . "split")
    ("standing" . "stood") ("stealing" . "stole") ("sticking" . "stuck") ("taking" . "took")
    ("teaching" . "taught") ("telling" . "told") ("thinking" . "thought") ("throwing" . "threw")
    ("troubleshooting" . "troubleshot") ("understanding" . "understood") ("undoing" . "undid")
    ("wearing" . "wore") ("weaving" . "wove") ("winning" . "won") ("writing" . "wrote")
    ("anything" . #f) ("ceiling" . #f) ("during" . #f) ("evening" . #f) ("everything" . #f)
    ("morning" . #f) ("nothing" . #f) ("pending" . #f) ("something" . #f)
    ("aftercare and autoscaling" . #f) ("breaking change: everything" . #f)
    ("breathless from refactoring" . #f) ("catnip-assisted debugging" . #f)
    ("dynamic programming (and the other dp)" . #f) ("programming socks on" . #f)))

;; -> the word in the past tense, or #f if it is not a verb in -ing.
(define (past-word w)
  (let* ((n (string-length w))
         (hyphen (str-last-index-of w "-"))
         (at (if hyphen (+ hyphen 1) 0))
         (verb (string-downcase (substring w at n)))
         (known (assoc verb *past-forms*))
         (vowel? (lambda (c) (memv c '(#\a #\e #\i #\o #\u)))))
    (cond
      (known
       (and (cdr known)
            (string-append (substring w 0 at)
                           (if (char-upper-case? (string-ref w at))
                               (string (char-upcase (string-ref (cdr known) 0)))
                               (substring (cdr known) 0 1))
                           (substring (cdr known) 1 (string-length (cdr known))))))
      ((not (str-suffix? "ing" verb)) #f)
      (else
       (let ((stem (reverse (string->list (substring verb 0 (- (string-length verb) 3))))))
         (cond
           ((null? stem) (string-append (substring w 0 (- n 3)) "ed"))                 ; Zeno-ing
           ((not (any (lambda (c) (or (vowel? c) (eqv? c #\y))) stem)) #f)              ; string
           ((and (eqv? (car stem) #\y) (pair? (cdr stem)) (not (vowel? (cadr stem))))
            (string-append (substring w 0 (- n 4)) "ied"))
           ((eqv? (car stem) #\e) (string-append (substring w 0 (- n 3)) "d"))
           (else (string-append (substring w 0 (- n 3)) "ed"))))))))

;; The verb is one of the first `reach` words, as in "Rubber ducking". One that "and" joins
;; to it changes too.
(define (past-tense s reach)
  (let* ((s (if (str-suffix? "..." s) (substring s 0 (- (string-length s) 3)) s))
         (known (assoc (string-downcase s) *past-forms*)))
    (if (and known (not (cdr known)))
        s
        (let loop ((ws (string-split s " ")) (left reach) (prev #f) (out '()))
          (if (null? ws)
              (str-join (reverse out) " ")
              (let ((past (and (if (eq? left 'found) (string=? prev "and") (> left 0)) (past-word (car ws)))))
                (loop (cdr ws)
                      (cond (past 'found) ((number? left) (- left 1)) (else left))
                      (car ws)
                      (cons (or past (car ws)) out))))))))
