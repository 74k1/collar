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

;; Rotate active spinner & label according to config ("random" shuffles).
;; Returns (values interval-ms frames-vec label-string).
(define (spinner-rotate cfg)
  (let* ((sp-cfg (cfg-spinner cfg))
         (idx (if (or (not sp-cfg) (string=? sp-cfg "random") (string=? sp-cfg "__random__"))
                  (spinner-rand-int (spinner-count))
                  (or (spinner-find-index sp-cfg)
                      (spinner-find-index "dots2")
                      0)))
         (paced (spinner-load-paced idx))
         (lbl-cfg (cfg-spinner-label cfg))
         (nsfw? (cfg-nsfw cfg))
         (lbl (if (or (not lbl-cfg) (string=? lbl-cfg "random") (string=? lbl-cfg "__random__"))
                  (thinking-label-at (spinner-rand-int (thinking-label-total nsfw?)) nsfw?)
                  lbl-cfg)))
    (values (car paced) (cdr paced) lbl)))
