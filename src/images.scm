;;;; images.scm — an image in a message: which files are images, how large they are, and
;;;; the block each provider wants one in.
;;;;
;;;; An image goes into the transcript in the provider's native form, exactly as the
;;;; model itself would add one, so the model can remove it again when it is no longer
;;;; worth its tokens.

(import (chicken base)
        (chicken file)
        (chicken file posix)
        (chicken pathname)
        (chicken process-context)
        (chicken string))

(define *image-max-bytes* 5242880)      ; what providers take for one image, before base64

(define (image-media-type path)
  (let ((ext (string-downcase (or (pathname-extension path) ""))))
    (cond ((string=? ext "png") "image/png")
          ((or (string=? ext "jpg") (string=? ext "jpeg")) "image/jpeg")
          ((string=? ext "gif") "image/gif")
          ((string=? ext "webp") "image/webp")
          (else #f))))

;; What a terminal pastes when a file is dropped on it: one line that is a path, perhaps
;; in quotes, perhaps with its blanks escaped, perhaps a file:// URL.
;; -> the path if it names an image file that exists, else #f.
(define (pasted-image-path text)
  (let* ((t (str-trim text))
         (n (string-length t))
         (t (if (and (>= n 2)
                     (or (and (char=? (string-ref t 0) #\') (char=? (string-ref t (- n 1)) #\'))
                         (and (char=? (string-ref t 0) #\") (char=? (string-ref t (- n 1)) #\"))))
                (substring t 1 (- n 1))
                (str-replace-all t "\\ " " ")))
         (t (if (str-prefix? "file://" t) (url-decode (substring t 7)) t))
         (home (get-environment-variable "HOME"))
         (t (if (and home (str-prefix? "~/" t)) (string-append home (substring t 1)) t)))
    (and (> (string-length t) 0)
         (not (str-index-of t "\n"))
         (image-media-type t)
         (file-exists? t)
         (not (directory-exists? t))
         t)))

;; Width and height from the file's own first bytes: PNG, GIF, JPEG. -> (w . h) or #f.
(define (image-dimensions bytes)
  (let ((n (string-length bytes)))
    (define (b i) (char->integer (string-ref bytes i)))
    (define (be16 i) (+ (* 256 (b i)) (b (+ i 1))))
    (define (be32 i) (+ (* 65536 (be16 i)) (be16 (+ i 2))))
    (cond
      ((and (>= n 24) (= (b 0) #x89) (= (b 1) 80) (= (b 2) 78) (= (b 3) 71))
       (cons (be32 16) (be32 20)))
      ((and (>= n 10) (= (b 0) 71) (= (b 1) 73) (= (b 2) 70))
       (cons (+ (b 6) (* 256 (b 7))) (+ (b 8) (* 256 (b 9)))))
      ((and (>= n 4) (= (b 0) #xff) (= (b 1) #xd8))
       ;; walk the segments to the frame header
       (let loop ((i 2))
         (cond
           ((> (+ i 9) n) #f)
           ((not (= (b i) #xff)) #f)
           ((let ((m (b (+ i 1))))
              (and (>= m #xc0) (<= m #xcf) (not (= m #xc4)) (not (= m #xc8)) (not (= m #xcc))))
            (cons (be16 (+ i 7)) (be16 (+ i 5))))
           (else (loop (+ i 2 (be16 (+ i 2))))))))
      (else #f))))

(define (fmt-bytes n)
  (cond ((< n 1024) (string-append (number->string n) " B"))
        ((< n 1048576) (string-append (number->string (quotient (+ n 512) 1024)) " KB"))
        (else (string-append (number->string (/ (round (* 10 (/ n 1048576.0))) 10)) " MB"))))

;; Recover inline images when changing APIs. Never fetch a remote URL.
(define (item-images item)
  (define (image part)
    (let* ((source (or (json-alist-ref part "inlineData") (json-alist-ref part "source")))
           (mime (or (json-alist-ref source "mimeType") (json-alist-ref source "media_type")))
           (data (json-alist-ref source "data"))
           (link (json-alist-ref part "image_url"))
           (url (if (string? link) link (json-alist-ref link "url")))
           (cut (and (string? url) (str-prefix? "data:image/" url) (str-index-of url ";base64,"))))
      (cond (cut (cons (substring url 5 cut) (substring url (+ cut 8))))
            ((and (string? mime) (str-prefix? "image/" mime) (string? data)) (cons mime data))
            (else #f))))
  (let ((parts (or (json-alist-ref item "parts") (json-alist-ref item "content"))))
    (if (vector? parts) (filter-map image (vector->list parts)) '())))

;; The content of a user message that carries images, in the provider's own form.
;; images: ((media-type . base64) ...)
(define (user-content-with-images proto text images)
  (define (data-url im) (string-append "data:" (car im) ";base64," (cdr im)))
  (list->vector
   (case proto
     ((gemini)
      (cons `(("text" . ,text))
            (map (lambda (im) `(("inlineData" . (("mimeType" . ,(car im)) ("data" . ,(cdr im)))))) images)))
     ((anthropic claude-code)
      (append (map (lambda (im)
                     `(("type" . "image")
                       ("source" . (("type" . "base64") ("media_type" . ,(car im)) ("data" . ,(cdr im))))))
                   images)
              (list `(("type" . "text") ("text" . ,text)))))
     ((openai-responses codex grok)
      (cons `(("type" . "input_text") ("text" . ,text))
            (map (lambda (im) `(("type" . "input_image") ("image_url" . ,(data-url im)))) images)))
     (else
      (cons `(("type" . "text") ("text" . ,text))
            (map (lambda (im) `(("type" . "image_url") ("image_url" . (("url" . ,(data-url im)))))) images))))))

;;; An image in the terminal: the kitty graphics protocol with Unicode placeholders,
;;; which Ghostty and kitty draw. The image is sent once and placed as a box of cells;
;;; each cell of the box is then the character U+10EEEE, its foreground colour the
;;; image number, its row and column in combining marks. Those cells are text, so
;;; scrolling, resizing and the row painter need nothing of their own.

;; The first 30 marks of kitty's rowcolumn-diacritics.txt. All are in U+0300..U+036F,
;; which the width table counts as zero columns; they number the rows of a box.
(define *placeholder-marks*
  '#(#x0305 #x030D #x030E #x0310 #x0312 #x033D #x033E #x033F #x0346 #x034A
     #x034B #x034C #x0350 #x0351 #x0352 #x0357 #x035B #x0363 #x0364 #x0365
     #x0366 #x0367 #x0368 #x0369 #x036A #x036B #x036C #x036D #x036E #x036F))

(define *image-max-rows* (vector-length *placeholder-marks*))

;; The box an image of pw x ph pixels takes in cells of cw x ch pixels: its own size,
;; or smaller to fit max-cols x max-rows. The terminal fits the image into the box.
;; -> (cols . rows)
(define (image-box pw ph cw ch max-cols max-rows)
  (let* ((nc (max 1 (quotient (+ pw cw -1) cw)))
         (nr (max 1 (quotient (+ ph ch -1) ch)))
         (f (min 1 (/ max-cols nc) (/ max-rows nr))))
    (cons (max 1 (min max-cols (inexact->exact (round (* nc f)))))
          (max 1 (min max-rows (inexact->exact (round (* nr f))))))))

;; What each row of image `id` begins with.
(define (image-row-start id)
  (string-append "\x1b[38;2;" (number->string (quotient id 65536)) ";"
                 (number->string (modulo (quotient id 256) 256)) ";"
                 (number->string (modulo id 256)) "m" (utf8-encode-cp #x10EEEE)))

;; The rows of cells that show image `id` as a box of cols x rows. The first cell of a
;; row names its row and column; the cells after it continue the row.
(define (image-placeholder-rows id cols rows)
  (let ((start (image-row-start id))
        (cell (utf8-encode-cp #x10EEEE))
        (col0 (utf8-encode-cp (vector-ref *placeholder-marks* 0))))
    (let loop ((r (- rows 1)) (acc '()))
      (if (< r 0)
          acc
          (loop (- r 1)
                (cons (string-append start (utf8-encode-cp (vector-ref *placeholder-marks* r)) col0
                                     (str-repeat cell (- cols 1)) "\x1b[39m")
                      acc))))))

;; PNG bytes sent as image `id`, in chunks of 4096 base64 bytes. q=2: no answer.
(define (kitty-image-transmit id png)
  (let* ((b64 (base64-encode png))
         (n (string-length b64)))
    (let loop ((i 0) (acc '()))
      (let* ((j (min n (+ i 4096)))
             (chunk (string-append "\x1b_G"
                                   (if (= i 0) (string-append "a=t,f=100,t=d,i=" (number->string id) ",") "")
                                   "q=2,m=" (if (< j n) "1" "0") ";" (substring b64 i j) "\x1b\\")))
        (if (< j n)
            (loop j (cons chunk acc))
            (string-concat-rev (cons chunk acc)))))))

;; Image `id` placed as a box of cols x rows for placeholder cells to show. The same
;; image and placement number replace the box an earlier size had.
(define (kitty-image-place id cols rows)
  (string-append "\x1b_Ga=p,U=1,i=" (number->string id) ",p=1,c=" (number->string cols)
                 ",r=" (number->string rows) ",q=2\x1b\\"))

;; The file an image link in an answer names: a path, ~/path or file:// URL; a
;; relative path is from collar's directory, where commands run. #f for a URL.
(define (image-target-path target)
  (let ((home (get-environment-variable "HOME")))
    (cond ((str-prefix? "file://" target)
           (let ((p (url-decode (substring target 7))))
             (and (str-prefix? "/" p) p)))
          ((str-index-of target "://" 0) #f)
          ((and home (str-prefix? "~/" target)) (string-append home (substring target 1)))
          ((str-prefix? "/" target) target)
          (else (make-pathname (current-directory) target)))))
