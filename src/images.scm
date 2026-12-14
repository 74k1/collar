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

;; The content of a user message that carries images, in the provider's own form.
;; images: ((media-type . base64) ...)
(define (user-content-with-images proto text images)
  (define (data-url im) (string-append "data:" (car im) ";base64," (cdr im)))
  (list->vector
   (case proto
     ((anthropic claude-code)
      (append (map (lambda (im)
                     `(("type" . "image")
                       ("source" . (("type" . "base64") ("media_type" . ,(car im)) ("data" . ,(cdr im))))))
                   images)
              (list `(("type" . "text") ("text" . ,text)))))
     ((openai-responses codex)
      (cons `(("type" . "input_text") ("text" . ,text))
            (map (lambda (im) `(("type" . "input_image") ("image_url" . ,(data-url im)))) images)))
     (else
      (cons `(("type" . "text") ("text" . ,text))
            (map (lambda (im) `(("type" . "image_url") ("image_url" . (("url" . ,(data-url im)))))) images))))))
