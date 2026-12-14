;;;; secret.scm — collar secret NAME: a value the model can use and does not see.
;;;;
;;;; The model runs `collar secret NAME` through its shell. That command has no terminal
;;;; and can ask no one, so it leaves a request in the session and waits. The fullscreen
;;;; interface, which does hold the terminal, asks you with a masked prompt. What you
;;;; type is written to $COLLAR_SESSION/secrets/NAME (0600 in a 0700 directory), and
;;;; every later command of the session finds it in its environment as $NAME.
;;;;
;;;; The value does not enter the conversation: the request carries the name only, and
;;;; what commands print is searched for the value before the model, the screen or a
;;;; log gets it. That is a filter, not a vault. A command can still read the variable
;;;; and send it anywhere, or print it in another form. Do not hand over what the
;;;; model's commands must not be able to use.

(import (chicken base)
        (chicken file)
        (chicken format)
        (chicken pathname)
        (chicken process-context)
        (chicken string))

(define (secrets-dir session) (make-pathname session "secrets"))
(define (asks-dir session) (make-pathname session "ask"))

;; A name a shell can hold a value under.
(define (secret-name? s)
  (and (string? s)
       (> (string-length s) 0)
       (<= (string-length s) 64)
       (let ((c0 (string-ref s 0)))
         (or (char-alphabetic? c0) (char=? c0 #\_)))
       (let loop ((i 1))
         (or (= i (string-length s))
             (let ((c (string-ref s i)))
               (and (or (char-alphabetic? c) (char-numeric? c) (char=? c #\_))
                    (< (char->integer c) 128)
                    (loop (+ i 1))))))))

;; A name collar will put into the environment of commands: not one the harness, the
;; shell or the loader gives a meaning to.
(define (secret-allowed-name? s)
  (and (secret-name? s)
       (not (str-prefix? "COLLAR_" s))
       (not (str-prefix? "LD_" s))
       (not (member s '("PATH" "HOME" "SHELL" "USER" "TERM" "IFS" "ENV" "BASH_ENV" "PS4" "PROMPT_COMMAND")))))

;; ((name . value) ...) of a session. Read again only when the directory has changed.
(define *secrets-memo* #f)

(define (secrets-read session)
  (let* ((dir (secrets-dir session))
         (stamp (file-mtime-ms dir)))
    (cond
      ((not stamp) '())
      ((and *secrets-memo* (equal? (car *secrets-memo*) (cons session stamp)))
       (cdr *secrets-memo*))
      (else
       (let ((found (filter-map
                     (lambda (name)
                       (and (secret-allowed-name? name)
                            (let ((v (handle-exceptions _ #f (read-file-string (make-pathname dir name)))))
                              (and v (> (string-length v) 0) (cons name v)))))
                     (handle-exceptions _ '() (directory dir)))))
         (set! *secrets-memo* (cons (cons session stamp) found))
         found)))))

(define (secret-store! session name value)
  (let ((dir (secrets-dir session)))
    (and (mkdir-p-mode! dir #o700)
         (handle-exceptions _ #f
           (begin (write-file-atomic! (make-pathname dir name) value #o600) #t)))))

;; The text with every value of four characters or more replaced by its name.
(define (secrets-redact text secrets)
  (let loop ((ss secrets) (t text))
    (cond
      ((null? ss) t)
      ((< (string-length (cdar ss)) 4) (loop (cdr ss) t))
      (else (loop (cdr ss) (str-replace-all t (cdar ss) (string-append "[secret " (caar ss) "]")))))))

(define (secret-fail status msg)
  (fprintf (current-error-port) "collar: secret: ~A\n" msg)
  status)

;; collar secret [-f] [-t seconds] NAME [why ...]
;; Exit 0 once the value is stored (or already was, without -f), 1 if you refused or
;; no answer came in time, 2 if it was misused.
(define (secret-main args)
  (let parse ((xs args) (again? #f) (limit-s 300))
    (cond
      ((and (pair? xs) (string=? (car xs) "-f")) (parse (cdr xs) #t limit-s))
      ((and (pair? xs) (pair? (cdr xs)) (string=? (car xs) "-t"))
       (let ((s (string->number (cadr xs))))
         (if (and s (exact? s) (> s 0)) (parse (cddr xs) again? s) (secret-fail 2 "-t takes a number of seconds"))))
      ((null? xs)
       (secret-fail 2 "usage: collar secret [-f] [-t seconds] NAME [why]"))
      ((not (secret-allowed-name? (car xs)))
       (secret-fail 2 (string-append "not a name a secret can have: " (car xs))))
      (else
       (let* ((name (car xs))
              (why (str-join (cdr xs) " "))
              (session (get-environment-variable "COLLAR_SESSION"))
              (ui (get-environment-variable "COLLAR_UI")))
         (cond
           ((not (and session (> (string-length session) 0)))
            (secret-fail 2 "not inside a session"))
           ((and (not again?) (assoc name (secrets-read session))) 0)
           ((not (equal? ui "1"))
            (secret-fail 1 "there is no one to ask: this is not the fullscreen interface"))
           (else
            (let* ((dir (asks-dir session))
                   (base (make-pathname dir (number->string (sys-getpid))))
                   (req (string-append base ".req"))
                   (done (string-append base ".done"))
                   (deadline (+ (now-ms) (* limit-s 1000))))
              (if (not (and (mkdir-p-mode! dir #o700)
                            (handle-exceptions _ #f
                              (begin (write-file-atomic! req (string-append name "\n" why "\n") #o600) #t))))
                  (secret-fail 1 "could not leave the request")
                  (let wait ()
                    (cond
                      ((file-exists? done)
                       (let ((answer (str-trim (or (handle-exceptions _ #f (read-file-string done)) ""))))
                         (handle-exceptions _ #f (delete-file done))
                         (if (string=? answer "ok") 0 (secret-fail 1 "refused"))))
                      ((>= (now-ms) deadline)
                       (handle-exceptions _ #f (delete-file req))
                       (secret-fail 1 "no answer"))
                      (else (sleep-ms 100) (wait)))))))))))))
