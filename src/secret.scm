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
        (chicken sort)
        (chicken string)
        (srfi 4))

(define (secrets-dir session) (make-pathname session "secrets"))
(define (asks-dir session) (make-pathname session "ask"))

(define *ask-request-limit* 16384)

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

(define *secret-usage* "usage: collar secret [-f] [-t seconds] NAME [why]")
(define *ask-usage* "usage: collar ask [-t seconds] question ['label: description' ...]")

;; Exit 0 once the value is stored (or already was, without -f), 1 if you refused or
;; no answer came in time, 2 if it was misused.
(define (secret-main args)
  (let parse ((xs args) (again? #f) (limit-s 300))
    (cond
      ((and (pair? xs) (string=? (car xs) "-f")) (parse (cdr xs) #t limit-s))
      ((and (pair? xs) (pair? (cdr xs)) (string=? (car xs) "-t"))
       (let ((s (string->number (cadr xs))))
         (if (and s (exact? s) (> s 0)) (parse (cddr xs) again? s) (secret-fail 2 "-t takes a number of seconds"))))
      ((null? xs) (secret-fail 2 *secret-usage*))
      ((member (car xs) '("-h" "--help"))
       (print *secret-usage*)
       (print "Ask for a masked value. Later commands receive it as $NAME.")
       (print "Use -f to replace a stored value. The default timeout is 300 seconds.")
       0)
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
           ((> (+ (string-length name) (string-length why) 2) *ask-request-limit*)
            (secret-fail 2 "request is too long"))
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

;;; ---------------------------------------------------------------------------
;;; collar askpass — zero-disk-persistence 0600 FIFO prompt for SUDO_ASKPASS &
;;; SSH_ASKPASS (works locally with `sudo -A` and remotely via `ssh` pipes).
;;; ---------------------------------------------------------------------------

;; Ensure $COLLAR_SESSION/askpass exists (0700). Bakes literal session & binary
;; paths so `sudo -A` with `Defaults env_reset` still reaches the active TUI.
(define (ensure-askpass-wrapper! session-dir)
  (let ((path (make-pathname session-dir "askpass"))
        (self (self-exe-path)))
    (unless (file-exists? path)
      (mkdir-p-mode! session-dir #o700)
      (let ((script (string-append
                     "#!/bin/sh\n"
                     "export COLLAR_SESSION=" (shell-word session-dir) "\n"
                     "export COLLAR_UI=1\n"
                     "exec " (shell-word self) " askpass \"$@\"\n")))
        (handle-exceptions _ #f (write-file-atomic! path script #o700))))
    path))

(define (question-options lines)
  (and (pair? lines) (<= (length lines) 10)
       (not (any (lambda (s) (or (string=? (str-trim s) "")
                                (not (string=? s (terminal-label s))))) lines))
       (let loop ((xs (cdr lines)) (out '()))
         (if (null? xs) (reverse out)
             (let* ((s (car xs)) (i (str-index-of s ": "))
                    (label (str-trim (if i (substring s 0 i) s)))
                    (desc (if i (str-trim (substring s (+ i 2))) "")))
               (and (not (string=? label "")) (not (assoc label out))
                    (loop (cdr xs) (cons (cons label desc) out))))))))

;; Both commands open the FIFO before publishing the request. Only askpass
;; takes a password. An ordinary answer is part of the command's output.
(define (prompt-main name args)
  (define password? (string=? name "askpass"))
  (define (fail status msg)
    (fprintf (current-error-port) "collar: ~A: ~A\n" name msg)
    status)
  (define (wait-answer fd deadline)
    (let ((fds (make-s32vector 1 fd)) (evs (make-s32vector 1 POLLIN)) (revs (make-s32vector 1 0)))
      (let loop ((buf ""))
        (let* ((left (- deadline (now-ms)))
               (rc (if (> left 0) (sys-poll fds evs revs 1 left) 0)))
          (cond
            ((zero? rc) (fail 1 "timed out"))
            ((= rc -2) (loop buf))
            ((< rc 0) (fail 1 "poll failed"))
            (else
             (let* ((chunk (fd-read-nb fd 4096))
                    (s (and chunk (string-append buf chunk)))
                    (end (and s (str-index-of s "\n"))))
               (cond ((or (not s) (> (string-length s) *ask-request-limit*)) (fail 1 "invalid answer"))
                     ((not end) (loop s))
                     ((not (str-prefix? "1" s)) (fail 1 "cancelled"))
                     (else (print (substring s 1 end)) (flush-output) 0)))))))))
  (let* ((timed? (and (pair? args) (string=? (car args) "-t") (pair? (cdr args))))
         (limit (if timed? (string->number (cadr args)) (if password? 120 300)))
         (xs (if timed? (cddr args) args))
         (prompt (str-trim (str-join xs (if password? " " "\n"))))
         (session (nonempty-env "COLLAR_SESSION")))
    (cond
      ((not (and (integer? limit) (exact? limit) (<= 1 limit 3600)))
       (fail 2 "-t takes 1 to 3600 seconds"))
      ((and (not password?) (pair? xs) (member (car xs) '("-h" "--help")))
       (print *ask-usage*)
       (print "Give up to nine options. The selected label or written answer goes to stdout.")
       (print "The default timeout is 300 seconds. For credentials, use collar secret.")
       0)
      ((> (+ (string-length prompt) 1) *ask-request-limit*) (fail 2 "prompt is too long"))
      ((not (or password? (question-options xs))) (fail 2 *ask-usage*))
      ((not session) (fail 1 "not inside a collar session"))
      ((not (equal? (get-environment-variable "COLLAR_UI") "1")) (fail 1 "requires the fullscreen interface"))
      (else
       (let* ((dir (asks-dir session))
              (base (make-pathname dir (string-append (number->string (sys-getpid)) "-" (number->string (now-ms)))))
              (fifo (string-append base ".fifo"))
              (req (string-append base (if password? ".askpass" ".question"))))
         (if (not (and (mkdir-p-mode! dir #o700) (sys-mkfifo! fifo)))
             (fail 1 "could not create FIFO")
             (let* ((fd (sys-open-rd-nb fifo))
                    (status (cond ((< fd 0) (fail 1 "could not open FIFO"))
                                  ((not (handle-exceptions _ #f
                                          (write-file-atomic! req (string-append prompt "\n") #o600) #t))
                                   (fail 1 "could not write request"))
                                  (else (wait-answer fd (+ (now-ms) (* limit 1000)))))))
               (when (>= fd 0) (fd-close! fd))
               (handle-exceptions _ #f (delete-file req))
               (handle-exceptions _ #f (delete-file fifo))
               status)))))))

;;; ---------------------------------------------------------------------------
;;; Outbound Egress Secret Scanner & Gate
;;; ---------------------------------------------------------------------------

;; True for local/loopback API endpoints where egress scanning is unnecessary. Only the
;; host counts: http://localhost.example.com and http://127.0.0.1@example.com are not local.
(define (local-url? url)
  (and (string? url)
       (let* ((u (string-downcase (str-trim url)))
              (sep (str-index-of u "://")))
         (or (str-prefix? "cli://" u)
             (and sep
                  (member (substring u 0 sep) '("http" "https"))
                  (let* ((rest (substring u (+ sep 3)))
                         (end (let scan ((i 0))
                                (if (or (= i (string-length rest)) (memv (string-ref rest i) '(#\/ #\? #\#)))
                                    i
                                    (scan (+ i 1)))))
                         (authority (substring rest 0 end))
                         (at (str-last-index-of authority "@"))
                         (hostport (if at (substring authority (+ at 1)) authority))
                         (host (if (str-prefix? "[" hostport)
                                   (let ((rb (str-index-of hostport "]")))
                                     (and rb (substring hostport 0 (+ rb 1))))
                                   (let ((colon (str-index-of hostport ":")))
                                     (if colon (substring hostport 0 colon) hostport)))))
                    (and host
                         (or (member host '("localhost" "[::1]" "0.0.0.0"))
                             (loopback-ipv4? host))
                         #t)))))))

;; 127.x.y.z, written as four decimal numbers of at most three digits each.
(define (loopback-ipv4? host)
  (let loop ((i 0) (start 0) (parts '()))
    (cond
      ((or (= i (string-length host)) (char=? (string-ref host i) #\.))
       (let* ((part (substring host start i))
              (n (and (<= 1 (string-length part) 3)
                      (not (any (lambda (c) (not (char-numeric? c))) (string->list part)))
                      (string->number part))))
         (cond
           ((not (and n (<= n 255))) #f)
           ((< i (string-length host)) (loop (+ i 1) (+ i 1) (cons n parts)))
           (else (let ((parts (reverse (cons n parts))))
                   (and (= (length parts) 4) (= (car parts) 127)))))))
      (else (loop (+ i 1) start parts)))))

(define (egress-mask-value s)
  (let ((n (string-length s)))
    (cond
      ((str-prefix? "-----BEGIN " s)
       (let ((nl (str-index-of s "\n")))
         (if nl (substring s 0 nl) "-----BEGIN PRIVATE KEY-----")))
      ((>= n 16)
       (string-append (substring s 0 6) "…" (substring s (- n 4))))
      ((>= n 6)
       (string-append (substring s 0 3) "…"))
      (else "…"))))

(define (egress-token-char? c)
  (or (char-alphabetic? c)
      (char-numeric? c)
      (memv c '(#\_ #\- #\. #\+ #\/ #\=))))

(define (egress-upper-alnum? c)
  (or (and (char>=? c #\A) (char<=? c #\Z))
      (and (char>=? c #\0) (char<=? c #\9))))

(define (egress-word-boundary-before? text pos)
  (or (= pos 0)
      (let ((c (string-ref text (- pos 1))))
        (not (or (char-alphabetic? c) (char-numeric? c) (char=? c #\_))))))

(define (egress-placeholder? v)
  (let ((lo (string-downcase v)))
    (or (< (string-length v) 8)
        (str-prefix? "$" v)
        (str-prefix? "[redacted" lo)
        (str-prefix? "[secret" lo)
        (str-contains? lo "example")
        (str-contains? lo "changeme")
        (str-contains? lo "placeholder")
        (str-contains? lo "your_")
        (str-contains? lo "your-")
        (str-contains? lo "dummy")
        (str-contains? lo "xxxx")
        (str-contains? lo "****")
        ;; Reject strings made of a single repeated char
        (let ((c0 (string-ref v 0)))
          (let loop ((i 1))
            (or (= i (string-length v))
                (and (char=? (string-ref v i) c0) (loop (+ i 1)))))))))

(define *egress-prefix-rules*
  '(("sk-ant-"          24 "Anthropic API key")
    ("sk-or-"           24 "OpenRouter API key")
    ("sk-proj-"         24 "OpenAI API key")
    ("sk_live_"         20 "Stripe live key")
    ("rk_live_"         20 "Stripe live key")
    ("ghp_"             32 "GitHub token")
    ("gho_"             32 "GitHub token")
    ("ghu_"             32 "GitHub token")
    ("ghs_"             32 "GitHub token")
    ("ghr_"             32 "GitHub token")
    ("github_pat_"      32 "GitHub PAT")
    ("glpat-"           20 "GitLab PAT")
    ("xoxb-"            24 "Slack token")
    ("xoxp-"            24 "Slack token")
    ("xoxa-"            24 "Slack token")
    ("xoxr-"            24 "Slack token")
    ("AGE-SECRET-KEY-1" 40 "age secret key")
    ("npm_"             36 "npm token")
    ("AIza"             35 "Google API key")))

(define *egress-env-key-hints*
  '("_SECRET" "_TOKEN" "_PASSWORD" "_PASSWD" "_API_KEY" "_APIKEY"
    "_PRIVATE_KEY" "_ACCESS_KEY" "AUTH_TOKEN" "CLIENT_SECRET" "API_SECRET"))

;; Finding vector: #(kind label masked raw)
;; kind: 'own | 'pattern
(define (ef-kind f)   (vector-ref f 0))
(define (ef-label f)  (vector-ref f 1))
(define (ef-masked f) (vector-ref f 2))
(define (ef-raw f)    (vector-ref f 3))

(define (egress-scan-own text own-secrets)
  (let loop ((ss own-secrets) (seen '()) (acc '()))
    (if (null? ss)
        (reverse acc)
        (let* ((lbl (caar ss))
               (val (cdar ss)))
          (if (and (string? val) (>= (string-length val) 8)
                   (not (member val seen))
                   (str-contains? text val))
              (loop (cdr ss) (cons val seen)
                    (cons (vector 'own (string-append "own " lbl) (egress-mask-value val) val) acc))
              (loop (cdr ss) seen acc))))))

(define (egress-scan-patterns text #!optional (allowed-vals '()))
  (let ((len (string-length text))
        (seen (append allowed-vals '()))
        (acc '()))
    (define (record! label raw)
      (when (and (string? raw) (> (string-length raw) 0)
                 (not (member raw seen))
                 (or (str-prefix? "-----BEGIN " raw) (not (egress-placeholder? raw))))
        (set! seen (cons raw seen))
        (set! acc (cons (vector 'pattern label (egress-mask-value raw) raw) acc))))
    ;; 1. PEM private keys
    (let pem-loop ((pos 0))
      (let ((start (str-index-of text "-----BEGIN " pos)))
        (when start
          (let ((hdr-end (str-index-of text "PRIVATE KEY-----" start)))
            (if (and hdr-end (< (- hdr-end start) 48))
                (let* ((end-tag (str-index-of text "-----END " (+ hdr-end 16)))
                       (end-fin (and end-tag (str-index-of text "-----" (+ end-tag 9)))))
                  (if end-fin
                      (let ((block (substring text start (+ end-fin 5))))
                        (record! "PEM private key" block)
                        (pem-loop (+ end-fin 5)))
                      (pem-loop (+ start 11))))
                (pem-loop (+ start 11)))))))
    ;; 2. High-confidence token prefixes
    (for-each
     (lambda (rule)
       (let ((pfx (car rule))
             (min-len (cadr rule))
             (label (caddr rule)))
         (let p-loop ((pos 0))
           (let ((idx (str-index-of text pfx pos)))
             (when idx
               (if (egress-word-boundary-before? text idx)
                   (let scan ((j (+ idx (string-length pfx))))
                     (if (and (< j len) (egress-token-char? (string-ref text j)))
                         (scan (+ j 1))
                         (let ((tok (substring text idx j)))
                           (when (>= (string-length tok) min-len)
                             (record! label tok))
                           (p-loop j))))
                   (p-loop (+ idx 1))))))))
     *egress-prefix-rules*)
    ;; 3. AWS AKIA access key IDs (AKIA + 16 uppercase alphanumeric)
    (let aws-loop ((pos 0))
      (let ((idx (str-index-of text "AKIA" pos)))
        (when idx
          (if (and (egress-word-boundary-before? text idx)
                   (<= (+ idx 20) len)
                   (let chk ((k 4))
                     (or (= k 20)
                         (and (egress-upper-alnum? (string-ref text (+ idx k)))
                              (chk (+ k 1)))))
                   (or (= (+ idx 20) len)
                       (not (egress-token-char? (string-ref text (+ idx 20))))))
              (begin
                (record! "AWS access key" (substring text idx (+ idx 20)))
                (aws-loop (+ idx 20)))
              (aws-loop (+ idx 4))))))
    ;; 4. .env / shell secret assignments (KEY=value)
    (for-each
     (lambda (line)
       (let* ((t0 (str-trim line))
              (t (if (str-prefix? "export " t0) (str-trim (substring t0 7)) t0))
              (eq-pos (str-index-of t "=")))
         (when (and eq-pos (> eq-pos 2) (< eq-pos 64))
           (let* ((key (str-trim (substring t 0 eq-pos)))
                  (val-raw (str-trim (substring t (+ eq-pos 1))))
                  (val (cond
                         ((and (>= (string-length val-raw) 2)
                               (or (and (char=? (string-ref val-raw 0) #\")
                                        (char=? (string-ref val-raw (- (string-length val-raw) 1)) #\"))
                                   (and (char=? (string-ref val-raw 0) #\')
                                        (char=? (string-ref val-raw (- (string-length val-raw) 1)) #\'))))
                          (substring val-raw 1 (- (string-length val-raw) 1)))
                         (else
                          ;; Trim trailing inline comment or space
                          (let ((sp (or (str-index-of val-raw " ") (str-index-of val-raw "\t"))))
                            (if sp (substring val-raw 0 sp) val-raw))))))
             (when (and (secret-name? key)
                        (>= (string-length val) 12)
                        (not (str-contains? val " "))
                        (any (lambda (hint) (str-contains? key hint)) *egress-env-key-hints*))
               (record! (string-append "env " key) val))))))
     (str-split-lines text))
    (reverse acc)))

(define (egress-redact text findings)
  (let ((sorted (sort findings (lambda (a b) (> (string-length (ef-raw a)) (string-length (ef-raw b)))))))
    (let loop ((fs sorted) (t text))
      (if (null? fs)
          t
          (let ((f (car fs)))
            (loop (cdr fs)
                  (str-replace-all t (ef-raw f) (string-append "[redacted: " (ef-label f) "]"))))))))
