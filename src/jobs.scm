;;;; jobs.scm — collar bg | jobs | send | wait | kill: commands that outlive the call that started them.
;;;;
;;;; A job is a directory, <state>/jobs/<n>:
;;;;   cmd         the command, as given
;;;;   session     the session that started it, if one did
;;;;   pid         its process group
;;;;   log         what it printed, stdout and stderr together
;;;;   rc          its exit status; the file appears when the command ends
;;;;   wake        there if the job wakes its session when it ends; holds the -m note
;;;;   wake-after  there if that waits until the run of the model ends (-a)
;;;;
;;;; There is no daemon. The model runs these commands through its one shell.
;;;; You can run them from a terminal. Once a second the fullscreen interface wakes the model for
;;;; each job of its session that ended with a wake file; COLLAR_WAKE=1 in the model's shell
;;;; there gives every job one. Elsewhere nothing wakes the model: waiting is a command it
;;;; runs, with a timeout it chooses. The meter line only states what is so.

(import (chicken base)
        (chicken file)
        (chicken format)
        (chicken pathname)
        (chicken process-context)
        (chicken sort)
        (chicken string))

(define *job-keep-seconds* 604800)       ; a job that ended a week ago is forgotten

(define (jobs-dir)
  (make-pathname (collar-state-dir) "jobs"))

;; The session a command belongs to: set by the harness for everything its shell runs.
(define (jobs-session)
  (let ((s (get-environment-variable "COLLAR_SESSION")))
    (and s (> (string-length s) 0) s)))

(define (job-path id name)
  (make-pathname (make-pathname (jobs-dir) (number->string id)) name))

(define (job-ids)
  (let ((dir (jobs-dir)))
    (if (directory-exists? dir)
        (sort (filter-map (lambda (n) (let ((v (string->number n))) (and v (exact? v) (> v 0) v)))
                          (directory dir))
              <)
        '())))

(define (job-file-line path)
  (let ((s (handle-exceptions _ #f (read-file-string path))))
    (and s (str-trim s))))

;; #(id command pid state rc started ended session wake wake-after?); state: running | exited | lost.
;; A job is running while something holds its log, exited once rc exists, and lost if
;; neither is so (its supervisor was killed, or the machine went down).
;; wake is #f, or the -m note ("" if none) when the job wakes its session. wake-after? is
;; #t when `-a / --after` defers that until the active run finishes.
;; The supervisor writes rc before it lets go of the log, so the lock is looked at first:
;; rc read before it would miss a job that ends in between, and call it lost.
(define (job-read id)
  (let* ((rc-path (job-path id "rc"))
         (wake-path (job-path id "wake"))
         (wake-after-path (job-path id "wake-after"))
         (locked? (file-locked? (job-path id "log")))
         (rc (string->number (or (job-file-line rc-path) "")))
         (t0 (file-mtime-ms (job-path id "cmd")))
         (t1 (and rc (file-mtime-ms rc-path)))
         (wake (and (file-exists? wake-path) (or (job-file-line wake-path) "")))
         (wake-after? (and wake (file-exists? wake-after-path) #t)))
    (vector id
            (or (job-file-line (job-path id "cmd")) "")
            (string->number (or (job-file-line (job-path id "pid")) ""))
            (cond (rc 'exited)
                  (locked? 'running)
                  (else 'lost))
            rc
            (and t0 (quotient t0 1000))
            (and t1 (quotient t1 1000))
            (or (job-file-line (job-path id "session")) "")
            wake
            wake-after?)))

(define (job-id j)          (vector-ref j 0))
(define (job-command j)     (vector-ref j 1))
(define (job-pid j)         (vector-ref j 2))
(define (job-state j)       (vector-ref j 3))
(define (job-rc j)          (vector-ref j 4))
(define (job-started j)     (vector-ref j 5))
(define (job-ended j)       (vector-ref j 6))
(define (job-session j)     (vector-ref j 7))
(define (job-wake j)        (and (> (vector-length j) 8) (vector-ref j 8)))
(define (job-wake-after? j) (and (> (vector-length j) 9) (vector-ref j 9)))

;; Every job, or those of one session.
(define (jobs-list #!optional (session #f))
  (let ((all (map job-read (job-ids))))
    (if session
        (filter (lambda (j) (string=? (job-session j) session)) all)
        all)))

(define (job-state-string j)
  (case (job-state j)
    ((running) "running")
    ((exited) (string-append "exit " (number->string (job-rc j))))
    (else "lost")))

(define (job-seconds j now)
  (let ((t0 (job-started j)))
    (if t0 (max 0 (- (or (job-ended j) now) t0)) 0)))

(define (jobs-forget-old! now)
  (for-each
   (lambda (j)
     (when (and (not (eq? (job-state j) 'running))
                (> (- now (or (job-ended j) (job-started j) now)) *job-keep-seconds*))
       (handle-exceptions _ #f
         (delete-directory (make-pathname (jobs-dir) (number->string (job-id j))) #t))))
   (jobs-list)))

;; The sandbox can write to the shared jobs directory, but not to other sessions.
(define (job-input id session)
  (make-pathname (or session (collar-state-dir)) (string-append "job-" (number->string id) ".in")))

;; A word as a shell would have to be given it, for showing an argument list as one line.
(define (shell-word w)
  (if (and (> (string-length w) 0)
           (let loop ((i 0))
             (or (= i (string-length w))
                 (let ((c (string-ref w i)))
                   (and (< (char->integer c) 128)
                        (or (char-alphabetic? c) (char-numeric? c)
                            (memv c '(#\_ #\- #\. #\/ #\: #\= #\+ #\, #\@ #\%)))
                        (loop (+ i 1)))))))
      w
      (string-append "'" (str-replace-all w "'" "'\\''") "'")))

;; Start `argv` as a job; `shown` is the line that `collar jobs` prints for it.
;; When `wake` is #t or a string, writes a 0600 `wake` marker so the owning TUI session
;; receives the job result once it exits; when `wake-after?` is #t, writes `wake-after`
;; to defer delivery until the active run completes.
(define (job-start! argv shown session #!optional (wake #f) (wake-after? #f) (input? #f))
  (let ((dir (jobs-dir)))
    (and (mkdir-p-mode! dir #o700)
         (begin
           (jobs-forget-old! (now-epoch))
           (let claim ((id (+ 1 (list-max (job-ids) 0))) (tries 0))
             (cond
               ((> tries 64) #f)
               ((not (mkdir-new! (make-pathname dir (number->string id)))) (claim (+ id 1) (+ tries 1)))
               (else
                (write-file-atomic! (job-path id "cmd") (string-append shown "\n") #o600)
                (write-file-atomic! (job-path id "session") (string-append (or session "") "\n") #o600)
                (when wake
                  (write-file-atomic! (job-path id "wake")
                                      (string-append (if (string? wake) wake "") "\n")
                                      #o600)
                  (when wake-after?
                    (write-file-atomic! (job-path id "wake-after") "1\n" #o600)))
                (let* ((input (and input? (job-input id session)))
                       (created? (and input (sys-mkfifo! input)))
                       (pid (and (or (not input) created?)
                                 (proc-spawn-detached argv (job-path id "log") (job-path id "rc") input))))
                  (if pid
                      (begin (write-file-atomic! (job-path id "pid") (string-append (number->string pid) "\n") #o600)
                             id)
                      (begin (when created? (delete-file* input))
                             (write-file-atomic! (job-path id "rc") "127\n" #o600)
                             #f))))))))))

;;; What the meter line and the screen say about a session's jobs. Each reader ('meter,
;;; 'screen) is told once that a job ended, and only about jobs that ended while this
;;; process ran.

(define *jobs-since* (now-epoch))
(define *jobs-told* '())

(define (jobs-status session who)                  ; -> (running-count . newly-ended-jobs)
  (let loop ((js (jobs-list session)) (running 0) (ended '()))
    (if (null? js)
        (cons running (reverse ended))
        (let* ((j (car js))
               (key (cons who (job-id j))))
          (cond
            ((eq? (job-state j) 'running) (loop (cdr js) (+ running 1) ended))
            ((and (eq? (job-state j) 'exited)
                  (>= (or (job-ended j) 0) *jobs-since*)
                  (not (member key *jobs-told*)))
             (set! *jobs-told* (cons key *jobs-told*))
             (loop (cdr js) running (cons j ended)))
            (else (loop (cdr js) running ended)))))))

;; " | jobs: 2 running, #3 exit 0", or "" when there is nothing to say.
(define (jobs-meter-note session)
  (let* ((st (jobs-status session 'meter))
         (parts (append (if (> (car st) 0) (list (string-append (number->string (car st)) " running")) '())
                        (map (lambda (j) (string-append "#" (number->string (job-id j)) " " (job-state-string j)))
                             (cdr st)))))
    (if (null? parts) "" (string-append " | jobs: " (str-join parts ", ")))))

;;; Job commands.

(define (jobs-fail msg)
  (fprintf (current-error-port) "collar: ~A\n" msg)
  2)

(define (job-number arg)
  (let ((n (string->number (if (str-prefix? "#" arg) (substring arg 1) arg))))
    (and (exact-integer? n) (> n 0) n)))

;; collar bg [-i] [-a|--after] [-m <note>] [--] <command...>: start it, print its number, return at once.
;; Any other word that starts with - is a mistake, not a command: a command that does follows --.
;; The job wakes its session when it ends if COLLAR_WAKE is 1 (the model's shell in the fullscreen
;; interface) or -a or -m is given: at once if the session is idle, else with the next command
;; result, or with -a / --after when the run ends. -m <note> goes with the wake.
;; One word is a command line, and the shell runs it. Several words are a program and its
;; arguments, and they are run as they are: no shell reads them a second time, so
;; `collar bg sh -c 'a && b'` keeps its quotes, as it would after nohup(1) or timeout(1).
(define (bg-main args)
  (let parse ((xs args) (wake (and (equal? (get-environment-variable "COLLAR_WAKE") "1") "")) (after? #f) (input? #f))
    (cond
      ((and (pair? xs) (string=? (car xs) "--"))
       (bg-launch (cdr xs) wake after? input?))
      ((and (pair? xs) (string=? (car xs) "-i"))
       (parse (cdr xs) wake after? #t))
      ((and (pair? xs) (or (string=? (car xs) "-a") (string=? (car xs) "--after")))
       (parse (cdr xs) (or wake "") #t input?))
      ((and (pair? xs) (or (string=? (car xs) "-m") (string=? (car xs) "--message")))
       (if (pair? (cdr xs))
           (parse (cddr xs) (cadr xs) after? input?)
           (jobs-fail "bg: -m takes a note")))
      ((and (pair? xs) (str-prefix? "-" (car xs)))
       (jobs-fail "usage: collar bg [-i] [-a|--after] [-m <note>] [--] <command>"))
      (else
       (bg-launch xs wake after? input?)))))

(define (bg-launch words wake after? input?)
  (if (or (null? words) (string=? (str-trim (str-join words " ")) ""))
      (jobs-fail "usage: collar bg [-i] [-a|--after] [-m <note>] [--] <command>")
      (let* ((one? (null? (cdr words)))
             (shell (or (get-environment-variable "COLLAR_SHELL") (current-shell)))
             (argv (if one? (shell-command-argv shell (car words)) words))
             (shown (if one? (str-trim (car words)) (str-join (map shell-word words) " ")))
             (id (handle-exceptions _ #f (job-start! argv shown (jobs-session) wake after? input?))))
        (if id
            (begin (print id) 0)
            (begin (fprintf (current-error-port) "collar: bg: could not start the job\n") 1)))))

;; Keep each send to one atomic FIFO write, even if several clients share a job.
(define (send-main args)
  (let ((id (and (= (length args) 1) (job-number (car args))))
        (limit (foreign-value "PIPE_BUF" int)))
    (cond
      ((not id) (jobs-fail "usage: collar send <n>"))
      ((not (eq? (job-state (job-read id)) 'running)) (jobs-fail "send: job is not running"))
      (else
       (let ((data (read-string (+ limit 1))))
         (sys-ignore-sigpipe!)
         (cond ((or (eof-object? data) (zero? (string-length data))) (jobs-fail "send: no input"))
               ((> (string-length data) limit) (jobs-fail (format "send: limit is ~A bytes" limit)))
               ((sys-write-fifo-nb! (job-input id (jobs-session)) data) 0)
               (else (jobs-fail "send: cannot write to this job"))))))))

;; collar jobs [-a] [--json]: number, state, how long it ran or has run, command.
;; Inside a session, that session's jobs; -a, or outside one, all of them. Exit 1 when there are none.
(define (jobs-main args)
  (let* ((js (jobs-list (and (not (member "-a" args)) (jobs-session))))
         (now (now-epoch))
         (json? (member "--json" args)))
    (for-each
     (lambda (j)
       (print
        (if json?
            (json->string
             `(("id" . ,(job-id j))
               ("state" . ,(symbol->string (job-state j)))
               ("exit" . ,(or (job-rc j) 'null))
               ("pid" . ,(or (job-pid j) 'null))
               ("started" . ,(or (job-started j) 'null))
               ("ended" . ,(or (job-ended j) 'null))
               ("command" . ,(job-command j))
               ("session" . ,(job-session j))
               ("wake" . ,(or (job-wake j) #f))
               ("wake_after" . ,(if (job-wake-after? j) #t #f))
               ("log" . ,(job-path (job-id j) "log"))))
            (str-join (list (number->string (job-id j))
                            (job-state-string j)
                            (fmt-duration (job-seconds j now))
                            (str-replace-all (job-command j) "\n" " "))
                      "\t"))))
     js)
    (if (null? js) 1 0)))

;; collar wait [-t seconds] [-m text] [n...]: return when the jobs named have ended; with none
;; named, the session's jobs. Exit status: 0 if all ended with 0, else that of the first
;; that did not; 124 when the time ran out first.
(define (wait-main args)
  (let parse ((xs args) (limit #f) (ids '()) (match #f))
    (cond
      ((and (pair? xs) (string=? (car xs) "-t"))
       (let ((s (and (pair? (cdr xs)) (string->number (cadr xs)))))
         (if (and (real? s) (finite? s) (>= s 0))
             (parse (cddr xs) s ids match)
             (jobs-fail "wait: -t takes a number of seconds"))))
      ((and (pair? xs) (string=? (car xs) "-m"))
       (if (and (pair? (cdr xs)) (positive? (string-length (cadr xs))))
           (parse (cddr xs) limit ids (cadr xs))
           (jobs-fail "wait: -m takes nonempty text")))
      ((pair? xs)
       (let ((n (job-number (car xs))))
         (if n (parse (cdr xs) limit (cons n ids) match) (jobs-fail (string-append "wait: not a job number: " (car xs))))))
      (else
       (let* ((ids (if (null? ids) (map job-id (jobs-list (jobs-session))) (reverse ids)))
              (logs (and match (map (lambda (id) (cons id -1)) ids)))
              (missing (filter (lambda (id) (not (file-exists? (job-path id "cmd")))) ids))
              (deadline (and limit (+ (now-ms) (inexact->exact (round (* limit 1000)))))))
         ;; Logs are append-only. Do not reread an idle job on every poll.
         (define (matched? entry)
           (let* ((path (job-path (car entry) "log"))
                  (size (handle-exceptions _ #f (file-size path))))
             (and size (> size (cdr entry))
                  (begin (set-cdr! entry size)
                         (str-contains? (or (file-tail path (min size 262144)) "") match)))))
         (if (pair? missing)
             (jobs-fail (string-append "wait: no job " (number->string (car missing))))
             (let poll ()
               (let ((js (map job-read ids)))
                 (cond
                   ((and match (find matched? logs)) => (lambda (entry) (print (car entry)) 0))
                   ((not (any (lambda (j) (eq? (job-state j) 'running)) js))
                    (let ((bad (find (lambda (j) (not (eqv? (job-rc j) 0))) js)))
                      (cond (match 1) (bad (or (job-rc bad) 255)) (else 0))))
                   ((and deadline (>= (now-ms) deadline)) 124)
                   (else (sleep-ms 100) (poll)))))))))))

(define (signal-number name)
  (let ((s (if (str-prefix? "SIG" name) (substring name 3) name)))
    (cond ((string=? s "TERM") SIGTERM)
          ((string=? s "KILL") SIGKILL)
          ((string=? s "INT") SIGINT)
          ((string=? s "HUP") SIGHUP)
          (else (let ((n (string->number s))) (and n (exact? n) (> n 0) (< n 65) n))))))

(define (job-signal! j sig)
  (let ((pid (job-pid j)))
    (and (eq? (job-state j) 'running)
         (integer? pid) (exact? pid) (< 1 pid 2147483648)
         (zero? (proc-kill-group! pid sig)))))

;; collar kill [-s signal] <n...>: signal the job's whole process group. Exit 1 if one was not running.
(define (kill-main args)
  (let parse ((xs args) (sig SIGTERM) (ids '()))
    (cond
      ((and (pair? xs) (string=? (car xs) "-s"))
       (let ((n (and (pair? (cdr xs)) (signal-number (cadr xs)))))
         (if n (parse (cddr xs) n ids) (jobs-fail "kill: -s takes TERM, KILL, INT, HUP or a number"))))
      ((pair? xs)
       (let ((n (job-number (car xs))))
         (if n (parse (cdr xs) sig (cons n ids)) (jobs-fail (string-append "kill: not a job number: " (car xs))))))
      ((null? ids) (jobs-fail "usage: collar kill [-s signal] <n>..."))
      (else
       (let loop ((ids (reverse ids)) (status 0))
         (if (null? ids)
             status
             (let ((j (job-read (car ids))))
               (if (job-signal! j sig)
                   (loop (cdr ids) status)
                   (loop (cdr ids) 1)))))))))
