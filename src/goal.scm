;;;; goal.scm — collar goal: run collar until a check passes.
;;;;
;;;; A goal is a check and a prompt. While the check fails, collar is run: first with the
;;;; prompt, then with what the check printed, always in the same session, and no more
;;;; often than a stated number of attempts.
;;;;
;;;; This is a loop around collar, not a mode inside it. The harness still ends a run
;;;; when the model stops calling its tool; what judges the result stands outside, as in
;;;; the Freehand paper. `until check; do collar -c -p ...; done` does the same without
;;;; the cap and without handing the check's output back.

(import (chicken base)
        (chicken format)
        (chicken pathname)
        (chicken process-context)
        (chicken string))

(define (goal-usage)
  (fprintf (current-error-port)
           "usage: collar goal [-n attempts] [-t seconds] <check> [options] -p <prompt>\n")
  2)

;; Run the check in the shell, for at most limit-s seconds. -> (exit-status . output)
(define (goal-check shell command limit-s)
  (let ((sj (shell-job-start! "goal" shell command limit-s '())))
    (let wait ()
      (if (shell-job-pump! sj)
          (cons (if (sj-timed-out? sj) 124 (or (sj-exit-code sj) 1))
                (shell-job-output-string sj))
          (begin (sleep-ms 20) (wait))))))

;; What the model is told when the check still fails.
(define (goal-failure-text command check)
  (let* ((out (str-trim (cdr check)))
         (len (string-length out))
         (tail (if (> len 2000) (string-append "…" (substring out (- len 2000))) out)))
    (string-append "The check `" command "` failed (exit " (number->string (car check)) ")"
                   (if (string=? tail "") "." (string-append ":\n" tail))
                   "\nContinue until it passes.")))

;; The same arguments with another prompt: the one after -p is replaced, or one is added.
(define (goal-with-prompt args text)
  (let loop ((xs args) (acc '()) (done? #f))
    (cond
      ((null? xs) (if done? (reverse acc) (append (reverse acc) (list "-p" text))))
      ((and (pair? (cdr xs)) (or (string=? (car xs) "-p") (string=? (car xs) "--print")))
       (loop (cddr xs) (cons text (cons "-p" acc)) #t))
      (else (loop (cdr xs) (cons (car xs) acc) done?)))))

(define (goal-main args)
  (let parse ((xs args) (attempts 10) (limit-s 600))
    (cond
      ((and (pair? xs) (pair? (cdr xs)) (string=? (car xs) "-n"))
       (let ((n (string->number (cadr xs))))
         (if (and n (exact? n) (> n 0)) (parse (cddr xs) n limit-s) (goal-usage))))
      ((and (pair? xs) (pair? (cdr xs)) (string=? (car xs) "-t"))
       (let ((s (string->number (cadr xs))))
         (if (and s (exact? s) (> s 0)) (parse (cddr xs) attempts s) (goal-usage))))
      ((or (null? xs) (str-prefix? "-" (car xs)))
       (goal-usage))
      ((not (or (member "-p" (cdr xs)) (member "--print" (cdr xs)) (stdin-piped?)))
       (goal-usage))
      (else
       (let* ((command (car xs))
              (rest (cdr xs))
              (shell (cfg-shell (load-config '())))
              (id (string-append "s-" (number->string (now-epoch)) "-" (number->string (sys-getpid))))
              (dir (make-pathname (sessions-root) id))
              (self (self-exe-path)))
         (let attempt ((n 1) (check (goal-check shell command limit-s)))
           (cond
             ((= (car check) 0) 0)
             ((> n attempts)
              (fprintf (current-error-port) "collar: goal: `~A` still fails after ~A attempts\n" command attempts)
              1)
             (else
              (when (> n 1)
                (fprintf (current-error-port) "collar: goal: attempt ~A of ~A: `~A` exited ~A\n"
                         n attempts command (car check)))
              (let ((status (proc-run-fg
                             (cons self (if (= n 1)
                                            (append (list "--session" dir) rest)
                                            (append (list "-c" id) (goal-with-prompt rest (goal-failure-text command check)))))
                             '())))
                (if (= status 0)
                    (attempt (+ n 1) (goal-check shell command limit-s))
                    (begin
                      (fprintf (current-error-port) "collar: goal: collar exited ~A\n" status)
                      status)))))))))))
