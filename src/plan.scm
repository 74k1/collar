;;;; plan.scm — Autolith-inspired durable S-expression workspace plans
;;;; (with KB :requires/:verify/:receipt) and verification-gated autonomous goals.

(import (chicken base)
        (chicken file)
        (chicken format)
        (chicken pathname)
        (chicken port)
        (chicken process-context)
        (chicken string)
        (srfi 4))

;;; ---------------------------------------------------------------------------
;;; Durable workspace plan (.collar/plan.sexp)
;;; ---------------------------------------------------------------------------

(define (plan-file-path)
  (or (get-environment-variable "COLLAR_PLAN")
      (make-pathname (list (current-directory) ".collar") "plan.sexp")))

(define (plan-load)
  (let ((form (read-sexp-file (plan-file-path))))
    (if (and (pair? form) (eq? (car form) 'plan-v1))
        (let ((steps (sexp-ref (cdr form) 'steps '())))
          (if (list? steps) steps '()))
        '())))

(define (plan-save! steps)
  (let* ((path (plan-file-path))
         (dir (pathname-directory path)))
    (when dir (mkdir-p-mode! dir #o755))
    (write-file-atomic!
     path
     (call-with-output-string
       (lambda (out)
         (display "(plan-v1\n" out)
         (fprintf out "  (updated . ~A)\n" (now-epoch))
         (display "  (steps . (" out)
         (for-each (lambda (s) (display "\n    " out) (write s out)) steps)
         (display ")))\n" out)))
     #o644)))

(define (plan-summary-pill)
  (let ((steps (plan-load)))
    (if (null? steps)
        #f
        (let ((done (length (filter (lambda (s) (eq? (sexp-ref s 'status 'pending) 'done)) steps)))
              (tot (length steps)))
          (string-append "plan " (number->string done) "/" (number->string tot))))))

;; Run a short shell verification command (60s cap). Returns (cons exit-code output-str).
(define (run-verify-shell-cmd cmd)
  (let* ((argv (list (or (get-environment-variable "COLLAR_BASH_BIN") (sys-default-bash)) "-lc" cmd))
         (proc (proc-spawn argv '() #t #f)))
    (if (not proc)
        (cons 127 "failed to spawn verification shell")
        (let ((pid (vector-ref proc 0))
              (fd (vector-ref proc 1))
              (deadline (+ (now-ms) 60000))
              (fds (make-s32vector 1 0))
              (evs (make-s32vector 1 POLLIN))
              (revs (make-s32vector 1 0)))
          (let loop ((chunks '()) (open? #t))
            (when (>= (now-ms) deadline)
              (proc-kill-group! pid SIGTERM)
              (proc-kill-group! pid SIGKILL))
            (let ((next-chunks chunks)
                  (still-open? open?))
              (when open?
                (let drain ()
                  (let ((c (fd-read-nb fd 8192)))
                    (cond
                      ((not c) (fd-close! fd) (set! still-open? #f))
                      ((string=? c "") #f)
                      (else (set! next-chunks (cons c next-chunks)) (drain))))))
              (let ((code (proc-wait-nb pid)))
                (if (and code (not still-open?))
                    (cons code (apply string-append (reverse next-chunks)))
                    (begin
                      (if still-open?
                          (begin (s32vector-set! fds 0 fd) (sys-poll fds evs revs 1 100))
                          (sys-poll fds evs revs 0 50))
                      (loop next-chunks still-open?))))))))))

(define (plan-check-kb-patterns patterns)
  (let loop ((ps patterns) (receipts '()))
    (if (null? ps)
        (cons #t (reverse receipts))
        (let ((hits (kb-query-matches (car ps))))
          (if (null? hits)
              (cons #f (car ps))
              (loop (cdr ps)
                    (cons (list (sexp-ref (caar hits) 'id "?")
                                (sexp-ref (caar hits) 'prop '()))
                          receipts)))))))

(define (plan-next-id steps)
  (let loop ((n (+ (length steps) 1)))
    (let ((cand (string-append "s" (number->string n))))
      (if (any (lambda (s) (equal? (sexp-ref s 'id "") cand)) steps)
          (loop (+ n 1))
          cand))))

(define (plan-usage)
  (display
   (string-append
    "Usage:\n"
    "  collar plan add '<text>' [--id ID] [--requires '<kb-sexp>'] [--verify-kb '<kb-sexp>'] [--verify-cmd '<cmd>']\n"
    "  collar plan start <id>\n"
    "  collar plan done <id>\n"
    "  collar plan show\n"
    "  collar plan clear\n")))

(define (plan-main args)
  (if (null? args)
      (begin (plan-usage) 1)
      (let ((cmd (car args))
            (rest (cdr args)))
        (cond
          ((string=? cmd "add")
           (if (null? rest)
               (begin (fprintf (current-error-port) "plan add: missing step text\n") 1)
               (let ((text (car rest)) (id #f) (reqs '()) (vkb #f) (vcmd #f))
                 (let loop ((xs (cdr rest)))
                   (when (pair? xs)
                     (cond
                       ((and (string=? (car xs) "--id") (pair? (cdr xs)))
                        (set! id (cadr xs)) (loop (cddr xs)))
                       ((and (string=? (car xs) "--requires") (pair? (cdr xs)))
                        (let ((p (kb-read-sexp-arg (cadr xs))))
                          (unless (kb-valid-prop? p)
                            (fprintf (current-error-port) "plan add: invalid --requires sexp\n") (exit 1))
                          (set! reqs (cons p reqs)))
                        (loop (cddr xs)))
                       ((and (string=? (car xs) "--verify-kb") (pair? (cdr xs)))
                        (let ((p (kb-read-sexp-arg (cadr xs))))
                          (unless (kb-valid-prop? p)
                            (fprintf (current-error-port) "plan add: invalid --verify-kb sexp\n") (exit 1))
                          (set! vkb p))
                        (loop (cddr xs)))
                       ((and (string=? (car xs) "--verify-cmd") (pair? (cdr xs)))
                        (set! vcmd (cadr xs)) (loop (cddr xs)))
                       (else (loop (cdr xs))))))
                 (let* ((steps (plan-load))
                        (sid (or id (plan-next-id steps)))
                        (entry `((id . ,sid) (text . ,text) (status . pending)
                                 (requires . ,(reverse reqs))
                                 (verify-kb . ,vkb) (verify-cmd . ,vcmd)
                                 (receipt . #f)))
                        (steps2 (append (filter (lambda (s) (not (equal? (sexp-ref s 'id "") sid))) steps)
                                        (list entry))))
                   (plan-save! steps2)
                   (printf "added step ~A: ~A\n" sid text)
                   0))))
          ((or (string=? cmd "start") (string=? cmd "done"))
           (if (null? rest)
               (begin (fprintf (current-error-port) "plan ~A: missing step id\n" cmd) 1)
               (let* ((sid (car rest))
                      (steps (plan-load))
                      (target (find (lambda (s) (equal? (sexp-ref s 'id "") sid)) steps)))
                 (if (not target)
                     (begin (fprintf (current-error-port) "plan ~A: step not found: ~A\n" cmd sid) 1)
                     (if (string=? cmd "start")
                         (let* ((reqs (sexp-ref target 'requires '()))
                                (chk (plan-check-kb-patterns reqs)))
                           (if (not (car chk))
                               (begin
                                 (fprintf (current-error-port)
                                          "plan start: prerequisite KB fact missing: ~S\n" (cdr chk))
                                 2)
                               (let ((steps2
                                      (map (lambda (s)
                                             (if (equal? (sexp-ref s 'id "") sid)
                                                 (cons '(status . doing)
                                                       (filter (lambda (p) (not (eq? (car p) 'status))) s))
                                                 s))
                                           steps)))
                                 (plan-save! steps2)
                                 (printf "started ~A\n" sid)
                                 0)))
                         ;; done: evaluate verify-kb and verify-cmd, record receipt
                         (let* ((vkb (sexp-ref target 'verify-kb #f))
                                (vcmd (sexp-ref target 'verify-cmd #f))
                                (kb-chk (if vkb (plan-check-kb-patterns (list vkb)) (cons #t '())))
                                (cmd-chk (if (and (car kb-chk) vcmd) (run-verify-shell-cmd vcmd) (cons 0 ""))))
                           (cond
                             ((not (car kb-chk))
                              (fprintf (current-error-port)
                                       "plan done: KB verification failed for ~S\n" (cdr kb-chk))
                              2)
                             ((not (= (car cmd-chk) 0))
                              (fprintf (current-error-port)
                                       "plan done: shell verification failed (exit ~A):\n~A\n"
                                       (car cmd-chk) (cdr cmd-chk))
                              2)
                             (else
                              (let* ((receipt `((verified-at . ,(now-epoch))
                                                (kb . ,(cdr kb-chk))
                                                (cmd-exit . ,(car cmd-chk))))
                                     (steps2
                                      (map (lambda (s)
                                             (if (equal? (sexp-ref s 'id "") sid)
                                                 (cons '(status . done)
                                                       (cons (cons 'receipt receipt)
                                                             (filter (lambda (p)
                                                                       (and (not (eq? (car p) 'status))
                                                                            (not (eq? (car p) 'receipt))))
                                                                     s)))
                                                 s))
                                           steps)))
                                (plan-save! steps2)
                                (printf "completed ~A (receipt: ~S)\n" sid receipt)
                                0)))))))))
          ((string=? cmd "show")
           (let ((steps (plan-load)))
             (if (null? steps)
                 (begin (display "(no plan)\n") 0)
                 (begin
                   (for-each
                    (lambda (s)
                      (let ((st (sexp-ref s 'status 'pending)))
                        (printf "  ~A [~A] ~A~A\n"
                                (case st ((done) "✓") ((doing) "●") (else "○"))
                                (sexp-ref s 'id "?")
                                (sexp-ref s 'text "")
                                (if (sexp-ref s 'receipt #f) " (verified)" ""))))
                    steps)
                   0))))
          ((string=? cmd "clear")
           (when (file-exists? (plan-file-path)) (delete-file (plan-file-path)))
           (display "plan cleared\n")
           0)
          (else (plan-usage) 1)))))

;;; ---------------------------------------------------------------------------
;;; Verification-gated autonomous goals ($COLLAR_SESSION/goal.sexp or .collar/goal.sexp)
;;; ---------------------------------------------------------------------------

(define (goal-file-path #!optional (session-dir #f))
  (let ((sd (or session-dir (get-environment-variable "COLLAR_SESSION"))))
    (if (and sd (> (string-length sd) 0))
        (make-pathname sd "goal.sexp")
        (make-pathname (list (current-directory) ".collar") "goal.sexp"))))

(define (goal-load #!optional (session-dir #f))
  (let* ((p1 (goal-file-path session-dir))
         (p2 (make-pathname (list (current-directory) ".collar") "goal.sexp"))
         (form (or (read-sexp-file p1) (and (not (string=? p1 p2)) (read-sexp-file p2)))))
    (if (and (pair? form) (eq? (car form) 'goal-v1))
        (cdr form)
        #f)))

(define (goal-save! path goal-alist)
  (let ((dir (pathname-directory path)))
    (when dir (mkdir-p-mode! dir #o700))
    (write-file-atomic!
     path
     (call-with-output-string
       (lambda (out)
         (write (cons 'goal-v1 goal-alist) out)
         (newline out)))
     #o600)))

(define (goal-summary-pill #!optional (session-dir #f))
  (let ((g (goal-load session-dir)))
    (if (and g (eq? (sexp-ref g 'status 'inactive) 'active))
        (string-append "goal "
                       (number->string (sexp-ref g 'attempts 0)) "/"
                       (number->string (sexp-ref g 'max-turns 10)))
        #f)))

;; Called by agent loop when the model replies without a tool call.
;; Returns: 'none | (list 'passed receipt) | (list 'continue prompt delay-sec) | (list 'exhausted msg)
(define (goal-verify-and-advance! #!optional (session-dir #f))
  (let* ((p1 (goal-file-path session-dir))
         (p2 (make-pathname (list (current-directory) ".collar") "goal.sexp"))
         (path (if (file-exists? p1) p1 (if (file-exists? p2) p2 p1)))
         (g (goal-load session-dir)))
    (if (or (not g) (not (eq? (sexp-ref g 'status 'inactive) 'active)))
        'none
        (let* ((obj (sexp-ref g 'objective ""))
               (vcmd (sexp-ref g 'verify-cmd #f))
               (vkb (sexp-ref g 'verify-kb #f))
               (max-t (sexp-ref g 'max-turns 10))
               (attempts (sexp-ref g 'attempts 0))
               (interval (sexp-ref g 'interval 0))
               (kb-ok? (if vkb (car (plan-check-kb-patterns (list vkb))) #t))
               (cmd-res (if (and kb-ok? vcmd) (run-verify-shell-cmd vcmd) (cons 0 "")))
               (cmd-ok? (= (car cmd-res) 0)))
          (cond
            ((and kb-ok? cmd-ok?)
             (let ((rcpt (string-append "Goal verified after " (number->string (+ attempts 1)) " check(s).")))
               (goal-save! path
                           (cons '(status . verified)
                                 (cons (cons 'receipt rcpt)
                                       (filter (lambda (p) (and (not (eq? (car p) 'status))
                                                                (not (eq? (car p) 'receipt))))
                                               g))))
               (list 'passed rcpt)))
            ((>= (+ attempts 1) max-t)
             (let ((msg (string-append "Goal verification exhausted (" (number->string max-t) " attempts).")))
               (goal-save! path
                           (cons '(status . exhausted)
                                 (cons (cons 'attempts (+ attempts 1))
                                       (filter (lambda (p) (and (not (eq? (car p) 'status))
                                                                (not (eq? (car p) 'attempts))))
                                               g))))
               (list 'exhausted msg)))
            (else
             (let* ((next-att (+ attempts 1))
                    (reason (if (not kb-ok?)
                                (string-append "KB verification pattern unsatisfied: "
                                               (call-with-output-string (lambda (o) (write vkb o))))
                                (string-append "Verification command exited " (number->string (car cmd-res))
                                               ":\n" (truncate-to-width (str-trim (cdr cmd-res)) 2000 "…"))))
                    (cont-prompt
                     (string-append
                      "[goal check " (number->string next-att) "/" (number->string max-t) " FAILED]\n"
                      "Objective: " obj "\n"
                      reason "\n"
                      "Continue working until verification passes.")))
               (goal-save! path
                           (cons (cons 'attempts next-att)
                                 (filter (lambda (p) (not (eq? (car p) 'attempts))) g)))
               (list 'continue cont-prompt interval))))))))

(define (goal-usage)
  (display
   (string-append
    "Usage:\n"
    "  collar goal set --objective '<text>' [--verify '<shell-cmd>'] [--verify-kb '<sexp>'] [--max-turns N] [--interval SEC]\n"
    "  collar goal status\n"
    "  collar goal clear\n")))

(define (goal-main args)
  (if (null? args)
      (begin (goal-usage) 1)
      (let ((cmd (car args))
            (rest (cdr args)))
        (cond
          ((string=? cmd "set")
           (let ((obj #f) (vcmd #f) (vkb #f) (max-t 10) (interval 0))
             (let loop ((xs rest))
               (when (pair? xs)
                 (cond
                   ((and (string=? (car xs) "--objective") (pair? (cdr xs)))
                    (set! obj (cadr xs)) (loop (cddr xs)))
                   ((and (string=? (car xs) "--verify") (pair? (cdr xs)))
                    (set! vcmd (cadr xs)) (loop (cddr xs)))
                   ((and (string=? (car xs) "--verify-kb") (pair? (cdr xs)))
                    (let ((p (kb-read-sexp-arg (cadr xs))))
                      (unless (kb-valid-prop? p)
                        (fprintf (current-error-port) "goal set: invalid --verify-kb sexp\n") (exit 1))
                      (set! vkb p))
                    (loop (cddr xs)))
                   ((and (string=? (car xs) "--max-turns") (pair? (cdr xs)))
                    (set! max-t (max 1 (or (string->number (cadr xs)) 10))) (loop (cddr xs)))
                   ((and (string=? (car xs) "--interval") (pair? (cdr xs)))
                    (set! interval (max 0 (or (string->number (cadr xs)) 0))) (loop (cddr xs)))
                   (else (loop (cdr xs))))))
             (if (not obj)
                 (begin (fprintf (current-error-port) "goal set: --objective is required\n") 1)
                 (let ((path (goal-file-path)))
                   (goal-save! path
                               `((objective . ,obj)
                                 (verify-cmd . ,vcmd)
                                 (verify-kb . ,vkb)
                                 (max-turns . ,max-t)
                                 (attempts . 0)
                                 (interval . ,interval)
                                 (status . active)
                                 (receipt . #f)
                                 (created . ,(now-epoch))))
                   (printf "goal set: ~A (max-turns=~A, interval=~As)\n" obj max-t interval)
                   0))))
          ((string=? cmd "status")
           (let ((g (goal-load)))
             (if (not g)
                 (begin (display "(no goal)\n") 0)
                 (begin
                   (printf "status: ~A\nobjective: ~A\nattempts: ~A/~A\ninterval: ~As\n"
                           (sexp-ref g 'status '?)
                           (sexp-ref g 'objective "")
                           (sexp-ref g 'attempts 0)
                           (sexp-ref g 'max-turns 10)
                           (sexp-ref g 'interval 0))
                   (when (sexp-ref g 'verify-cmd #f)
                     (printf "verify-cmd: ~A\n" (sexp-ref g 'verify-cmd #f)))
                   (when (sexp-ref g 'verify-kb #f)
                     (printf "verify-kb: ~S\n" (sexp-ref g 'verify-kb #f)))
                   (when (sexp-ref g 'receipt #f)
                     (printf "receipt: ~A\n" (sexp-ref g 'receipt #f)))
                   0))))
          ((string=? cmd "clear")
           (let ((p1 (goal-file-path))
                 (p2 (make-pathname (list (current-directory) ".collar") "goal.sexp")))
             (when (file-exists? p1) (delete-file p1))
             (when (file-exists? p2) (delete-file p2))
             (display "goal cleared\n")
             0))
          (else (goal-usage) 1)))))
