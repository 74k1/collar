;;;; kb.scm — Autolith-inspired persistent S-expression symbolic memory &
;;;; stratified forward-chaining Horn/Datalog inference engine.
;;;;
;;;; Storage:
;;;;   Workspace: .scsh/kb.sexp (override via SCSH_KB)
;;;;   Global:    ${XDG_DATA_HOME:-~/.local/share}/scsh/kb.sexp
;;;; All files are parsed via data-only `read` (never `eval`) and validated.

(import (chicken base)
        (chicken file)
        (chicken format)
        (chicken pathname)
        (chicken port)
        (chicken process-context)
        (chicken string))

(define *kb-max-fixpoint-iters* 64)
(define *kb-max-derived-facts*  2048)

(define (kb-workspace-path)
  (or (get-environment-variable "SCSH_KB")
      (make-pathname (list (current-directory) ".scsh") "kb.sexp")))

(define (kb-global-path)
  (make-pathname (scsh-data-dir) "kb.sexp"))

;;; Data structures:
;;;   (kb-v1 (facts . (...)) (rules . (...)) (notes . (...)))
;;;   fact: ((id . "f1") (prop . (pred a b)) (basis . observation) (source . "...") (premises . ()) (rule . #f) (time . 0))
;;;   rule: ((id . "r1") (head . (p ?x ?z)) (body . ((p ?x ?y) (p ?y ?z))) (time . 0))
;;;   note: ((id . "n1") (text . "...") (refs . ()) (time . 0))

(define (kb-empty)
  '((facts . ()) (rules . ()) (notes . ())))

(define (kb-valid-prop? x)
  (and (pair? x) (symbol? (car x)) (list? x)))

(define (kb-load-file path)
  (let ((form (read-sexp-file path)))
    (if (and (pair? form) (eq? (car form) 'kb-v1))
        (let ((body (cdr form)))
          `((facts . ,(let ((fs (sexp-ref body 'facts '()))) (if (list? fs) fs '())))
            (rules . ,(let ((rs (sexp-ref body 'rules '()))) (if (list? rs) rs '())))
            (notes . ,(let ((ns (sexp-ref body 'notes '()))) (if (list? ns) ns '())))))
        (kb-empty))))

(define (kb-save-file! path kb)
  (let ((dir (pathname-directory path)))
    (when dir (mkdir-p-mode! dir #o755))
    (write-file-atomic!
     path
     (call-with-output-string
       (lambda (out)
         (display "(kb-v1\n" out)
         (display "  (facts . (" out)
         (for-each (lambda (f) (display "\n    " out) (write f out)) (sexp-ref kb 'facts '()))
         (display "))\n  (rules . (" out)
         (for-each (lambda (r) (display "\n    " out) (write r out)) (sexp-ref kb 'rules '()))
         (display "))\n  (notes . (" out)
         (for-each (lambda (n) (display "\n    " out) (write n out)) (sexp-ref kb 'notes '()))
         (display ")))\n" out)))
     #o644)))

(define (kb-load-merged)
  (let ((g (kb-load-file (kb-global-path)))
        (w (kb-load-file (kb-workspace-path))))
    `((facts . ,(append (sexp-ref g 'facts '()) (sexp-ref w 'facts '())))
      (rules . ,(append (sexp-ref g 'rules '()) (sexp-ref w 'rules '())))
      (notes . ,(append (sexp-ref g 'notes '()) (sexp-ref w 'notes '()))))))

;;; ---------------------------------------------------------------------------
;;; Logic variables, unification & stratified forward-chaining Datalog engine
;;; ---------------------------------------------------------------------------

(define (kb-var? x)
  (and (symbol? x)
       (let ((s (symbol->string x)))
         (and (> (string-length s) 1) (char=? (string-ref s 0) #\?)))))

(define (kb-subst term env)
  (cond
    ((kb-var? term)
     (let ((p (assq term env)))
       (if p (kb-subst (cdr p) env) term)))
    ((pair? term)
     (cons (kb-subst (car term) env) (kb-subst (cdr term) env)))
    (else term)))

(define (kb-unify a b env)
  (let ((va (kb-subst a env))
        (vb (kb-subst b env)))
    (cond
      ((equal? va vb) env)
      ((kb-var? va) (cons (cons va vb) env))
      ((kb-var? vb) (cons (cons vb va) env))
      ((and (pair? va) (pair? vb))
       (let ((e1 (kb-unify (car va) (car vb) env)))
         (and e1 (kb-unify (cdr va) (cdr vb) e1))))
      (else #f))))

(define (kb-ground? term)
  (cond
    ((kb-var? term) #f)
    ((pair? term) (and (kb-ground? (car term)) (kb-ground? (cdr term))))
    (else #t)))

(define (kb-pred-of prop)
  (cond
    ((and (pair? prop) (eq? (car prop) 'not) (pair? (cdr prop)) (pair? (cadr prop)))
     (caadr prop))
    ((pair? prop) (car prop))
    (else #f)))

;; Reject negative stratification cycles (a predicate depending on its own negation).
;; Positive recursion (e.g. transitive closure) is permitted and terminates at fixpoint.
(define (kb-rules-stratifiable? rules)
  ;; Build adjacency: pred -> list of (dep-pred . negated?)
  (let ((edges (make-hash-table eq?)))
    (for-each
     (lambda (r)
       (let ((hp (kb-pred-of (sexp-ref r 'head '()))))
         (when hp
           (for-each
            (lambda (b)
              (let ((neg? (and (pair? b) (eq? (car b) 'not)))
                    (bp (kb-pred-of b)))
                (when bp
                  (hash-table-set! edges hp
                                   (cons (cons bp neg?) (hash-table-ref/default edges hp '()))))))
            (sexp-ref r 'body '())))))
     rules)
    ;; Check every negative edge (u -> v) to ensure v cannot reach u.
    (define (can-reach? start target visited)
      (cond
        ((eq? start target) #t)
        ((memq start visited) #f)
        (else
         (any (lambda (e) (can-reach? (car e) target (cons start visited)))
              (hash-table-ref/default edges start '())))))
    (not
     (any (lambda (u)
            (any (lambda (e) (and (cdr e) (can-reach? (car e) u '())))
                 (hash-table-ref/default edges u '())))
          (hash-table-keys edges)))))

;; Match a rule body (list of positive or `(not pat)` goals) against `facts`.
;; Returns list of (env . premise-ids) solutions.
(define (kb-eval-body goals facts)
  (let loop ((gs goals) (states (list (cons '() '()))))
    (if (or (null? gs) (null? states))
        states
        (let ((g (car gs)))
          (if (and (pair? g) (eq? (car g) 'not) (pair? (cdr g)))
              ;; Negation-as-failure (stratified): keep states where inner pattern has NO match
              (let ((inner (cadr g)))
                (loop (cdr gs)
                      (filter (lambda (st)
                                (let ((pat (kb-subst inner (car st))))
                                  (not (any (lambda (f) (kb-unify pat (sexp-ref f 'prop '()) '())) facts))))
                              states)))
              ;; Positive literal
              (loop (cdr gs)
                    (append-map
                     (lambda (st)
                       (let ((env (car st))
                             (prems (cdr st)))
                         (filter-map
                          (lambda (f)
                            (let ((e2 (kb-unify g (sexp-ref f 'prop '()) env)))
                              (and e2 (cons e2 (cons (sexp-ref f 'id "?") prems)))))
                          facts)))
                     states)))))))

;; Compute fixed-point closure of asserted facts + rules.
;; Returns list of all facts (asserted + derived with provenance).
(define (kb-closure kb)
  (let* ((base-facts (sexp-ref kb 'facts '()))
         (rules (sexp-ref kb 'rules '()))
         (seen (make-hash-table equal?)))
    (for-each (lambda (f) (hash-table-set! seen (sexp-ref f 'prop '()) #t)) base-facts)
    (let iter ((all base-facts) (step 0) (derived-cnt 0))
      (if (or (>= step *kb-max-fixpoint-iters*)
              (>= derived-cnt *kb-max-derived-facts*)
              (null? rules))
          all
          (let ((newly-derived '()))
            (for-each
             (lambda (r)
               (let ((rid (sexp-ref r 'id "r?"))
                     (head (sexp-ref r 'head '()))
                     (body (sexp-ref r 'body '())))
                 (for-each
                  (lambda (sol)
                    (let ((prop (kb-subst head (car sol))))
                      (when (and (kb-valid-prop? prop)
                                 (kb-ground? prop)
                                 (not (hash-table-exists? seen prop))
                                 (< (+ derived-cnt (length newly-derived)) *kb-max-derived-facts*))
                        (hash-table-set! seen prop #t)
                        (let* ((pstr (call-with-output-string (lambda (o) (write prop o))))
                               (did (string-append "d-" (fnv1a-hex pstr))))
                          (set! newly-derived
                                (cons `((id . ,did)
                                        (prop . ,prop)
                                        (basis . derived)
                                        (rule . ,rid)
                                        (premises . ,(reverse (cdr sol))))
                                      newly-derived))))))
                  (kb-eval-body body all))))
             rules)
            (if (null? newly-derived)
                all
                (iter (append all (reverse newly-derived))
                      (+ step 1)
                      (+ derived-cnt (length newly-derived)))))))))

;; Detect contradictions: both P and (not P) present in closure.
;; Returns list of (cons pos-fact neg-fact).
(define (kb-detect-conflicts all-facts)
  (let ((by-prop (make-hash-table equal?))
        (conflicts '()))
    (for-each (lambda (f) (hash-table-set! by-prop (sexp-ref f 'prop '()) f)) all-facts)
    (for-each
     (lambda (f)
       (let ((p (sexp-ref f 'prop '())))
         (when (and (pair? p) (eq? (car p) 'not) (pair? (cdr p)))
           (let ((pos (hash-table-ref/default by-prop (cadr p) #f)))
             (when pos (set! conflicts (cons (cons pos f) conflicts)))))))
     all-facts)
    (reverse conflicts)))

;; Query merged KB against `pattern` sexp.
;; Returns list of (cons fact bindings-alist).
(define (kb-query-matches pattern #!optional (kb (kb-load-merged)))
  (let ((all (kb-closure kb)))
    (filter-map
     (lambda (f)
       (let ((env (kb-unify pattern (sexp-ref f 'prop '()) '())))
         (and env (cons f env))))
     all)))

(define (kb-read-sexp-arg str)
  (handle-exceptions exn #f
    (call-with-input-string str
      (lambda (p)
        (let ((v (read p)))
          (if (eof-object? v) #f v))))))

(define (kb-next-id prefix items)
  (let loop ((n (+ (length items) 1)))
    (let ((cand (string-append prefix (number->string n))))
      (if (any (lambda (it) (equal? (sexp-ref it 'id "") cand)) items)
          (loop (+ n 1))
          cand))))

(define (kb-print-why id all-facts #!optional (indent 0) (visited '()))
  (let ((pad (make-string (* indent 2) #\space))
        (f (find (lambda (x) (equal? (sexp-ref x 'id "") id)) all-facts)))
    (cond
      ((not f)
       (printf "~A~A: (not found)\n" pad id))
      ((member id visited)
       (printf "~A~A: (already shown)\n" pad id))
      (else
       (let ((prop (sexp-ref f 'prop '()))
             (basis (sexp-ref f 'basis 'observation))
             (src (sexp-ref f 'source #f))
             (rule (sexp-ref f 'rule #f))
             (prems (sexp-ref f 'premises '())))
         (printf "~A~A ~S [basis=~A~A~A]\n"
                 pad id prop basis
                 (if rule (string-append " rule=" rule) "")
                 (if src (string-append " source=" src) ""))
         (for-each (lambda (pid) (kb-print-why pid all-facts (+ indent 1) (cons id visited)))
                   prems))))))

;;; ---------------------------------------------------------------------------
;;; CLI entry point: `scsh kb <subcmd> ...`
;;; ---------------------------------------------------------------------------

(define (kb-usage)
  (display
   (string-append
    "Usage:\n"
    "  scsh kb assert '<sexp>' [--id ID] [--source SRC] [--basis observation|user|proposal] [--premise ID] [--global]\n"
    "  scsh kb retract <id> [--global]\n"
    "  scsh kb rule <id> '<head-sexp>' :- '<body1>' ['<body2>' ...] [--global]\n"
    "  scsh kb query '<pattern-sexp>'\n"
    "  scsh kb why <id>\n"
    "  scsh kb conflicts\n"
    "  scsh kb note '<text>' [--ref ID] [--global]\n"
    "  scsh kb dump\n")))

(define (kb-main args)
  (if (null? args)
      (begin (kb-usage) 1)
      (let ((cmd (car args))
            (rest (cdr args)))
        (cond
          ((string=? cmd "assert")
           (if (null? rest)
               (begin (fprintf (current-error-port) "kb assert: missing proposition sexp\n") 1)
               (let ((prop (kb-read-sexp-arg (car rest)))
                     (id #f) (source #f) (basis 'observation) (prems '()) (global? #f))
                 (unless (kb-valid-prop? prop)
                   (fprintf (current-error-port) "kb assert: invalid proposition sexp (expected list starting with symbol)\n")
                   (exit 1))
                 (let loop ((xs (cdr rest)))
                   (when (pair? xs)
                     (cond
                       ((and (string=? (car xs) "--id") (pair? (cdr xs)))
                        (set! id (cadr xs)) (loop (cddr xs)))
                       ((and (string=? (car xs) "--source") (pair? (cdr xs)))
                        (set! source (cadr xs)) (loop (cddr xs)))
                       ((and (string=? (car xs) "--basis") (pair? (cdr xs)))
                        (set! basis (string->symbol (cadr xs))) (loop (cddr xs)))
                       ((and (string=? (car xs) "--premise") (pair? (cdr xs)))
                        (set! prems (cons (cadr xs) prems)) (loop (cddr xs)))
                       ((string=? (car xs) "--global")
                        (set! global? #t) (loop (cdr xs)))
                       (else (loop (cdr xs))))))
                 (let* ((path (if global? (kb-global-path) (kb-workspace-path)))
                        (kb (kb-load-file path))
                        (facts (sexp-ref kb 'facts '()))
                        (fid (or id (kb-next-id "f" facts)))
                        (entry `((id . ,fid) (prop . ,prop) (basis . ,basis)
                                 (source . ,source) (premises . ,(reverse prems))
                                 (rule . #f) (time . ,(now-epoch))))
                        (facts2 (append (filter (lambda (f) (not (equal? (sexp-ref f 'id "") fid))) facts)
                                        (list entry)))
                        (kb2 `((facts . ,facts2)
                               (rules . ,(sexp-ref kb 'rules '()))
                               (notes . ,(sexp-ref kb 'notes '())))))
                   (kb-save-file! path kb2)
                   (printf "asserted ~A: ~S\n" fid prop)
                   (let ((conflicts (kb-detect-conflicts (kb-closure (kb-load-merged)))))
                     (when (pair? conflicts)
                       (printf "WARNING: ~A conflict(s) detected; run `scsh kb conflicts`\n" (length conflicts))))
                   0))))
          ((string=? cmd "retract")
           (if (null? rest)
               (begin (fprintf (current-error-port) "kb retract: missing fact id\n") 1)
               (let* ((fid (car rest))
                      (global? (member "--global" (cdr rest)))
                      (path (if global? (kb-global-path) (kb-workspace-path)))
                      (kb (kb-load-file path))
                      (facts (sexp-ref kb 'facts '()))
                      (facts2 (filter (lambda (f) (not (equal? (sexp-ref f 'id "") fid))) facts)))
                 (if (= (length facts) (length facts2))
                     (begin (fprintf (current-error-port) "kb retract: fact not found: ~A\n" fid) 1)
                     (begin
                       (kb-save-file! path `((facts . ,facts2)
                                             (rules . ,(sexp-ref kb 'rules '()))
                                             (notes . ,(sexp-ref kb 'notes '()))))
                       (printf "retracted ~A\n" fid)
                       0)))))
          ((string=? cmd "rule")
           (if (< (length rest) 4)
               (begin (fprintf (current-error-port) "kb rule: expected <id> '<head>' :- '<body1>' ...\n") 1)
               (let* ((rid (car rest))
                      (head (kb-read-sexp-arg (cadr rest)))
                      (global? (and (member "--global" rest) #t))
                      (after-sep (let ((m (member ":-" (cddr rest))))
                                   (if m (filter (lambda (s) (not (string=? s "--global"))) (cdr m)) '())))
                      (body (map kb-read-sexp-arg after-sep)))
                 (cond
                   ((not (kb-valid-prop? head))
                    (fprintf (current-error-port) "kb rule: invalid head sexp\n") 1)
                   ((or (null? body) (any (lambda (b) (not (kb-valid-prop? b))) body))
                    (fprintf (current-error-port) "kb rule: invalid or empty body\n") 1)
                   (else
                    (let* ((path (if global? (kb-global-path) (kb-workspace-path)))
                           (kb (kb-load-file path))
                           (rules (sexp-ref kb 'rules '()))
                           (entry `((id . ,rid) (head . ,head) (body . ,body) (time . ,(now-epoch))))
                           (rules2 (append (filter (lambda (r) (not (equal? (sexp-ref r 'id "") rid))) rules)
                                           (list entry))))
                      (if (not (kb-rules-stratifiable? rules2))
                          (begin (fprintf (current-error-port) "kb rule: rejected (negative dependency cycle)\n") 1)
                          (begin
                            (kb-save-file! path `((facts . ,(sexp-ref kb 'facts '()))
                                                  (rules . ,rules2)
                                                  (notes . ,(sexp-ref kb 'notes '()))))
                            (printf "defined rule ~A: ~S :- ~S\n" rid head body)
                            0))))))))
          ((string=? cmd "query")
           (if (null? rest)
               (begin (fprintf (current-error-port) "kb query: missing pattern sexp\n") 1)
               (let ((pat (kb-read-sexp-arg (car rest))))
                 (if (not (kb-valid-prop? pat))
                     (begin (fprintf (current-error-port) "kb query: invalid pattern sexp\n") 1)
                     (let ((hits (kb-query-matches pat)))
                       (if (null? hits)
                           (begin (display "(no matches)\n") 0)
                           (begin
                             (for-each
                              (lambda (hit)
                                (let ((f (car hit))
                                      (env (cdr hit)))
                                  (printf "~A ~S [~A]~A\n"
                                          (sexp-ref f 'id "?")
                                          (sexp-ref f 'prop '())
                                          (sexp-ref f 'basis '?)
                                          (if (null? env)
                                              ""
                                              (string-append " " (call-with-output-string (lambda (o) (write env o))))))))
                              hits)
                             0)))))))
          ((string=? cmd "why")
           (if (null? rest)
               (begin (fprintf (current-error-port) "kb why: missing fact id\n") 1)
               (begin
                 (kb-print-why (car rest) (kb-closure (kb-load-merged)))
                 0)))
          ((string=? cmd "conflicts")
           (let ((cs (kb-detect-conflicts (kb-closure (kb-load-merged)))))
             (if (null? cs)
                 (begin (display "(no conflicts)\n") 0)
                 (begin
                   (for-each
                    (lambda (c)
                      (printf "CONFLICT: ~A ~S  vs  ~A ~S\n"
                              (sexp-ref (car c) 'id "?") (sexp-ref (car c) 'prop '())
                              (sexp-ref (cdr c) 'id "?") (sexp-ref (cdr c) 'prop '())))
                    cs)
                   2))))
          ((string=? cmd "note")
           (if (null? rest)
               (begin (fprintf (current-error-port) "kb note: missing text\n") 1)
               (let ((txt (car rest)) (refs '()) (global? #f))
                 (let loop ((xs (cdr rest)))
                   (when (pair? xs)
                     (cond
                       ((and (string=? (car xs) "--ref") (pair? (cdr xs)))
                        (set! refs (cons (cadr xs) refs)) (loop (cddr xs)))
                       ((string=? (car xs) "--global")
                        (set! global? #t) (loop (cdr xs)))
                       (else (loop (cdr xs))))))
                 (let* ((path (if global? (kb-global-path) (kb-workspace-path)))
                        (kb (kb-load-file path))
                        (notes (sexp-ref kb 'notes '()))
                        (nid (kb-next-id "n" notes))
                        (entry `((id . ,nid) (text . ,txt) (refs . ,(reverse refs)) (time . ,(now-epoch)))))
                   (kb-save-file! path `((facts . ,(sexp-ref kb 'facts '()))
                                         (rules . ,(sexp-ref kb 'rules '()))
                                         (notes . ,(append notes (list entry)))))
                   (printf "noted ~A\n" nid)
                   0))))
          ((string=? cmd "dump")
           (let* ((kb (kb-load-merged))
                  (all (kb-closure kb))
                  (rules (sexp-ref kb 'rules '()))
                  (notes (sexp-ref kb 'notes '()))
                  (conflicts (kb-detect-conflicts all)))
             (printf "=== Facts (~A total) ===\n" (length all))
             (for-each (lambda (f)
                         (printf "  ~A ~S [~A]\n"
                                 (sexp-ref f 'id "?") (sexp-ref f 'prop '()) (sexp-ref f 'basis '?)))
                       all)
             (printf "=== Rules (~A) ===\n" (length rules))
             (for-each (lambda (r)
                         (printf "  ~A: ~S :- ~S\n"
                                 (sexp-ref r 'id "?") (sexp-ref r 'head '()) (sexp-ref r 'body '())))
                       rules)
             (when (pair? notes)
               (printf "=== Notes (~A) ===\n" (length notes))
               (for-each (lambda (n)
                           (printf "  ~A: ~A\n" (sexp-ref n 'id "?") (sexp-ref n 'text "")))
                         notes))
             (when (pair? conflicts)
               (printf "=== Conflicts (~A) ===\n" (length conflicts))
               (for-each (lambda (c)
                           (printf "  ~A ~S vs ~A ~S\n"
                                   (sexp-ref (car c) 'id "?") (sexp-ref (car c) 'prop '())
                                   (sexp-ref (cdr c) 'id "?") (sexp-ref (cdr c) 'prop '())))
                         conflicts))
             0))
          (else (kb-usage) 1)))))
