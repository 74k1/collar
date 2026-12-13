;;;; config.scm — Layered S-expression config, lazy secret loading, and Freehand prompt.
;;;;
;;;; Never uses `eval` on config files: reads pure S-expression data and checks
;;;; structure explicitly. Secret files (secret-env, api-key-file) are read
;;;; lazily on demand — never before frame 0 paints.

(import (chicken base)
        (chicken file)
        (chicken io)
        (chicken pathname)
        (chicken port)
        (chicken process-context)
        (chicken string))

(define *scsh-version* "0.1.0")

;;; Runtime configuration record (plain vector/defstruct style)
(define-record-type scsh-config
  (make-scsh-config name shell provider model base-url
                    spinner spinner-label nsfw copy-on-select
                    show-hardware-cursor default-timeout-s
                    providers secret-env session-dir print-prompt
                    api-key-cache secrets-loaded?)
  scsh-config?
  (name                 cfg-name                 cfg-name-set!)
  (shell                cfg-shell                cfg-shell-set!)
  (provider             cfg-provider             cfg-provider-set!)
  (model                cfg-model                cfg-model-set!)
  (base-url             cfg-base-url             cfg-base-url-set!)
  (spinner              cfg-spinner              cfg-spinner-set!)
  (spinner-label        cfg-spinner-label        cfg-spinner-label-set!)
  (nsfw                 cfg-nsfw                 cfg-nsfw-set!)
  (copy-on-select       cfg-copy-on-select       cfg-copy-on-select-set!)
  (show-hardware-cursor cfg-show-hardware-cursor cfg-show-hardware-cursor-set!)
  (default-timeout-s    cfg-default-timeout-s    cfg-default-timeout-s-set!)
  (providers            cfg-providers            cfg-providers-set!)
  (secret-env           cfg-secret-env           cfg-secret-env-set!)
  (session-dir          cfg-session-dir          cfg-session-dir-set!)
  (print-prompt         cfg-print-prompt         cfg-print-prompt-set!)
  (api-key-cache        cfg-api-key-cache        cfg-api-key-cache-set!)
  (secrets-loaded?      cfg-secrets-loaded?      cfg-secrets-loaded?-set!))

(define (xdg-dir env-var fallback-rel)
  (let ((v (get-environment-variable env-var)))
    (if (and v (> (string-length v) 0))
        v
        (let ((home (or (get-environment-variable "HOME") "/tmp")))
          (make-pathname home fallback-rel)))))

(define (scsh-user-config-path)
  (make-pathname (list (xdg-dir "XDG_CONFIG_HOME" ".config") "scsh") "config.sexp"))

(define (scsh-state-dir)
  (make-pathname (xdg-dir "XDG_STATE_HOME" ".local/state") "scsh"))

(define (scsh-data-dir)
  (make-pathname (xdg-dir "XDG_DATA_HOME" ".local/share") "scsh"))

(define (read-sexp-file path)
  (if (or (not path) (not (file-exists? path)))
      #f
      (handle-exceptions exn #f
        (call-with-input-file path
          (lambda (p)
            (let ((form (read p)))
              (if (eof-object? form) #f form)))))))

(define (sexp-ref alist key #!optional (default #f))
  (if (not (list? alist))
      default
      (let ((p (assoc key alist)))
        (if p (cdr p) default))))

(define (apply-config-sexp! cfg form)
  (when (and (pair? form) (eq? (car form) 'scsh-config-v1))
    (let ((body (cdr form)))
      (let ((v (sexp-ref body 'name #f)))
        (when (string? v) (cfg-name-set! cfg v)))
      (let ((v (sexp-ref body 'shell #f)))
        (when (string? v) (cfg-shell-set! cfg v)))
      (let ((v (sexp-ref body 'default-provider #f)))
        (when (string? v) (cfg-provider-set! cfg v)))
      (let ((v (sexp-ref body 'default-model #f)))
        (when (string? v) (cfg-model-set! cfg v)))
      (let ((v (sexp-ref body 'base-url #f)))
        (when (string? v) (cfg-base-url-set! cfg v)))
      (let ((st (sexp-ref body 'settings #f)))
        (when (list? st)
          (let ((sp (sexp-ref st "spinner" #f)))
            (when (string? sp) (cfg-spinner-set! cfg sp)))
          (let ((sl (sexp-ref st "spinnerLabel" #f)))
            (when (string? sl) (cfg-spinner-label-set! cfg sl)))
          (let ((ns (assoc "nsfw" st)))
            (when (and ns (boolean? (cdr ns))) (cfg-nsfw-set! cfg (cdr ns))))
          (let ((cs (assoc "copyOnSelect" st)))
            (when (and cs (boolean? (cdr cs))) (cfg-copy-on-select-set! cfg (cdr cs))))
          (let ((hc (assoc "showHardwareCursor" st)))
            (when (and hc (boolean? (cdr hc))) (cfg-show-hardware-cursor-set! cfg (cdr hc))))
          (let ((to (sexp-ref st "defaultTimeoutS" #f)))
            (when (and (integer? to) (>= to 1) (<= to 86400))
              (cfg-default-timeout-s-set! cfg to)))))
      (let ((ps (sexp-ref body 'providers #f)))
        (when (list? ps) (cfg-providers-set! cfg ps)))
      (let ((se (sexp-ref body 'secret-env #f)))
        (when (list? se) (cfg-secret-env-set! cfg se))))))

(define (save-user-setting! key val)
  (let* ((path (scsh-user-config-path))
         (dir (pathname-directory path))
         (existing (read-sexp-file path))
         (body (if (and (pair? existing) (eq? (car existing) 'scsh-config-v1))
                   (cdr existing)
                   '()))
         (st (let ((s (sexp-ref body 'settings '())))
               (if (list? s) s '())))
         (st2 (cons (cons key val) (filter (lambda (p) (not (equal? (car p) key))) st)))
         (body2 (cons (cons 'settings st2)
                      (filter (lambda (p) (not (eq? (car p) 'settings))) body)))
         (out-str (call-with-output-string
                    (lambda (p)
                      (display "(scsh-config-v1" p)
                      (for-each (lambda (entry)
                                  (display "\n  " p)
                                  (write entry p))
                                body2)
                      (display ")\n" p)))))
    (when dir (mkdir-p-mode! dir #o700))
    (write-file-atomic! path out-str #o600)))

;; Fast boot config loader (reads at most 2 tiny sexp files, zero secret I/O).
(define (load-config cli-args)
  (let ((cfg (make-scsh-config
              (or (get-environment-variable "SCSH_BIN_NAME") "scsh")
              "bash"
              #f #f #f
              "random" "random"
              #t #t #f 120
              '() '() #f #f '() #f)))
    ;; 1. Nix declared defaults
    (let ((decl (get-environment-variable "SCSH_DECLARED_CONFIG")))
      (when (and decl (> (string-length decl) 0))
        (let ((form (read-sexp-file decl)))
          (when form (apply-config-sexp! cfg form)))))
    ;; 2. User XDG config
    (let ((user-form (read-sexp-file (scsh-user-config-path))))
      (when user-form (apply-config-sexp! cfg user-form)))
    ;; 3. Environment overrides
    (let ((sh (get-environment-variable "SCSH_SHELL")))
      (when (and sh (> (string-length sh) 0)) (cfg-shell-set! cfg sh)))
    (let ((pr (get-environment-variable "SCSH_PROVIDER")))
      (when (and pr (> (string-length pr) 0)) (cfg-provider-set! cfg pr)))
    (let ((mo (get-environment-variable "SCSH_MODEL")))
      (when (and mo (> (string-length mo) 0)) (cfg-model-set! cfg mo)))
    (let ((bu (get-environment-variable "SCSH_BASE_URL")))
      (when (and bu (> (string-length bu) 0)) (cfg-base-url-set! cfg bu)))
    (let ((sd (get-environment-variable "SCSH_SESSION")))
      (when (and sd (> (string-length sd) 0)) (cfg-session-dir-set! cfg sd)))
    ;; 4. CLI flags
    (let loop ((xs cli-args))
      (when (pair? xs)
        (let ((a (car xs)))
          (cond
            ((and (or (string=? a "--shell") (string=? a "-s")) (pair? (cdr xs)))
             (cfg-shell-set! cfg (cadr xs)) (loop (cddr xs)))
            ((and (string=? a "--provider") (pair? (cdr xs)))
             (cfg-provider-set! cfg (cadr xs)) (loop (cddr xs)))
            ((and (or (string=? a "--model") (string=? a "-m")) (pair? (cdr xs)))
             (cfg-model-set! cfg (cadr xs)) (loop (cddr xs)))
            ((and (string=? a "--base-url") (pair? (cdr xs)))
             (cfg-base-url-set! cfg (cadr xs)) (loop (cddr xs)))
            ((and (string=? a "--spinner") (pair? (cdr xs)))
             (cfg-spinner-set! cfg (cadr xs)) (loop (cddr xs)))
            ((and (string=? a "--label") (pair? (cdr xs)))
             (cfg-spinner-label-set! cfg (cadr xs)) (loop (cddr xs)))
            ((and (string=? a "--session") (pair? (cdr xs)))
             (cfg-session-dir-set! cfg (cadr xs)) (loop (cddr xs)))
            ((and (or (string=? a "-p") (string=? a "--print")) (pair? (cdr xs)))
             (cfg-print-prompt-set! cfg (cadr xs)) (loop (cddr xs)))
            ((string=? a "--no-nsfw")
             (cfg-nsfw-set! cfg #f) (loop (cdr xs)))
            (else (loop (cdr xs)))))))
    cfg))

;;; Lazy secret & provider resolution (called only when actually making API calls)

(define (read-secret-file path)
  (let ((s (read-file-string path)))
    (and s (let ((t (str-trim s))) (if (> (string-length t) 0) t #f)))))

(define (cfg-ensure-secrets! cfg)
  (unless (cfg-secrets-loaded? cfg)
    (cfg-secrets-loaded?-set! cfg #t)
    (for-each
     (lambda (kv)
       (when (and (pair? kv) (string? (car kv)) (string? (cdr kv)))
         (unless (get-environment-variable (car kv))
           (let ((val (read-secret-file (cdr kv))))
             (when val (set-environment-variable! (car kv) val))))))
     (cfg-secret-env cfg))))

;; Resolve active (values api-protocol base-url model api-key provider-name).
;; Protocols: 'anthropic | 'openai-chat | 'openai-responses
(define (cfg-resolve-endpoint cfg)
  (cfg-ensure-secrets! cfg)
  (let* ((pname (cfg-provider cfg))
         (custom (and pname (assoc pname (cfg-providers cfg)))))
    (if (and custom (list? (cdr custom)))
        (let* ((pcfg (cdr custom))
               (api-str (or (sexp-ref pcfg "api" "openai-chat") "openai-chat"))
               (proto (cond
                        ((string=? api-str "anthropic") 'anthropic)
                        ((string=? api-str "openai-responses") 'openai-responses)
                        (else 'openai-chat)))
               (burl (or (cfg-base-url cfg) (sexp-ref pcfg "baseUrl" "https://api.openai.com/v1")))
               (models (sexp-ref pcfg "models" '()))
               (mod (or (cfg-model cfg)
                        (and (pair? models) (string? (car models)) (car models))
                        "default"))
               (k-inline (sexp-ref pcfg "apiKey" #f))
               (k-inline-val
                (cond
                  ((and (string? k-inline) (str-prefix? "$" k-inline) (> (string-length k-inline) 1))
                   (get-environment-variable (substring k-inline 1)))
                  ((and (string? k-inline) (> (string-length (str-trim k-inline)) 0))
                   (str-trim k-inline))
                  (else #f)))
               (kf (sexp-ref pcfg "apiKeyFile" #f))
               (ke (sexp-ref pcfg "apiKeyEnv" #f))
               (key (or k-inline-val
                        (and kf (read-secret-file kf))
                        (and (string? ke) (get-environment-variable ke))
                        (get-environment-variable "SCSH_API_KEY")
                        "")))
          (values proto burl mod key pname))
        (let* ((ak (get-environment-variable "ANTHROPIC_API_KEY"))
               (ork (get-environment-variable "OPENROUTER_API_KEY"))
               (ok (get-environment-variable "OPENAI_API_KEY"))
               (chosen (or pname
                           (cond
                             ((and ak (> (string-length ak) 0)) "anthropic")
                             ((and ork (> (string-length ork) 0)) "openrouter")
                             ((and ok (> (string-length ok) 0)) "openai")
                             (else "anthropic")))))
          (cond
            ((string=? chosen "anthropic")
             (values 'anthropic
                     (or (cfg-base-url cfg) "https://api.anthropic.com")
                     (or (cfg-model cfg) "claude-sonnet-4-5")
                     (or ak "")
                     "anthropic"))
            ((string=? chosen "openrouter")
             (values 'openai-chat
                     (or (cfg-base-url cfg) "https://openrouter.ai/api/v1")
                     (or (cfg-model cfg) "anthropic/claude-sonnet-4.5")
                     (or ork "")
                     "openrouter"))
            ((string=? chosen "openai-responses")
             (values 'openai-responses
                     (or (cfg-base-url cfg) "https://api.openai.com/v1")
                     (or (cfg-model cfg) "gpt-5")
                     (or ok "")
                     "openai-responses"))
            (else
             ;; openai or generic openai-compatible
             (values 'openai-chat
                     (or (cfg-base-url cfg) "https://api.openai.com/v1")
                     (or (cfg-model cfg) "gpt-5")
                     (or ok ork ak "")
                     chosen)))))))

;;; Fast display hint for footer before secrets are loaded (zero disk I/O)
(define (cfg-display-model-provider cfg)
  (let* ((p (or (cfg-provider cfg)
                (cond
                  ((get-environment-variable "ANTHROPIC_API_KEY") "anthropic")
                  ((get-environment-variable "OPENROUTER_API_KEY") "openrouter")
                  ((get-environment-variable "OPENAI_API_KEY") "openai")
                  ((pair? (cfg-providers cfg)) (caar (cfg-providers cfg)))
                  (else "unconfigured"))))
         (m (or (cfg-model cfg)
                (let ((c (assoc p (cfg-providers cfg))))
                  (if (and c (list? (cdr c)))
                      (let ((ms (sexp-ref (cdr c) "models" '())))
                        (if (and (pair? ms) (string? (car ms))) (car ms) "default"))
                      (cond
                        ((string=? p "anthropic") "claude-sonnet-4-5")
                        ((string=? p "openrouter") "anthropic/claude-sonnet-4.5")
                        ((string=? p "openai") "gpt-5")
                        ((string=? p "openai-responses") "gpt-5")
                        (else "no-model")))))))
    (cons m p)))

;;; ---------------------------------------------------------------------------
;;; Freehand Appendix B verbatim ~200-word descriptive system prompt
;;; ---------------------------------------------------------------------------

(define (provider-image-part-name proto)
  (case proto
    ((openai-responses) "an input_image part")
    ((anthropic)        "an image block")
    (else               "an image_url part")))

(define (build-system-prompt shell-name transcript-path proto interactive?)
  (let* ((img-part (provider-image-part-name proto))
         (core
          (string-append
           "You are a coding agent. You run inside a minimal framework: one loop that sends this conversation to you, executes the tools you call, and appends their results. Nothing else is decided for you. How you approach the task, how you use your context, and so on are all yours to manage. We do not restrict how you complete the task; your goal is to complete it as efficiently and accurately as possible, giving it your best effort.\n"
           "Tool: " shell-name ".\n"
           "Your editable context is stored in " transcript-path ". The framework writes it after every turn. You can edit it to remove, shorten or reorganize anything; if the file changes, your version is what gets sent next. Good context management should reduce overhead and remove irrelevant information from the context so you can stay more focused and do better work. To view an image, add it as " img-part " to " transcript-path "; you will see it on the next turn.\n"
           "After each turn the framework appends one line with the turn number, the current context size, tokens and cost so far, and elapsed time. When the task is done, reply without calling a tool: that reply ends the task, so say what was produced and where.\n"
           "Optional local utilities on $SCSH_BIN (callable via " shell-name "): `scsh kb` (persistent S-expression facts, Horn/Datalog rules, `why` proofs, conflict checks), `scsh rlm` (bounded recursive `infer`/`map`/`slice`/`search` over large external files without bloating context), and `scsh plan` / `scsh goal` (durable workspace plans and verification-gated goals).")))
    (if interactive?
        (string-append
         core
         "\nThe user copies text out of the terminal with the mouse. Put anything meant to be pasted verbatim (commands, config, commit messages) in its own fenced block: ```text for prose, or the language for code. Markdown inside a fence is not rendered, so lines like `> quote` stay literal.")
        core)))
