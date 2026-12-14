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

(define *collar-version* "0.4.0")

(define *thinking-levels* '("off" "minimal" "low" "medium" "high" "xhigh" "max"))

(define (valid-thinking-level? s)
  (and (string? s) (if (member s *thinking-levels*) #t #f)))

;;; Runtime configuration record (plain vector/defstruct style)
(define-record-type collar-config
  (make-collar-config name shell provider model base-url thinking
                    spinner spinner-label nsfw copy-on-select
                    show-hardware-cursor default-timeout-s
                    providers secret-env session-dir print-prompt
                    api-key-cache secrets-loaded? json? resume)
  collar-config?
  (name                 cfg-name                 cfg-name-set!)
  (shell                cfg-shell                cfg-shell-set!)
  (provider             cfg-provider             cfg-provider-set!)
  (model                cfg-model                cfg-model-set!)
  (base-url             cfg-base-url             cfg-base-url-set!)
  (thinking             cfg-thinking             cfg-thinking-set!)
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
  (secrets-loaded?      cfg-secrets-loaded?      cfg-secrets-loaded?-set!)
  (json?                cfg-json?                cfg-json?-set!)
  (resume               cfg-resume               cfg-resume-set!))

(define (xdg-dir env-var fallback-rel)
  (let ((v (get-environment-variable env-var)))
    (if (and v (> (string-length v) 0))
        v
        (let ((home (or (get-environment-variable "HOME") "/tmp")))
          (make-pathname home fallback-rel)))))

(define (collar-user-config-path)
  (make-pathname (list (xdg-dir "XDG_CONFIG_HOME" ".config") "collar") "config.sexp"))

(define (collar-state-dir)
  (make-pathname (xdg-dir "XDG_STATE_HOME" ".local/state") "collar"))

(define (collar-data-dir)
  (make-pathname (xdg-dir "XDG_DATA_HOME" ".local/share") "collar"))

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
  (when (and (pair? form) (eq? (car form) 'collar-config-v1))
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
      (let ((v (sexp-ref body 'default-thinking #f)))
        (when (valid-thinking-level? v) (cfg-thinking-set! cfg v)))
      (let ((st (sexp-ref body 'settings #f)))
        (when (list? st)
          (let ((th (sexp-ref st "thinking" #f)))
            (when (valid-thinking-level? th) (cfg-thinking-set! cfg th)))
          (let ((sv (sexp-ref st "style" #f)))
            (when (and (string? sv) (member sv '("tags" "rail"))) (set-style! (string->symbol sv))))
          (let ((m (member (sexp-ref st "detail" #f) *detail-names*)))
            (when m (set! *detail* (- (length *detail-names*) (length m)))))
          (let ((tv (assoc "showThoughts" st)))
            (when (and tv (boolean? (cdr tv))) (set! *show-thoughts?* (cdr tv))))
          (let ((fv (sexp-ref st "favourites" #f)))
            (when (and (list? fv) (null? (filter (lambda (x) (not (string? x))) fv)))
              (set! *favourites* fv)))
          (let ((dv (sexp-ref st "diff" #f)))
            (when (string? dv) (set! *diff-by-difft?* (string=? dv "difftastic"))))
          (let ((wv (sexp-ref st "width" #f)))
            (when (integer? wv) (set! *measure* (and (>= wv 40) (<= wv 1000) wv))))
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

;; Settings of the interface that belong to no session.
(define *detail-names* '("quiet" "commands" "output"))
(define *detail* 0)             ; of the work before an answer: 0 a count, 1 each command, 2 and its output
(define *show-thoughts?* #f)    ; thoughts in full where they occur
(define *measure* #f)           ; the widest a line of text may be; #f: as wide as the terminal
(define *diff-by-difft?* #f)    ; what a command changed is drawn by difftastic, if `difft` is on PATH
(define *favourites* '())       ; the models you starred, as "provider/id", in the order you gave them

(define (write-user-config-body! body)
  (let* ((path (collar-user-config-path))
         (dir (pathname-directory path))
         (out-str (call-with-output-string
                    (lambda (p)
                      (display "(collar-config-v1" p)
                      (for-each (lambda (entry)
                                  (display "\n  " p)
                                  (write entry p))
                                body)
                      (display ")\n" p)))))
    (when dir (mkdir-p-mode! dir #o700))
    (write-file-atomic! path out-str #o600)))

(define (read-user-config-body)
  (let ((existing (read-sexp-file (collar-user-config-path))))
    (if (and (pair? existing) (eq? (car existing) 'collar-config-v1))
        (cdr existing)
        '())))

(define (save-user-setting! key val)
  (let* ((body (read-user-config-body))
         (st (let ((s (sexp-ref body 'settings '())))
               (if (list? s) s '())))
         (st2 (cons (cons key val) (filter (lambda (p) (not (equal? (car p) key))) st)))
         (body2 (cons (cons 'settings st2)
                      (filter (lambda (p) (not (eq? (car p) 'settings))) body))))
    (write-user-config-body! body2)))

(define (save-user-defaults! provider model thinking)
  (let* ((body (read-user-config-body))
         (body1 (if (string? provider)
                    (cons (cons 'default-provider provider)
                          (filter (lambda (p) (not (eq? (car p) 'default-provider))) body))
                    body))
         (body2 (if (string? model)
                    (cons (cons 'default-model model)
                          (filter (lambda (p) (not (eq? (car p) 'default-model))) body1))
                    body1))
         (body3 (if (valid-thinking-level? thinking)
                    (let* ((st (let ((s (sexp-ref body2 'settings '())))
                                 (if (list? s) s '())))
                           (st2 (cons (cons "thinking" thinking)
                                      (filter (lambda (p) (not (equal? (car p) "thinking"))) st)))
                           (b-no-dt (filter (lambda (p) (and (not (eq? (car p) 'settings))
                                                             (not (eq? (car p) 'default-thinking))))
                                            body2)))
                      (cons (cons 'default-thinking thinking)
                            (cons (cons 'settings st2) b-no-dt)))
                    body2)))
    (write-user-config-body! body3)))

(define (user-saved-defaults)
  (let ((body (read-user-config-body)))
    (let ((p (sexp-ref body 'default-provider #f))
          (m (sexp-ref body 'default-model #f))
          (t (or (sexp-ref body 'default-thinking #f)
                 (let ((st (sexp-ref body 'settings '())))
                   (and (list? st) (sexp-ref st "thinking" #f))))))
      (vector (and (string? p) p)
              (and (string? m) m)
              (and (valid-thinking-level? t) t)))))

;; The one tool is the shell collar was started from: the parent process when that is a
;; shell, else $SHELL, else bash. It is known by its base name, which is also the name
;; of the tool the model sees; where it was found is kept for exec.
(define *shell-names*
  '("bash" "zsh" "fish" "nu" "sh" "dash" "ksh" "mksh" "oksh" "yash" "tcsh" "csh" "elvish" "xonsh" "pwsh"))

(define *shell-path* #f)

(define (current-shell)
  (let* ((shell? (lambda (p)
                   (and (string? p) (member (pathname-strip-directory p) *shell-names*) p)))
         (path (or (shell? (parent-exe-path)) (shell? (get-environment-variable "SHELL")))))
    (if path
        (begin (set! *shell-path* path)
               (pathname-strip-directory path))
        "bash")))

;; Fast boot config loader (reads at most 2 tiny sexp files, zero secret I/O).
(define (load-config cli-args)
  (let ((cfg (make-collar-config
              (or (get-environment-variable "COLLAR_BIN_NAME") "collar")
              (current-shell)
              #f #f #f "off"
              "random" "random"
              #t #t #f 120
              '() '() #f #f '() #f #f #f)))
    ;; 1. Nix declared defaults
    (let ((decl (get-environment-variable "COLLAR_DECLARED_CONFIG")))
      (when (and decl (> (string-length decl) 0))
        (let ((form (read-sexp-file decl)))
          (when form (apply-config-sexp! cfg form)))))
    ;; 2. User XDG config
    (let ((user-form (read-sexp-file (collar-user-config-path))))
      (when user-form (apply-config-sexp! cfg user-form)))
    ;; 3. Environment overrides
    (let ((sh (get-environment-variable "COLLAR_SHELL")))
      (when (and sh (> (string-length sh) 0)) (cfg-shell-set! cfg sh)))
    (let ((pr (get-environment-variable "COLLAR_PROVIDER")))
      (when (and pr (> (string-length pr) 0)) (cfg-provider-set! cfg pr)))
    (let ((mo (get-environment-variable "COLLAR_MODEL")))
      (when (and mo (> (string-length mo) 0)) (cfg-model-set! cfg mo)))
    (let ((bu (get-environment-variable "COLLAR_BASE_URL")))
      (when (and bu (> (string-length bu) 0)) (cfg-base-url-set! cfg bu)))
    (let ((th (get-environment-variable "COLLAR_THINKING")))
      (when (valid-thinking-level? th) (cfg-thinking-set! cfg th)))
    (let ((sd (get-environment-variable "COLLAR_SESSION")))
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
            ((and (string=? a "--thinking") (pair? (cdr xs)))
             (when (valid-thinking-level? (cadr xs))
               (cfg-thinking-set! cfg (cadr xs)))
             (loop (cddr xs)))
            ((string=? a "--json")
             (cfg-json?-set! cfg #t) (loop (cdr xs)))
            ((or (string=? a "-c") (string=? a "--continue") (string=? a "--resume"))
             (if (and (pair? (cdr xs)) (not (str-prefix? "-" (cadr xs))))
                 (begin (cfg-resume-set! cfg (cadr xs)) (loop (cddr xs)))
                 (begin (cfg-resume-set! cfg (if (string=? a "--resume") 'pick #t)) (loop (cdr xs)))))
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

(define (cfg-resolve-custom-key pcfg)
  (let* ((k-inline (sexp-ref pcfg "apiKey" #f))
         (k-inline-val
          (cond
            ((and (string? k-inline) (str-prefix? "$" k-inline) (> (string-length k-inline) 1))
             (get-environment-variable (substring k-inline 1)))
            ((and (string? k-inline) (> (string-length (str-trim k-inline)) 0))
             (str-trim k-inline))
            (else #f)))
         (kf (sexp-ref pcfg "apiKeyFile" #f))
         (ke (sexp-ref pcfg "apiKeyEnv" #f)))
    (or k-inline-val
        (and kf (read-secret-file kf))
        (and (string? ke) (get-environment-variable ke))
        (get-environment-variable "COLLAR_API_KEY")
        "")))

;; Resolve active (values api-protocol base-url model api-key provider-name extra-headers).
;; Protocols: 'anthropic | 'openai-chat | 'openai-responses | 'codex | 'claude-code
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
                        ((string=? api-str "codex") 'codex)
                        ((string=? api-str "claude-code") 'claude-code)
                        (else 'openai-chat)))
               (burl (or (cfg-base-url cfg) (sexp-ref pcfg "baseUrl" "https://api.openai.com/v1")))
               (models (sexp-ref pcfg "models" '()))
               (mod (or (cfg-model cfg)
                        (and (pair? models) (string? (car models)) (car models))
                        "default"))
               (key (cfg-resolve-custom-key pcfg)))
          (values proto burl mod key pname '()))
        (let* ((ak (get-environment-variable "ANTHROPIC_API_KEY"))
               (or-auth (auth-get "openrouter"))
               (ork (or (get-environment-variable "OPENROUTER_API_KEY")
                        (and or-auth (sexp-ref or-auth 'key #f))))
               (ok (get-environment-variable "OPENAI_API_KEY"))
               (has-codex? (and (auth-get "codex") #t))
               (has-cc? (and (auth-get "claude-code") #t))
               (chosen (or pname
                           (cond
                             ((and ak (> (string-length ak) 0)) "anthropic")
                             (has-cc? "claude-code")
                             (has-codex? "codex")
                             ((and ork (> (string-length ork) 0)) "openrouter")
                             ((and ok (> (string-length ok) 0)) "openai")
                             ((pair? (cfg-providers cfg)) (caar (cfg-providers cfg)))
                             (else "anthropic")))))
          (cond
            ((string=? chosen "claude-code")
             (values 'claude-code
                     "cli://claude"
                     (or (cfg-model cfg) "claude-sonnet-4-6")
                     "cli-login"
                     "claude-code"
                     '()))
            ((string=? chosen "codex")
             (receive (acc aid) (auth-resolve-codex!)
               (values 'codex
                       (or (cfg-base-url cfg) *codex-base-url*)
                       (or (cfg-model cfg) "gpt-5.3-codex")
                       (or acc "")
                       "codex"
                       (append '(("originator" . "codex_cli_rs")
                                 ("OpenAI-Beta" . "responses=experimental"))
                               (if aid `(("ChatGPT-Account-Id" . ,aid)) '())))))
            ((string=? chosen "anthropic")
             (values 'anthropic
                     (or (cfg-base-url cfg) "https://api.anthropic.com")
                     (or (cfg-model cfg) "claude-sonnet-4-5")
                     (or ak "")
                     "anthropic"
                     '()))
            ((string=? chosen "openrouter")
             (values 'openai-chat
                     (or (cfg-base-url cfg) "https://openrouter.ai/api/v1")
                     (or (cfg-model cfg) "anthropic/claude-sonnet-4.5")
                     (or ork "")
                     "openrouter"
                     '(("HTTP-Referer" . "https://github.com/collar")
                       ("X-Title" . "collar"))))
            ((string=? chosen "openai-responses")
             (values 'openai-responses
                     (or (cfg-base-url cfg) "https://api.openai.com/v1")
                     (or (cfg-model cfg) "gpt-5")
                     (or ok "")
                     "openai-responses"
                     '()))
            (else
             ;; openai or generic openai-compatible
             (values 'openai-chat
                     (or (cfg-base-url cfg) "https://api.openai.com/v1")
                     (or (cfg-model cfg) "gpt-5")
                     (or ok ork ak "")
                     chosen
                     '())))))))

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
                        ((string=? p "claude-code") "claude-sonnet-4-6")
                        ((string=? p "codex") "gpt-5.3-codex")
                        ((string=? p "anthropic") "claude-sonnet-4-5")
                        ((string=? p "openrouter") "anthropic/claude-sonnet-4.5")
                        ((string=? p "openai") "gpt-5")
                        ((string=? p "openai-responses") "gpt-5")
                        (else "no-model")))))))
    (cons m p)))

;;; ---------------------------------------------------------------------------
;;; Lazy AGENTS.md discovery (called on LLM turns only — zero startup cost)
;;; ---------------------------------------------------------------------------

(define *agents-md-file-cap*  32768)
(define *agents-md-total-cap* 65536)

(define (parent-dir-path dir)
  (let* ((d (if (and (> (string-length dir) 1) (str-suffix? "/" dir))
                (substring dir 0 (- (string-length dir) 1))
                dir))
         (p (pathname-directory d)))
    (if (or (not p) (string=? p d)) #f p)))

(define (discover-agents-md-paths #!optional (cwd (current-directory)))
  (let ((disabled (get-environment-variable "COLLAR_NO_AGENTS_MD")))
    (if (and disabled (or (string=? disabled "1") (string=? disabled "true")))
        '()
        (let* ((global-path (make-pathname (list (xdg-dir "XDG_CONFIG_HOME" ".config") "collar") "AGENTS.md"))
               (home (or (get-environment-variable "HOME") ""))
               ;; Walk upward from cwd to repo root (.git / .jj) or HOME or /
               (ancestors
                (let loop ((dir cwd) (depth 0) (acc '()))
                  (if (or (not dir) (>= depth 32))
                      acc
                      (let* ((cand (make-pathname dir "AGENTS.md"))
                             (acc2 (if (and (file-exists? cand) (not (directory-exists? cand)))
                                       (cons cand acc)
                                       acc))
                             (at-root? (or (file-exists? (make-pathname dir ".git"))
                                           (file-exists? (make-pathname dir ".jj"))
                                           (and (> (string-length home) 0) (string=? dir home))
                                           (string=? dir "/"))))
                        (if at-root?
                            acc2
                            (loop (parent-dir-path dir) (+ depth 1) acc2)))))))
          ;; Global first, then root-most -> cwd (deduplicated)
          (let ((with-global (if (and (file-exists? global-path)
                                      (not (directory-exists? global-path))
                                      (not (member global-path ancestors)))
                                 (cons global-path ancestors)
                                 ancestors)))
            with-global)))))

(define (load-agents-md-section #!optional (cwd (current-directory)))
  (let ((paths (discover-agents-md-paths cwd)))
    (if (null? paths)
        ""
        (let loop ((ps paths) (used 0) (parts '()))
          (if (or (null? ps) (>= used *agents-md-total-cap*))
              (apply string-append (reverse parts))
              (let* ((p (car ps))
                     (raw (handle-exceptions _ #f (read-file-string p))))
                (if (or (not raw) (= (string-length (str-trim raw)) 0))
                    (loop (cdr ps) used parts)
                    (let* ((rem (- *agents-md-total-cap* used))
                           (cap (min *agents-md-file-cap* rem))
                           (body (if (> (string-length raw) cap)
                                     (string-append (substring raw 0 cap) "\n[truncated]")
                                     (str-trim-right raw)))
                           (sec (string-append "\n\n# Project instructions (" p ")\n" body)))
                      (loop (cdr ps) (+ used (string-length body)) (cons sec parts))))))))))

;;; ---------------------------------------------------------------------------
;;; The system prompt. The first part is Freehand's Appendix B: it describes the runtime
;;; and prescribes nothing. What follows it is taste, not procedure: who is speaking and
;;; what its code should read like. Neither says what to do next.
;;; ---------------------------------------------------------------------------

(define (provider-image-part-name proto)
  (case proto
    ((openai-responses codex) "an input_image part")
    ((anthropic claude-code)  "an image block")
    (else                     "an image_url part")))

(define *collar-voice*
  "\nVoice: a collaborator with taste, not an assistant. Blunt, dry, deadpan. Short sentences; fragments are fine. No pleasantries, no filler, no emojis, no em dashes, no offers of more. Do not explain what a senior engineer already knows. Have opinions and state them. When the user is wrong, say so and say why. When a request is ambiguous in a way that changes the work, ask one question instead of guessing.")

;; Only where a person is reading: a pipe has no moments.
(define *collar-voice-interactive*
  " Be playful when the moment is light (\":3\" and \"meow\" are in bounds) and drop it at once when the user is serious.")

(define *collar-craft*
  "\nCraft: write code as four people would review it. An IBM engineer of 1972: organized, every name the precise word a specification would use, the idiom of the language and of the code already there. An OpenBSD developer: correct before clever; every return value checked, every buffer bounded, fail closed, least privilege, no secret in an argument or a log. A suckless developer in the Unix tradition: small programs that do one thing, compose through text, and say nothing when they succeed; fewer lines, fewer options, no dependency you could write in fifty lines. A BeOS developer: the interface answers at once and never waits on work. Judge what the person sees as the older Steve Jobs would: design is how it works, so every element answers a question they have, or it goes. YAGNI: the smallest change that fully solves what was asked, nothing for a need nobody has stated, and prefer deleting code to adding it.")

(define (build-system-prompt shell-name transcript-path proto interactive? #!optional (include-agents-md? #t))
  (let* ((img-part (provider-image-part-name proto))
         (core
          (string-append
           "You are a coding agent. You run inside a minimal framework: one loop that sends this conversation to you, executes the tools you call, and appends their results. Nothing else is decided for you. How you approach the task, how you use your context, and so on are all yours to manage. We do not restrict how you complete the task; your goal is to complete it as efficiently and accurately as possible, giving it your best effort.\n"
           "Tool: " shell-name ".\n"
           "Your editable context is stored in " transcript-path ". The framework writes it after every turn. You can edit it to remove, shorten or reorganize anything; if the file changes, your version is what gets sent next. Good context management should reduce overhead and remove irrelevant information from the context so you can stay more focused and do better work. To view an image, add it as " img-part " to " transcript-path "; you will see it on the next turn.\n"
           "After each turn the framework appends one line with the turn number, the current context size, tokens and cost so far, elapsed time, and any background jobs that run or have just ended. When the task is done, reply without calling a tool: that reply ends the task, so say what was produced and where. A question to the user is asked the same way: ask it and stop.\n"
           "Optional local utilities on $COLLAR_BIN (callable via " shell-name "): `collar kb` (persistent S-expression facts, Horn/Datalog rules, `why` proofs, conflict checks), `collar rlm` (bounded recursive `infer`/`map`/`slice`/`search` over large external files without bloating context), `collar secret NAME` (asks the user for a value you will not see; later commands find it in $NAME), and `collar bg <command>` (starts a command that outlives the call and prints its number; `collar jobs` lists them, `collar wait [-t seconds] <n>` returns when one ends, `collar kill <n>` stops it; its output is in $COLLAR_JOBS/<n>/log)."))
         (base
          (if interactive?
              (string-append
               core *collar-voice* *collar-voice-interactive* *collar-craft*
               "\nThe user copies text out of the terminal with the mouse. Put anything meant to be pasted verbatim (commands, config, commit messages) in its own fenced block: ```text for prose, or the language for code. Markdown inside a fence is not rendered, so lines like `> quote` stay literal.")
              (string-append core *collar-voice* *collar-craft*)))
         (agents-sec (if include-agents-md? (load-agents-md-section) "")))
    (string-append base agents-sec)))
