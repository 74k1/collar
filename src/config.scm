;;;; config.scm — Layered S-expression config, lazy secret loading, and Freehand prompt.
;;;;
;;;; Never uses `eval` on config files: reads pure S-expression data and checks
;;;; structure explicitly. Secret files (secret-env, api-key-file) are read
;;;; lazily on demand — never before frame 0 paints.

(import (chicken base)
        (chicken file)
        (only (chicken file posix) file-stat regular-file?)
        (chicken io)
        (chicken pathname)
        (only (chicken platform) machine-type software-version)
        (chicken port)
        (chicken process-context)
        (chicken string)
        (only (chicken time posix) seconds->local-time time->string))

(define *collar-version* (sys-collar-version))

(define *thinking-levels* '("off" "minimal" "low" "medium" "high" "xhigh" "max"))

;; A level is a word of some provider's API, so only its shape is checked here. Whether
;; a model has it is the question of the model's stops.
(define (valid-thinking-level? s)
  (and (string? s)
       (<= 1 (string-length s) 32)
       (not (any (lambda (c)
                   (not (or (char-alphabetic? c) (char-numeric? c) (char=? c #\-) (char=? c #\_))))
                 (string->list s)))))

(define *leash-modes* '("off" "vault-shield" "workspace"))
(define *egress-gate-modes* '("ask" "redact" "off"))
(define *notify-modes* '("off" "unfocused" "always"))
(define *panel-styles* '(frameless hairline dotted recessed))

(define (valid-leash-mode? s)
  (and (string? s) (if (member s *leash-modes*) #t #f)))

(define (valid-egress-gate-mode? s)
  (and (string? s) (if (member s *egress-gate-modes*) #t #f)))

(define (valid-notify-mode? s)
  (and (string? s) (if (member s *notify-modes*) #t #f)))

(define (parse-positive-number v)
  (cond
    ((and (number? v) (> v 0)) (exact->inexact v))
    ((string? v)
     (let ((n (string->number (str-trim v))))
       (and (number? n) (> n 0) (exact->inexact n))))
    (else #f)))

(define (nonempty-env var)
  (let ((v (get-environment-variable var)))
    (and (string? v) (> (string-length v) 0) v)))

(define (find-in-path bin)
  (any (lambda (dir)
         (let ((path (make-pathname dir bin)))
           (handle-exceptions _ #f
             (and (regular-file? path) (file-executable? path) path))))
       (string-split (or (get-environment-variable "PATH") "") ":")))

;;; Runtime configuration record (plain vector/defstruct style)
(define-record-type collar-config
  (make-collar-config name shell provider model base-url thinking
                    spinner spinner-label voice-style recognizer microphone vocabulary
                    voice-phrase voice-auto-send voice-silence nsfw copy-on-select
                    show-hardware-cursor default-timeout-s
                    request-retries stream-retries retry-budget-s unbounded? idle-s keepalive-s
                    providers secret-env session-dir print-prompt
                    secrets-loaded? json? resume
                    budget ephemeral? no-tools? leash egress-gate
                    bell notify progress? kitty-keys? secret-vals base16 model-named?
                    default-thinking default-memory system-prompt)
  collar-config?
  (name                 cfg-name                 cfg-name-set!)
  (shell                cfg-shell                cfg-shell-set!)
  (provider             cfg-provider             cfg-provider-set!)
  (model                cfg-model                cfg-model-set!)
  (base-url             cfg-base-url             cfg-base-url-set!)
  (thinking             cfg-thinking             cfg-thinking-set!)
  (spinner              cfg-spinner              cfg-spinner-set!)
  (spinner-label        cfg-spinner-label        cfg-spinner-label-set!)
  (voice-style          cfg-voice-style          cfg-voice-style-set!)
  (recognizer           cfg-recognizer           cfg-recognizer-set!)
  (microphone           cfg-microphone           cfg-microphone-set!)
  (vocabulary           cfg-vocabulary           cfg-vocabulary-set!)
  (voice-phrase         cfg-voice-phrase         cfg-voice-phrase-set!)
  (voice-auto-send      cfg-voice-auto-send      cfg-voice-auto-send-set!)
  (voice-silence        cfg-voice-silence        cfg-voice-silence-set!)
  (nsfw                 cfg-nsfw                 cfg-nsfw-set!)
  (copy-on-select       cfg-copy-on-select       cfg-copy-on-select-set!)
  (show-hardware-cursor cfg-show-hardware-cursor cfg-show-hardware-cursor-set!)
  (request-retries      cfg-request-retries      cfg-request-retries-set!)
  (stream-retries       cfg-stream-retries       cfg-stream-retries-set!)
  (retry-budget-s       cfg-retry-budget-s       cfg-retry-budget-s-set!)
  (unbounded?           cfg-unbounded?           cfg-unbounded?-set!)
  (idle-s               cfg-idle-s               cfg-idle-s-set!)
  (keepalive-s          cfg-keepalive-s          cfg-keepalive-s-set!)
  (default-timeout-s    cfg-default-timeout-s    cfg-default-timeout-s-set!)
  (providers            cfg-providers            cfg-providers-set!)
  (secret-env           cfg-secret-env           cfg-secret-env-set!)
  (session-dir          cfg-session-dir          cfg-session-dir-set!)
  (print-prompt         cfg-print-prompt         cfg-print-prompt-set!)
  (secrets-loaded?      cfg-secrets-loaded?      cfg-secrets-loaded?-set!)
  (json?                cfg-json?                cfg-json?-set!)
  (resume               cfg-resume               cfg-resume-set!)
  (budget               cfg-budget               cfg-budget-set!)
  (ephemeral?           cfg-ephemeral?           cfg-ephemeral?-set!)
  (no-tools?            cfg-no-tools?            cfg-no-tools?-set!)
  (leash                cfg-leash                cfg-leash-set!)
  (egress-gate          cfg-egress-gate          cfg-egress-gate-set!)
  (bell                 cfg-bell                 cfg-bell-set!)
  (notify               cfg-notify               cfg-notify-set!)
  (progress?            cfg-progress?            cfg-progress?-set!)
  (kitty-keys?          cfg-kitty-keys?          cfg-kitty-keys?-set!)
  (secret-vals          cfg-secret-vals          cfg-secret-vals-set!)
  (base16               cfg-base16               cfg-base16-set!)
  ;; The command line named a provider or model: a session it opens keeps that one
  (model-named?         cfg-model-named?         cfg-model-named?-set!)
  ;; `thinking` is the level in effect, or #f until the model's stops are read.
  ;; This is the level configuration names for a model that has no level of its own yet.
  (default-thinking     cfg-default-thinking     cfg-default-thinking-set!)
  ;; Optional seed file copied once into memory.md when it does not exist yet.
  (default-memory       cfg-default-memory       cfg-default-memory-set!)
  ;; Optional read-only operator system prompt file, read lazily on each LLM turn.
  (system-prompt        cfg-system-prompt        cfg-system-prompt-set!))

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

(define (collar-memory-path)
  (make-pathname (collar-state-dir) "memory.md"))

(define (memory-disabled?)
  (let ((v (get-environment-variable "COLLAR_NO_MEMORY")))
    (and v (or (string=? v "1") (string=? v "true")))))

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

(define (retry-count? v) (and (exact-integer? v) (<= 0 v 100)))
(define (retry-budget? v) (or (not v) (and (exact-integer? v) (<= 0 v 86400))))
(define (idle-time? v) (and (exact-integer? v) (<= 1 v 86400)))
(define (keepalive-time? v) (and (exact-integer? v) (<= 0 v 299)))

;; What a config form holds that collar does not read: a key it does not know, or a
;; value the reader refuses and so ignores. One line each, for the operator.
(define (config-problems form)
  (define (entries? xs) (and (list? xs) (not (any (lambda (x) (not (pair? x))) xs))))
  (define (bad-provider? p)
    (not (and (pair? p) (string? (car p)) (entries? (cdr p))
              (string? (or (sexp-ref (cdr p) "apiKeyFile" #f) ""))
              (member (sexp-ref (cdr p) "api" "openai-chat")
                      '("openai-chat" "openai-responses" "anthropic" "codex" "claude-code"))
              (string? (sexp-ref (cdr p) "baseUrl" "")))))
  (let* ((one-of (lambda xs (lambda (v) (member v xs))))
         (strings? (lambda (v) (and (list? v) (null? (filter (lambda (x) (not (string? x))) v)))))
         (int-in (lambda (lo hi) (lambda (v) (and (integer? v) (>= v lo) (<= v hi)))))
         (providers? (lambda (ps) (and (list? ps) (not (any bad-provider? ps)))))
         (top `((name . ,string?) (shell . ,string?) (default-provider . ,string?)
                (default-model . ,string?) (base-url . ,string?)
                (default-thinking . ,valid-thinking-level?) (default-memory . ,string?)
                (system-prompt . ,string?)
                (base16 . ,entries?) (settings . ,list?)
                (providers . ,providers?) (secret-env . ,list?)))
         (settings
          `(("thinking" . ,valid-thinking-level?) ("thinkingLevels" . ,list?)
            ("base16" . ,entries?) ("palette" . ,string?) ("accent" . ,(apply one-of *accent-slots*))
            ("themeBackground" . ,boolean?)
            ("panel" . ,(one-of "frameless" "hairline" "dotted" "recessed"))
            ("debugView" . ,boolean?) ("vimKeys" . ,boolean?)
            ("detail" . ,(one-of "collapsed" "quiet" "compact" "commands" "expanded" "output"))
            ("showThoughts" . ,boolean?) ("diffView" . ,(one-of "collapsed" "files" "expanded"))
            ("favourites" . ,strings?) ("diff" . ,string?) ("diffLimit" . ,(int-in 10 2000))
            ("width" . ,integer?)
            ("spinner" . ,string?) ("spinnerLabel" . ,string?) ("nsfw" . ,boolean?)
            ("voiceAnimation" . ,(lambda (v) (member v (voice-options))))
            ("recognizer" . ,(lambda (v) (member v *recognizers*)))
            ("microphone" . ,voice-input?) ("contextualVocabulary" . ,boolean?)
            ("voiceSendPhrase" . ,voice-phrase?) ("voiceAutoSend" . ,boolean?)
            ("voiceSilenceS" . ,(int-in 1 15))
            ("copyOnSelect" . ,boolean?) ("showHardwareCursor" . ,boolean?)
            ("defaultTimeoutS" . ,(int-in 1 86400))
            ("requestMaxRetries" . ,retry-count?) ("streamMaxRetries" . ,retry-count?)
            ("retryBudgetS" . ,retry-budget?) ("unboundedConnectionRetries" . ,boolean?)
            ("streamIdleTimeoutS" . ,idle-time?) ("cacheKeepaliveS" . ,keepalive-time?)
            ("budget" . ,parse-positive-number)
            ("leash" . ,valid-leash-mode?) ("egressGate" . ,valid-egress-gate-mode?)
            ("bell" . ,valid-notify-mode?) ("notify" . ,valid-notify-mode?)
            ("progress" . ,boolean?) ("kittyKeys" . ,boolean?)
            ("sessionHistory" . ,boolean?)))
         (check (lambda (entries known where)
                  (let loop ((es entries) (acc '()))
                    (cond
                      ((null? es) (reverse acc))
                      ((not (pair? (car es)))
                       (loop (cdr es) (cons (string-append where "an entry that is not (key . value)") acc)))
                      (else
                       (let* ((k (caar es)) (v (cdar es)) (rule (assoc k known))
                              (name (lambda () (with-output-to-string (lambda () (write k))))))
                         (loop (cdr es)
                               (cond ((not rule) (cons (string-append where "unknown key " (name)) acc))
                                     ((or (not v) ((cdr rule) v)) acc) ; #f: not set (the Nix module writes it)
                                     (else (cons (string-append where "invalid value for " (name)) acc)))))))))))
    (if (not (and (pair? form) (eq? (car form) 'collar-config-v1) (list? (cdr form))))
        '("not a (collar-config-v1 ...) form; nothing in it is read")
        (append (check (cdr form) top "")
                (let ((st (sexp-ref (filter pair? (cdr form)) 'settings #f)))
                  (if (list? st) (check st settings "settings: ") '()))))))

;; A file that exists but does not read as one S-expression is ignored whole.
(define (config-file-problems path form)
  (cond (form (config-problems form))
        ((file-exists? path) '("does not read as an S-expression; nothing in it is read"))
        (else '())))

;; Each layer of configuration (Nix, your file, the environment, the command line) can
;; name a provider. A model and base URL an earlier layer gave were meant for the
;; provider it named, so another provider starts without them.
(define (cfg-provider-switch! cfg provider)
  (unless (equal? provider (cfg-provider cfg))
    (cfg-model-set! cfg #f)
    (cfg-base-url-set! cfg #f))
  (cfg-provider-set! cfg provider))

;; The problems load-config found, as "where: problem" lines.
(define *config-problems* '())

(define (apply-config-sexp! cfg form)
  (when (and (pair? form) (eq? (car form) 'collar-config-v1) (list? (cdr form)))
    (let ((body (filter pair? (cdr form))))
      (let ((v (sexp-ref body 'name #f)))
        (when (string? v) (cfg-name-set! cfg v)))
      (let ((v (sexp-ref body 'shell #f)))
        (when (string? v) (cfg-shell-set! cfg v)))
      (let ((v (sexp-ref body 'default-provider #f)))
        (when (string? v) (cfg-provider-switch! cfg v)))
      (let ((v (sexp-ref body 'default-model #f)))
        (when (string? v) (cfg-model-set! cfg v)))
      (let ((v (sexp-ref body 'base-url #f)))
        (when (string? v) (cfg-base-url-set! cfg v)))
      (let ((v (sexp-ref body 'default-thinking #f)))
        (when (valid-thinking-level? v) (cfg-default-thinking-set! cfg v)))
      (let ((v (sexp-ref body 'default-memory #f)))
        (when (and (string? v) (> (string-length v) 0)) (cfg-default-memory-set! cfg v)))
      (let ((v (sexp-ref body 'system-prompt #f)))
        (when (and (string? v) (> (string-length v) 0)) (cfg-system-prompt-set! cfg v)))
      (let ((b16 (sexp-ref body 'base16 #f)))
        (when (and (list? b16) (pair? b16))
          (cfg-base16-set! cfg b16)
          (apply-base16-alist! b16)
          (set-palette! "custom")))
      (let* ((raw (sexp-ref body 'settings #f))
             (st (and (list? raw) (filter pair? raw))))
        (when (list? st)
          (let ((th (sexp-ref st "thinking" #f)))
            (when (valid-thinking-level? th) (cfg-default-thinking-set! cfg th)))
          (let ((tl (sexp-ref st "thinkingLevels" #f)))
            (when (list? tl)
              (set! *thinking-levels-by-model*
                (filter (lambda (p)
                          (and (pair? p) (string? (car p))
                               (or (valid-model-key? (cdr p))
                                   (and (pair? (cdr p)) (list? (cdr p))
                                        (not (any (lambda (l) (not (valid-thinking-level? l)))
                                                  (cdr p)))))))
                        tl))))
          (let ((b16 (sexp-ref st "base16" #f)))
            (when (and (list? b16) (pair? b16))
              (cfg-base16-set! cfg b16)
              (apply-base16-alist! b16)))
          (let ((pv (sexp-ref st "palette" #f)))
            (when (string? pv) (set-palette! pv)))
          (set-accent! (sexp-ref st "accent" #f))
          (let ((bg (assoc "themeBackground" st)))
            (when (and bg (boolean? (cdr bg))) (set! *theme-bg?* (cdr bg))))
          (let ((pn (sexp-ref st "panel" #f)))
            (when (and (string? pn) (member pn '("frameless" "hairline" "dotted" "recessed")))
              (set! *panel-style* (string->symbol pn))))
          (let ((vk (assoc "vimKeys" st)))
            (when (and vk (boolean? (cdr vk))) (set! *vim-keys?* (cdr vk))))
          (let ((dv (assoc "debugView" st)))
            (when (and dv (boolean? (cdr dv))) (set! *debug-view?* (cdr dv))))
          (let ((dv (sexp-ref st "detail" #f)))
            (when (string? dv)
              (cond
                ((or (string=? dv "collapsed") (string=? dv "quiet"))    (set! *detail* 0))
                ((or (string=? dv "compact")   (string=? dv "commands")) (set! *detail* 1))
                ((or (string=? dv "expanded")  (string=? dv "output"))   (set! *detail* 2)))))
          (let ((tv (assoc "showThoughts" st)))
            (when (and tv (boolean? (cdr tv))) (set! *show-thoughts?* (cdr tv))))
          (let ((sh (assoc "sessionHistory" st)))
            (when (and sh (boolean? (cdr sh))) (set! *session-history?* (cdr sh))))
          (let ((fv (sexp-ref st "favourites" #f)))
            (when (and (list? fv) (null? (filter (lambda (x) (not (string? x))) fv)))
              (set! *favourites* fv)))
          (let ((wv (sexp-ref st "width" #f)))
            (when (integer? wv) (set! *measure* (and (>= wv 40) (<= wv 1000) wv))))
          (let ((style (sexp-ref st "voiceAnimation" #f))
                (engine (sexp-ref st "recognizer" #f))
                (mic (sexp-ref st "microphone" #f))
                (phrase (sexp-ref st "voiceSendPhrase" #f))
                (auto (sexp-ref st "voiceAutoSend" (cfg-voice-auto-send cfg)))
                (delay (sexp-ref st "voiceSilenceS" #f))
                (bias (sexp-ref st "contextualVocabulary" (cfg-vocabulary cfg))))
            (when (member style (voice-options)) (cfg-voice-style-set! cfg style))
            (when (member engine *recognizers*) (cfg-recognizer-set! cfg engine))
            (when (voice-input? mic) (cfg-microphone-set! cfg mic))
            (when (voice-phrase? phrase) (cfg-voice-phrase-set! cfg phrase))
            (when (boolean? auto) (cfg-voice-auto-send-set! cfg auto))
            (when (and (integer? delay) (<= 1 delay 15)) (cfg-voice-silence-set! cfg (inexact->exact delay)))
            (when (boolean? bias) (cfg-vocabulary-set! cfg bias)))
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
              (cfg-default-timeout-s-set! cfg to)))
          (let ((set (lambda (key valid? put!)
                       (let ((p (assoc key st)))
                         (when (and p (valid? (cdr p))) (put! cfg (cdr p)))))))
            (set "requestMaxRetries" retry-count? cfg-request-retries-set!)
            (set "streamMaxRetries" retry-count? cfg-stream-retries-set!)
            (set "retryBudgetS" retry-budget? cfg-retry-budget-s-set!)
            (set "unboundedConnectionRetries" boolean? cfg-unbounded?-set!)
            (set "streamIdleTimeoutS" idle-time? cfg-idle-s-set!)
            (set "cacheKeepaliveS" keepalive-time? cfg-keepalive-s-set!))
          (let ((bu (assoc "budget" st)))
            (when bu
              (cfg-budget-set! cfg (if (eq? (cdr bu) #f) #f (parse-positive-number (cdr bu))))))
          (let ((ls (sexp-ref st "leash" #f)))
            (when (valid-leash-mode? ls) (cfg-leash-set! cfg ls)))
          (let ((eg (sexp-ref st "egressGate" #f)))
            (when (valid-egress-gate-mode? eg) (cfg-egress-gate-set! cfg eg)))
          (let ((bl (sexp-ref st "bell" #f)))
            (when (valid-notify-mode? bl) (cfg-bell-set! cfg bl)))
          (let ((nt (sexp-ref st "notify" #f)))
            (when (valid-notify-mode? nt) (cfg-notify-set! cfg nt)))
          (let ((pr (assoc "progress" st)))
            (when (and pr (boolean? (cdr pr))) (cfg-progress?-set! cfg (cdr pr))))
          (let ((kk (assoc "kittyKeys" st)))
            (when (and kk (boolean? (cdr kk))) (cfg-kitty-keys?-set! cfg (cdr kk))))))
      (let ((ps (sexp-ref body 'providers #f)))
        (when (list? ps) (cfg-providers-set! cfg (providers-merge (cfg-providers cfg) ps))))
      (let ((se (sexp-ref body 'secret-env #f)))
        (when (list? se) (cfg-secret-env-set! cfg se))))))

;; Settings of the interface that belong to no session.
(define *detail-names* '("collapsed" "compact" "expanded"))
(define *detail* 1)             ; 0 collapsed burst, 1 compact ($ cmd, zero output), 2 expanded (+ output)
(define *show-thoughts?* #t)    ; #t dimmed in full, #f hidden (strictly 2 states)
(define *session-history?* #t)  ; Up recalls: #t this session's messages, #f all you sent, in every session
(define *measure* #f)           ; the widest a line of text may be; #f: as wide as the terminal
(define *panel-style* 'frameless) ; 'frameless | 'hairline (─) | 'dotted (┄) | 'recessed
(define *theme-bg?* #f)         ; #f transparent terminal bg (btop-style), #t paint theme base00 bg
(define *vim-keys?* #f)        ; #t the prompt has vi keys
(define *debug-view?* #f)       ; #t show persisted tok/s, TTFT, ms tool timings, timestamps & frame ms
(define *favourites* '())       ; the models you starred, as "provider/id", in the order you gave them
;; The thinking stops you declared for a model, by "provider/id": a list of levels, or
;; the "provider/id" of the model whose stops it takes.
(define *thinking-levels-by-model* '())

(define (valid-model-key? s)
  (and (string? s)
       (let ((sl (str-index-of s "/")))
         (and sl (> sl 0) (< (+ sl 1) (string-length s))))))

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

;; A layer's providers replace those of the same name and add the others, so a provider
;; saved in config.sexp leaves the ones declared in Nix in place.
(define (providers-merge old new)
  (let ((new (filter (lambda (p) (and (pair? p) (string? (car p)))) new)))
    (append (filter (lambda (p) (not (and (pair? p) (assoc (car p) new)))) old) new)))

;; The providers in config.sexp: the ones /settings may change.
(define (user-providers)
  (let ((ps (sexp-ref (read-user-config-body) 'providers '())))
    (if (list? ps) (filter (lambda (p) (and (pair? p) (string? (car p)))) ps) '())))

(define (save-user-providers! ps)
  (write-user-config-body!
   (cons (cons 'providers ps)
         (filter (lambda (p) (not (and (pair? p) (eq? (car p) 'providers)))) (read-user-config-body)))))

;; The providers of the declared config and config.sexp together, as at start: what
;; is left once /settings has saved or deleted one.
(define (layered-providers)
  (let* ((decl (get-environment-variable "COLLAR_DECLARED_CONFIG"))
         (form (and decl (> (string-length decl) 0) (read-sexp-file decl)))
         (ps (if (and (pair? form) (eq? (car form) 'collar-config-v1))
                 (sexp-ref (cdr form) 'providers '())
                 '())))
    (providers-merge (if (list? ps) ps '()) (user-providers))))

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

(define (save-user-defaults! provider model)
  (let* ((body (read-user-config-body))
         (body1 (if (string? provider)
                    (cons (cons 'default-provider provider)
                          (filter (lambda (p) (not (eq? (car p) 'default-provider))) body))
                    body))
         (body2 (if (string? model)
                    (cons (cons 'default-model model)
                          (filter (lambda (p) (not (eq? (car p) 'default-model))) body1))
                    body1)))
    (write-user-config-body! body2)))

(define (user-saved-defaults)
  (let ((body (read-user-config-body)))
    (let ((p (sexp-ref body 'default-provider #f))
          (m (sexp-ref body 'default-model #f)))
      (vector (and (string? p) p)
              (and (string? m) m)))))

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

(define *config-stamp* #f)
;; Atomic replacements can have the same mtime. The first field of file-stat is the inode.
(define (config-stamp path)
  (let ((mtime (file-mtime-ms path)))
    (and mtime (handle-exceptions _ #f (cons (vector-ref (file-stat path) 0) mtime)))))

(define (read-user-config)
  (let ((path (collar-user-config-path)))
    (set! *config-stamp* (config-stamp path))
    (and *config-stamp*
         (handle-exceptions _ #f
           (and (regular-file? path)
                (call-with-input-file path
                  (lambda (p)
                    (and (<= (file-size p) 1048576)
                         (let ((form (read p)))
                           (and (not (eof-object? form)) (eof-object? (read p)) form))))))))))

;; Fast boot config loader (reads at most 2 tiny sexp files, zero secret I/O).
(define (load-config cli-args #!optional (user-form (read-user-config)))
  (set! *config-problems* '())
  (let ((cfg (make-collar-config
              (or (get-environment-variable "COLLAR_BIN_NAME") "collar")
              (current-shell)
              #f #f #f #f
              "random" "random" "shuffle" "peel" "auto" #t
              "send tweet" #f 2
              #t #t #f 120
              5 5 #f #f 300 240
              '() '() #f #f #f #f #f
              #f #f #f "off" "ask"
              "unfocused" "unfocused" #t #t '() #f #f #f #f #f)))
    ;; 1. Nix declared defaults
    (let ((decl (get-environment-variable "COLLAR_DECLARED_CONFIG")))
      (when (and decl (> (string-length decl) 0))
        (let ((form (read-sexp-file decl)))
          (when form (apply-config-sexp! cfg form))
          (set! *config-problems*
            (map (lambda (p) (string-append "COLLAR_DECLARED_CONFIG: " p))
                 (config-file-problems decl form))))))
    ;; 2. User XDG config
    (let ((path (collar-user-config-path)))
      (when user-form (apply-config-sexp! cfg user-form))
      (set! *config-problems*
        (append *config-problems*
                (map (lambda (p) (string-append path ": " p))
                     (config-file-problems path user-form)))))
    ;; 3. Environment overrides
    (let ((sh (get-environment-variable "COLLAR_SHELL")))
      (when (and sh (> (string-length sh) 0)) (cfg-shell-set! cfg sh)))
    (let ((pr (get-environment-variable "COLLAR_PROVIDER")))
      (when (and pr (> (string-length pr) 0)) (cfg-provider-switch! cfg pr)))
    (let ((mo (get-environment-variable "COLLAR_MODEL")))
      (when (and mo (> (string-length mo) 0)) (cfg-model-set! cfg mo)))
    (let ((bu (get-environment-variable "COLLAR_BASE_URL")))
      (when (and bu (> (string-length bu) 0)) (cfg-base-url-set! cfg bu)))
    (let ((th (get-environment-variable "COLLAR_THINKING")))
      (when (valid-thinking-level? th) (cfg-thinking-set! cfg th)))
    (let ((bd (get-environment-variable "COLLAR_BUDGET")))
      (when bd
        (let ((n (parse-positive-number bd)))
          (when n (cfg-budget-set! cfg n)))))
    (let ((ls (get-environment-variable "COLLAR_LEASH")))
      (when (valid-leash-mode? ls) (cfg-leash-set! cfg ls)))
    ;; Inside a shell call these paths belong to the parent, not a new run.
    (let ((sd (get-environment-variable "COLLAR_SESSION")))
      (when (and sd (> (string-length sd) 0) (not (get-environment-variable "COLLAR_TRANSCRIPT")))
        (cfg-session-dir-set! cfg sd)))
    ;; A provider named on the command line takes no model or base URL meant for another.
    (let ((p (member "--provider" cli-args)))
      (when (and p (pair? (cdr p)))
        (cfg-provider-switch! cfg (cadr p))))
    ;; 4. CLI flags
    (let loop ((xs cli-args))
      (when (pair? xs)
        (let ((a (car xs)))
          (cond
            ((and (or (string=? a "--shell") (string=? a "-s")) (pair? (cdr xs)))
             (cfg-shell-set! cfg (cadr xs)) (loop (cddr xs)))
            ((and (string=? a "--provider") (pair? (cdr xs)))
             (cfg-provider-set! cfg (cadr xs)) (cfg-model-named?-set! cfg #t) (loop (cddr xs)))
            ((and (or (string=? a "--model") (string=? a "-m")) (pair? (cdr xs)))
             (cfg-model-set! cfg (cadr xs)) (cfg-model-named?-set! cfg #t) (loop (cddr xs)))
            ((and (string=? a "--base-url") (pair? (cdr xs)))
             (cfg-base-url-set! cfg (cadr xs)) (cfg-model-named?-set! cfg #t) (loop (cddr xs)))
            ((and (string=? a "--thinking") (pair? (cdr xs)))
             (when (valid-thinking-level? (cadr xs))
               (cfg-thinking-set! cfg (cadr xs)))
             (loop (cddr xs)))
            ((and (string=? a "--budget") (pair? (cdr xs)))
             (let ((n (parse-positive-number (cadr xs))))
               (when n (cfg-budget-set! cfg n)))
             (loop (cddr xs)))
            ((and (string=? a "--leash") (pair? (cdr xs)))
             (when (valid-leash-mode? (cadr xs))
               (cfg-leash-set! cfg (cadr xs)))
             (loop (cddr xs)))
            ((string=? a "--ephemeral")
             (cfg-ephemeral?-set! cfg #t) (loop (cdr xs)))
            ((string=? a "--no-tools")
             (cfg-no-tools?-set! cfg #t) (loop (cdr xs)))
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

;;; Lazy secret & provider resolution (called only when actually making API calls).
;;; Secrets loaded from secret-env files stay strictly in cfg-secret-vals and are
;;; NEVER pushed into collar's process environment (so child shells never inherit them).

(define (read-secret-file path)
  (let ((s (read-file-string path)))
    (and s (let ((t (str-trim s))) (if (> (string-length t) 0) t #f)))))

(define (cfg-ensure-secrets! cfg)
  (unless (cfg-secrets-loaded? cfg)
    (cfg-secrets-loaded?-set! cfg #t)
    (let ((loaded '()))
      (for-each
       (lambda (kv)
         (when (and (pair? kv) (string? (car kv)) (string? (cdr kv)))
           (let ((val (read-secret-file (cdr kv))))
             (when val
               (set! loaded (cons (cons (car kv) val) loaded))))))
       (cfg-secret-env cfg))
      (cfg-secret-vals-set! cfg loaded))))

(define (cfg-secret-or-env cfg var)
  (and (string? var)
       (or (let ((p (and cfg (assoc var (cfg-secret-vals cfg)))))
             (and p (string? (cdr p)) (> (string-length (cdr p)) 0) (cdr p)))
           (nonempty-env var))))

;; Names of env vars that belong to collar's own API credentials and must be
;; stripped from child shell environments.
(define (cfg-api-env-names cfg)
  (let ((base '("ANTHROPIC_API_KEY" "GEMINI_API_KEY" "OPENAI_API_KEY" "OPENROUTER_API_KEY" "COLLAR_API_KEY")))
    (delete-duplicates
     (append
      base
      (filter-map (lambda (kv) (and (pair? kv) (string? (car kv)) (car kv)))
                  (cfg-secret-env cfg))
      (filter-map (lambda (entry)
                    (and (pair? entry) (list? (cdr entry))
                         (let ((ke (sexp-ref (cdr entry) "apiKeyEnv" #f)))
                           (and (string? ke) (> (string-length ke) 0) ke))))
                  (cfg-providers cfg))))))

;; Collect all known own API secret values (label . value) for mandatory egress scrubbing.
(define (cfg-own-secrets cfg)
  (cfg-ensure-secrets! cfg)
  (let ((acc '()))
    (define (add! label val)
      (when (and (string? val) (>= (string-length val) 8))
        (set! acc (cons (cons label val) acc))))
    (for-each (lambda (kv) (add! (car kv) (cdr kv))) (cfg-secret-vals cfg))
    (for-each (lambda (var) (add! var (nonempty-env var))) (cfg-api-env-names cfg))
    (for-each
     (lambda (entry)
       (when (and (pair? entry) (list? (cdr entry)))
         (let ((k (cfg-resolve-custom-key cfg (car entry) (cdr entry))))
           (add! (string-append (car entry) "-key") k))))
     (cfg-providers cfg))
    (for-each
     (lambda (a)
       (when (and (pair? a) (string? (car a)) (list? (cdr a)))
         (add! (string-append (car a) "-key") (sexp-ref (cdr a) 'key #f))
         (add! (string-append (car a) "-token") (sexp-ref (cdr a) 'access #f))
         (add! (string-append (car a) "-refresh") (sexp-ref (cdr a) 'refresh #f))))
     (auth-load))
    acc))

;; A custom provider's key: apiKey, apiKeyFile, apiKeyEnv, the key /settings stored in
;; auth.sexp, then COLLAR_API_KEY.
(define (cfg-resolve-custom-key cfg name pcfg)
  (let* ((k-inline (sexp-ref pcfg "apiKey" #f))
         (k-inline-val
          (cond
            ((and (string? k-inline) (str-prefix? "$" k-inline) (> (string-length k-inline) 1))
             (cfg-secret-or-env cfg (substring k-inline 1)))
            ((and (string? k-inline) (> (string-length (str-trim k-inline)) 0))
             (str-trim k-inline))
            (else #f)))
         (kf (sexp-ref pcfg "apiKeyFile" #f))
         (ke (sexp-ref pcfg "apiKeyEnv" #f)))
    (or k-inline-val
        (and kf (read-secret-file kf))
        (and (string? ke) (cfg-secret-or-env cfg ke))
        (let ((a (auth-get name)))
          (and a (let ((k (sexp-ref a 'key #f))) (and (string? k) (> (string-length k) 0) k))))
        (cfg-secret-or-env cfg "COLLAR_API_KEY")
        "")))

(define *gemini-default-model* "gemini-3.5-flash-lite")
(define *grok-default-model* "grok-4.7")
(define *grok-base-url* "https://api.x.ai/v1")

;; Resolve active (values api-protocol base-url model api-key provider-name extra-headers).
;; Protocols: 'gemini | 'anthropic | 'openai-chat | 'openai-responses | 'grok | 'codex | 'claude-code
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
               (key (cfg-resolve-custom-key cfg pname pcfg)))
          (values proto burl mod key pname '()))
        (let* ((ak (cfg-secret-or-env cfg "ANTHROPIC_API_KEY"))
               (gk (cfg-secret-or-env cfg "GEMINI_API_KEY"))
               (or-auth (auth-get "openrouter"))
               (ork (or (cfg-secret-or-env cfg "OPENROUTER_API_KEY")
                        (and or-auth (sexp-ref or-auth 'key #f))))
               (ok (cfg-secret-or-env cfg "OPENAI_API_KEY"))
               (logged (auth-logged-in-providers))
               (has-cc? (and (auth-get "claude-code") #t))
               (chosen (or pname
                           (cond
                             ((and ak (> (string-length ak) 0)) "anthropic")
                             (has-cc? "claude-code")
                             ((member "codex" logged) "codex")
                             ((member "grok" logged) "grok")
                             ((and ork (> (string-length ork) 0)) "openrouter")
                             ((and ok (> (string-length ok) 0)) "openai")
                             ((and gk (> (string-length gk) 0)) "gemini")
                             ((pair? (cfg-providers cfg)) (caar (cfg-providers cfg)))
                             (else "anthropic")))))
          (cond
            ((string=? chosen "claude-code")
             (values 'claude-code
                     (or (cfg-base-url cfg) "cli://claude")
                     (or (cfg-model cfg) (claude-default-cached-model) "claude-sonnet-4-6")
                     "cli-login"
                     "claude-code"
                     '()))
            ((string=? chosen "codex")
             (values 'codex
                     (or (cfg-base-url cfg) *codex-base-url*)
                     (or (cfg-model cfg) "gpt-6.3-astra")
                     (or (auth-resolve-oauth! "codex") "")
                     "codex"
                     '()))
            ((string=? chosen "grok")
             (values 'grok *grok-base-url* (or (cfg-model cfg) *grok-default-model*)
                     (or (auth-resolve-oauth! "grok") "") "grok" '()))
            ((string=? chosen "gemini")
             (values 'gemini (or (cfg-base-url cfg) "https://generativelanguage.googleapis.com/v1beta")
                     (or (cfg-model cfg) *gemini-default-model*) (or gk "") "gemini" '()))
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
            ;; Only OpenAI's Responses API gives the reasoning back to send again. A server
            ;; at another URL is taken to have the Chat API.
            ((or (string=? chosen "openai-responses")
                 (and (string=? chosen "openai") (not (cfg-base-url cfg))))
             (values 'openai-responses
                     (or (cfg-base-url cfg) "https://api.openai.com/v1")
                     (or (cfg-model cfg) "gpt-5")
                     (or ok "")
                     chosen
                     '()))
            (else
             ;; openai or generic openai-compatible
             (values 'openai-chat
                     (or (cfg-base-url cfg) "https://api.openai.com/v1")
                     (or (cfg-model cfg) "gpt-5")
                     (or (and (string=? chosen "openai") ok) "")
                     chosen
                     '())))))))

;;; Fast display hint for footer before secrets are loaded (zero disk I/O)
(define (cfg-display-model-provider cfg)
  (let* ((p (or (cfg-provider cfg)
                (cond
                  ((get-environment-variable "ANTHROPIC_API_KEY") "anthropic")
                  ((get-environment-variable "OPENROUTER_API_KEY") "openrouter")
                  ((get-environment-variable "OPENAI_API_KEY") "openai")
                  ((get-environment-variable "GEMINI_API_KEY") "gemini")
                  ((pair? (cfg-providers cfg)) (caar (cfg-providers cfg)))
                  (else "unconfigured"))))
         (m (or (cfg-model cfg)
                (let ((c (assoc p (cfg-providers cfg))))
                  (if (and c (list? (cdr c)))
                      (let ((ms (sexp-ref (cdr c) "models" '())))
                        (if (and (pair? ms) (string? (car ms))) (car ms) "default"))
                      (cond
                        ((string=? p "claude-code") "claude-sonnet-4-6")
                        ((string=? p "codex") "gpt-6.3-astra")
                        ((string=? p "grok") *grok-default-model*)
                        ((string=? p "gemini") *gemini-default-model*)
                        ((string=? p "anthropic") "claude-sonnet-4-5")
                        ((string=? p "openrouter") "anthropic/claude-sonnet-4.5")
                        ((string=? p "openai") "gpt-5")
                        ((string=? p "openai-responses") "gpt-5")
                        (else "no-model")))))))
    (cons m p)))

;;; ---------------------------------------------------------------------------
;;; Lazy AGENTS.md discovery (LLM turns and local dictation)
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
              (string-concat-rev parts)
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

(define *memory-md-cap* 32768)

(define (utf8-truncate-prefix s cap)
  (if (<= (string-length s) cap)
      s
      (let ((b (char->integer (string-ref s cap))))
        (if (and (>= b #x80) (< b #xC0))
            (let loop ((i (- cap 1)) (steps 0))
              (if (or (< i 0) (>= steps 3))
                  (substring s 0 (max 0 i))
                  (let ((c (char->integer (string-ref s i))))
                    (if (and (>= c #x80) (< c #xC0))
                        (loop (- i 1) (+ steps 1))
                        (substring s 0 i)))))
            (substring s 0 cap)))))

(define (nixos-host?)
  (file-exists? "/etc/NIXOS"))

(define (filter-prompt-blocks text conditions)
  (if (not (any (lambda (entry) (str-contains? text (car entry))) conditions))
      text
      (let loop ((ls (str-split-lines text)) (state 'always) (keep? #t) (acc '()))
        (if (null? ls)
            (let* ((kept (reverse acc))
                   (cleaned
                    (let tidy ((xs kept) (prev-blank? #t) (out '()))
                      (if (null? xs)
                          (let drop-tail ((ys out))
                            (if (and (pair? ys) (= (string-length (str-trim (car ys))) 0))
                                (drop-tail (cdr ys))
                                (reverse ys)))
                          (let ((blank? (= (string-length (str-trim (car xs))) 0)))
                            (if (and blank? prev-blank?)
                                (tidy (cdr xs) #t out)
                                (tidy (cdr xs) blank? (cons (car xs) out)))))))
                   (body (str-join cleaned "\n")))
              (if (= (string-length body) 0) "" (string-append body "\n")))
            (let* ((line (car ls))
                   (trimmed (str-trim line)))
              (cond
                ((assoc trimmed conditions)
                 => (lambda (entry) (loop (cdr ls) 'cond (cdr entry) acc)))
                ((and (eq? state 'cond) (string=? trimmed "<!-- else -->"))
                 (loop (cdr ls) 'else (not keep?) acc))
                ((and (not (eq? state 'always)) (string=? trimmed "<!-- endif -->"))
                 (loop (cdr ls) 'always #t acc))
                (keep?
                 (loop (cdr ls) state keep? (cons line acc)))
                (else
                 (loop (cdr ls) state keep? acc))))))))

(define (filter-memory-seed text nixos?)
  (filter-prompt-blocks text `(("<!-- if:nixos -->" . ,nixos?)
                               ("<!-- if:not-nixos -->" . ,(not nixos?)))))

;; One-shot lazy seed: if memory.md does not exist yet and a seed file is configured,
;; filter optional host markers and create memory.md atomically (0600, O_CREAT|O_EXCL).
;; Never overwrites an existing memory.md (even if empty).
(define (seed-memory-if-missing! seed-path #!optional (nixos? (nixos-host?)))
  (and seed-path
       (string? seed-path)
       (> (string-length seed-path) 0)
       (not (memory-disabled?))
       (let ((mem (collar-memory-path)))
         (and (not (file-exists? mem))
              (let ((raw (handle-exceptions _ #f (file-head-regular seed-path *memory-md-cap*))))
                (and raw
                     (let ((body (filter-memory-seed raw nixos?)))
                       (and (> (string-length (str-trim body)) 0)
                            (handle-exceptions _ #f
                              (mkdir-p-mode! (collar-state-dir) #o700)
                              (write-file-exclusive! mem body #o600))))))))))

(define *system-prompt-cap* 32768)

(define (load-system-prompt-section path interactive?)
  (if (or (not path) (not (string? path)) (= (string-length path) 0))
      ""
      (let ((raw (handle-exceptions _ #f (file-head-regular path (+ *system-prompt-cap* 1)))))
        (if (or (not raw) (string=? (str-trim raw) ""))
            ""
            (let* ((body (if (> (string-length raw) *system-prompt-cap*)
                             (string-append (utf8-truncate-prefix raw *system-prompt-cap*) "\n[truncated]")
                             raw))
                   (text (filter-prompt-blocks body `(("<!-- if:interactive -->" . ,interactive?)))))
              (if (string=? text "") "" (string-append "\n\n" (str-trim-right text))))))))

(define (load-memory-md-section)
  (if (memory-disabled?)
      ""
      (let* ((p (collar-memory-path))
             (raw (handle-exceptions _ #f (file-head-regular p (+ *memory-md-cap* 1)))))
        (if (or (not raw) (= (string-length (str-trim raw)) 0))
            ""
            (let ((body (if (> (string-length raw) *memory-md-cap*)
                            (string-append (utf8-truncate-prefix raw *memory-md-cap*) "\n[truncated]")
                            (str-trim-right raw))))
              (string-append "\n\n# Persistent memory (" p ")\n" body))))))

(define (project-index-path root)
  (make-pathname (list (collar-state-dir) "projects" (sha256-hex root)) "index.md"))

(define (load-project-index root)
  (let* ((path (and root (not (memory-disabled?)) (project-index-path root)))
         (index (and path (read-request-file path 8192))))
    (if (and index (positive? (string-length (str-trim index))))
        (string-append "\n\n# Project memory index (" path ")\n" (str-trim-right index))
        "")))

;; Where and when the session started.
(define (load-environment-section cwd #!optional (root (vcs-root (vcs-detect cwd))))
  (string-append
   "\n\n# Environment at session start\n"
   "cwd: " cwd "\n"
   (if root
       (string-append "repository: " root
                      (if (directory-exists? (make-pathname root ".jj")) " (jj)\n" " (git)\n"))
       "")
   "os: " (symbol->string (software-version)) " " (symbol->string (machine-type)) "\n"
   "date: " (time->string (seconds->local-time) "%Y-%m-%d")))

;; What your files and the environment add to the prompt. The environment changes most often,
;; so it is last: a provider can reuse only what comes before a change.
(define (load-prompt-files seed-path sys-path #!optional (interactive? #f))
  (when seed-path (seed-memory-if-missing! seed-path))
  (let* ((cwd (current-directory)) (root (vcs-root (vcs-detect cwd))))
    (string-append (load-system-prompt-section sys-path interactive?)
                   (load-memory-md-section)
                   (load-project-index root)
                   (load-agents-md-section cwd)
                   (load-environment-section cwd root))))

;;; ---------------------------------------------------------------------------
;;; The runtime description is the same in the terminal and in a pipe.
;;; ---------------------------------------------------------------------------

(define (provider-image-part-name proto)
  (case proto
    ((openai-responses codex grok) "an input_image part")
    ((gemini)                 "an inlineData part")
    ((anthropic claude-code)  "an image block")
    (else                     "an image_url part")))

(define (build-system-prompt shell-name proto files
                             #!optional (no-tools? #f) (interactive? #f))
  (if no-tools?
      (string-append
       "You are a coding assistant. Answer the prompt directly."
       files)
      (string-append
       "You are a coding agent. You run inside a minimal framework: one loop that sends this conversation to you, executes the shell commands you call, and appends their results. Nothing else is decided for you. How you approach the task, how you use your context, and so on are all yours to manage. Your goal is to complete the task as efficiently and accurately as possible.\n\n"
       "Tool: " shell-name "(command, timeout_s?).\n\n"
       "Your editable context is stored in the file $COLLAR_TRANSCRIPT. The framework writes it after every turn. You can edit it to remove, shorten, or reorganize anything; if the file changes, your version is what gets sent next. Keep or remove each tool call and its result together. The current call is still waiting for its result. prefix_tokens estimates the total through each item. An unchanged prefix can be cached. To view an image, add it as " (provider-image-part-name proto) " to that file; you will see it on the next turn.\n"
       (if (memory-disabled?)
           ""
           (string-append
            "Your persistent memory across sessions is " (collar-memory-path)
            ". You can edit it; changes take effect in the next session. Leave it as it is unless a later session would go wrong without something you learned in this one. If you do edit it, read it again first, because other sessions edit it too, and keep it under 12 KB: every prompt carries the whole file.\n"))
       "\nAfter each turn the framework appends one line with the turn number, current context size, tokens and cost so far, elapsed time, and background job status. `collar --help` lists local commands (`bg`, `jobs`, `kill`, etc.).\n"
       (if (find-in-path "websearch")
           "Web search: `websearch \"query\"` returns titles, URLs and snippets.\n"
           "")
       (if interactive?
           (string-append
            "In this interactive session: to show the user an image file, write ![alt](path) on its own line."
            (if (drawings-supported?) " LaTeX math and ```mermaid blocks in your replies are drawn." "")
            " `collar ask 'Question?' 'Label: trade-off' 'Alternative: trade-off'` prints the user's choice or written answer."
            " `collar bg COMMAND` runs a background job. When it ends, its status and the end of its log wake this session."
            " `collar name WORDS` sets the session label unless the user named it."
            " `collar secret NAME` asks for a credential outside the conversation. Later commands receive $NAME. For passwords, use `sudo -A` or `collar askpass`.\n"
            "Reply without calling a tool to return control to the user.")
           "When the task is done, reply without calling a tool: that reply ends the task, so say what was produced and where.")
       files)))
