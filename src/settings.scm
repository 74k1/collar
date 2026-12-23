;;;; settings.scm — /settings tabs (Appearance, Transcript, Terminal, Agent & Safety, Providers) and safety docks.

(import (chicken base)
        (chicken file)
        (chicken format)
        (chicken pathname)
        (chicken port)
        (chicken process-context)
        (chicken string)
        (srfi 4))

;;; ---------------------------------------------------------------------------
;;; Settings: 4 idiomatic tabs (Appearance · Transcript · Terminal · Agent & Safety)
;;; ---------------------------------------------------------------------------

(define *timeout-steps* '(30 60 120 300 600 1800 3600))
(define *budget-steps* '(#f 0.5 1.0 2.5 5.0 10.0 25.0))
(define *settings-tab-names* '("Appearance" "Transcript" "Terminal" "Agent & Safety" "Providers"))

(define (cycle-in-list lst cur dir)
  (let* ((n (length lst))
         (at (let loop ((xs lst) (i 0))
               (cond ((null? xs) 0)
                     ((equal? (car xs) cur) i)
                     (else (loop (cdr xs) (+ i 1)))))))
    (list-ref lst (modulo (+ at (if (< dir 0) -1 1)) n))))

;; Each row: #(label value-thunk act! description)
(define (settings-tab-rows tab-idx cfg)
  (let ((toggle (lambda (label key desc get set! #!optional (on-change #f))
                  (vector label
                          (lambda (cfg) (if (get cfg) "on" "off"))
                          (lambda (ts dir)
                            (let ((cfg (ts-cfg ts)))
                              (set! cfg (not (get cfg)))
                              (when on-change (on-change ts (get cfg)))
                              (handle-exceptions _ #f (save-user-setting! key (get cfg)))))
                          desc))))
    (case tab-idx
      ((0) ;; Appearance
       (list
        (vector "theme"
                (lambda (cfg) *palette-name*)
                (lambda (ts dir)
                  (if (= dir 0)
                      (tui-open-palette-picker! ts)
                      (tui-choose-palette! ts (cycle-in-list (available-palette-names) *palette-name* dir))))
                "Base16 color palette, custom Stylix base16, or ANSI-16 terminal colors (enter lists them)")
        (vector "accent"
                (lambda (cfg) (string-append (car *accent*) " " (theme-fg 'accent "██")))
                (lambda (ts dir)
                  (if (= dir 0)
                      (tui-open-setting-picker!
                       ts "accent"
                       (map (lambda (p) (vector (car p) (car p) (theme-fg (cdr p) "██") #f)) *accent-roles*)
                       (car *accent*) tui-choose-accent! set-accent!)
                      (tui-choose-accent! (cycle-in-list *accent-slots* (car *accent*) dir))))
                "One theme color for the prompt and selection. Code colors do not change.")
        (vector "background"
                (lambda (cfg) (if *theme-bg?* "theme" "transparent"))
                (lambda (ts dir)
                  (set! *theme-bg?* (not *theme-bg?*))
                  (ts-prev-screen-set! ts #f)
                  (handle-exceptions _ #f (save-user-setting! "themeBackground" *theme-bg?*)))
                "Keep terminal background transparent (btop-style) or paint palette base00")
        (vector "panel chrome"
                (lambda (cfg) (symbol->string *panel-style*))
                (lambda (ts dir)
                  (set! *panel-style* (cycle-in-list *panel-styles* *panel-style* dir))
                  (ts-prev-screen-set! ts #f)
                  (handle-exceptions _ #f (save-user-setting! "panel" (symbol->string *panel-style*))))
                "Prompt & dock divider: frameless (default), hairline (─), dotted (┄), or recessed")
        (vector "spinner"
                (lambda (cfg) (let ((s (or (cfg-spinner cfg) "random"))) (if (string=? s "random") "shuffle" s)))
                (lambda (ts dir)
                  (if (= dir 0)
                      (tui-open-spinner-picker! ts)
                      (tui-choose-spinner! ts (cycle-in-list (cons "random" (spinner-all-names))
                                                             (or (cfg-spinner (ts-cfg ts)) "random") dir))))
                "Working animation frames (enter lists them)")
        (vector "thinking label"
                (lambda (cfg) (let ((s (or (cfg-spinner-label cfg) "random"))) (if (string=? s "random") "shuffle" s)))
                (lambda (ts dir)
                  (if (= dir 0)
                      (tui-open-label-picker! ts)
                      (tui-choose-label! ts (cycle-in-list (cons "random" (thinking-all-labels (cfg-nsfw (ts-cfg ts))))
                                                           (or (cfg-spinner-label (ts-cfg ts)) "random") dir))))
                "Working status phrase shown next to the spinner (enter lists them)")
        (toggle "spicy labels" "nsfw" "Include bold phrases when shuffling thinking labels" cfg-nsfw cfg-nsfw-set!)
        (vector "measure"
                (lambda (cfg) (if *measure* (string-append (number->string *measure*) " cols") "terminal width"))
                (lambda (ts dir)
                  (let ((next (cycle-in-list '(#f 80 100 120) *measure* dir)))
                    (set! *measure* next)
                    (ts-prev-screen-set! ts #f)
                    (handle-exceptions _ #f (save-user-setting! "width" (or next 0)))))
                "Maximum column width for transcript text")))
      ((1) ;; Transcript
       (list
        (vector "commands"
                (lambda (cfg) (list-ref *detail-names* *detail*))
                (lambda (ts dir)
                  (tui-set-detail! ts (+ *detail* (if (< dir 0) -1 1)))
                  (handle-exceptions _ #f (save-user-setting! "detail" (list-ref *detail-names* *detail*))))
                "Default command view cycled by Ctrl+O: collapsed, compact, or expanded")
        (vector "thoughts"
                (lambda (cfg) (if *show-thoughts?* "shown" "hidden"))
                (lambda (ts dir)
                  (tui-set-show-thoughts! ts (not *show-thoughts?*))
                  (handle-exceptions _ #f (save-user-setting! "showThoughts" *show-thoughts?*)))
                "Show model reasoning dimmed inline with ~ (toggled by Ctrl+T)")
        (vector "debug view"
                (lambda (cfg) (if *debug-view?* "on" "off"))
                (lambda (ts dir)
                  (set! *debug-view?* (not *debug-view?*))
                  (handle-exceptions _ #f (save-user-setting! "debugView" *debug-view?*)))
                "Show persisted tok/s, TTFT, exact ms tool timings, timestamps, and frame paint ms")))
      ((2) ;; Terminal
       (list
        (toggle "copy on select" "copyOnSelect" "Auto-copy mouse drag selections via clipboard / OSC 52"
                cfg-copy-on-select cfg-copy-on-select-set!)
        (toggle "hardware cursor" "showHardwareCursor" "Show terminal cursor in editor instead of reverse block"
                cfg-show-hardware-cursor cfg-show-hardware-cursor-set!)
        (vector "bell"
                (lambda (cfg) (cfg-bell cfg))
                (lambda (ts dir)
                  (let* ((cfg (ts-cfg ts))
                         (next (cycle-in-list *notify-modes* (cfg-bell cfg) dir)))
                    (cfg-bell-set! cfg next)
                    (handle-exceptions _ #f (save-user-setting! "bell" next))))
                "Ring terminal BEL (\\a) on run end and interactive prompts")
        (vector "notifications"
                (lambda (cfg) (cfg-notify cfg))
                (lambda (ts dir)
                  (let* ((cfg (ts-cfg ts))
                         (next (cycle-in-list *notify-modes* (cfg-notify cfg) dir)))
                    (cfg-notify-set! cfg next)
                    (handle-exceptions _ #f (save-user-setting! "notify" next))))
                "Desktop notification (OSC 777 / 9 / 99) on run end and interactive prompts")
        (toggle "progress bar" "progress" "Emit OSC 9;4 terminal tab progress while working or waiting"
                cfg-progress? cfg-progress?-set!
                (lambda (ts on?) (unless on? (tui-emit-progress! ts 'clear))))
        (toggle "kitty keyboard" "kittyKeys" "Progressive Kitty keyboard protocol (instant Esc, modified Enter)"
                cfg-kitty-keys? cfg-kitty-keys?-set!
                (lambda (ts on?)
                  (tty-set-kitty-active! on?)
                  (tty-write-all (if on? TERM-KITTY-ON TERM-KITTY-OFF))))
        (toggle "session history" "sessionHistory" "Up recalls the messages of this session; off: all you sent, in every session"
                (lambda (cfg) *session-history?*)
                (lambda (cfg on?) (set! *session-history?* on?)))))
      ((3) ;; Agent & Safety
       (list
        (vector "model"
                (lambda (cfg) (let ((mp (cfg-display-model-provider cfg))) (string-append (car mp) " · " (cdr mp))))
                (lambda (ts dir) (tui-open-models-panel! ts ""))
                "Active provider and model (opens /models; Alt+N cycles favourites)")
        (vector "thinking effort"
                (lambda (cfg) (or (cfg-thinking cfg) "off"))
                (lambda (ts dir) (tui-open-thinking-panel! ts))
                "Reasoning effort level (opens /thinking slider)")
        (vector "command timeout"
                (lambda (cfg) (fmt-duration (cfg-default-timeout-s cfg)))
                (lambda (ts dir)
                  (let* ((cfg (ts-cfg ts))
                         (next (cycle-in-list *timeout-steps* (cfg-default-timeout-s cfg) dir)))
                    (cfg-default-timeout-s-set! cfg next)
                    (handle-exceptions _ #f (save-user-setting! "defaultTimeoutS" next))))
                "Default timeout_s for shell tool commands")
        (vector "session budget"
                (lambda (cfg) (let ((b (cfg-budget cfg)))
                                (if (and (number? b) (> b 0)) (string-append "$" (fmt-fixed b 2)) "unlimited")))
                (lambda (ts dir)
                  (let* ((cfg (ts-cfg ts))
                         (next (cycle-in-list *budget-steps* (cfg-budget cfg) dir)))
                    (cfg-budget-set! cfg next)
                    (when (ts-session ts) (ss-budget-set! (ts-session ts) next))
                    (handle-exceptions _ #f (save-user-setting! "budget" next))))
                "Pause before dispatching a turn once session spend reaches this USD cap")
        (vector "egress secret gate"
                (lambda (cfg) (cfg-egress-gate cfg))
                (lambda (ts dir)
                  (let* ((cfg (ts-cfg ts))
                         (next (cycle-in-list *egress-gate-modes* (cfg-egress-gate cfg) dir)))
                    (cfg-egress-gate-set! cfg next)
                    (handle-exceptions _ #f (save-user-setting! "egressGate" next))))
                "Check tool output for secrets before sending to remote APIs (ask, redact, off)")
        (vector "landlock leash"
                (lambda (cfg) (if (sys-landlock-supported?)
                                  (cfg-leash cfg)
                                  (string-append (cfg-leash cfg) " (unsupported kernel)")))
                (lambda (ts dir)
                  (let* ((cfg (ts-cfg ts))
                         (next (cycle-in-list *leash-modes* (cfg-leash cfg) dir)))
                    (cfg-leash-set! cfg next)
                    (handle-exceptions _ #f (save-user-setting! "leash" next))))
                "Linux Landlock child-shell sandbox (off allows local setuid sudo; vault-shield blocks ~/.ssh etc.)")))
      (else (provider-rows cfg)))))

(define (tui-open-settings! ts #!optional (tab 0))
  (tui-close-panels! ts)
  (set! *provider-form* #f)
  (set! *provider-delete* #f)
  (set! *settings-query* "")
  (ts-settings-set! ts (cons tab 0))
  (ts-dirty?-set! ts #t))

;; Typed text. While it is not empty the panel shows the rows of every tab whose label
;; holds its letters in order, then the rows whose description holds it.
(define *settings-query* "")

;; The rows shown, as (tab . row).
(define (settings-shown-rows tab cfg)
  (let ((q *settings-query*))
    (if (string=? q "")
        (map (lambda (r) (cons tab r)) (settings-tab-rows tab cfg))
        (let* ((all (let loop ((t (- (length *settings-tab-names*) 1)) (acc '()))
                      (if (< t 0)
                          acc
                          (loop (- t 1) (append (map (lambda (r) (cons t r)) (settings-tab-rows t cfg)) acc)))))
               (by-label (filter (lambda (tr) (fuzzy-score q (vector-ref (cdr tr) 0))) all)))
          (append by-label
                  (filter (lambda (tr) (and (not (memq tr by-label))
                                            (str-contains? (string-downcase (vector-ref (cdr tr) 3))
                                                           (string-downcase q))))
                          all))))))

(define (settings-render ts width)
  (let* ((st (ts-settings ts))
         (tab (car st))
         (q *settings-query*)
         (shown (settings-shown-rows tab (ts-cfg ts)))
         (n (length shown))
         (idx (max 0 (min (cdr st) (- n 1))))
         (cur (and (> n 0) (list-ref shown idx)))
         (dim (lambda (s) (theme-fg 'dim s)))
         (label-w (list-max (map (lambda (tr) (string-length (vector-ref (cdr tr) 0))) shown) 0))
         (desc (cond ((not cur) "")
                     ((and *provider-delete* (equal? *provider-delete* (vector-ref (cdr cur) 0)))
                      (string-append "Delete again deletes " *provider-delete* " and its stored key"))
                     ((string=? q "") (vector-ref (cdr cur) 3))
                     (else (string-append (list-ref *settings-tab-names* (car cur)) " · " (vector-ref (cdr cur) 3)))))
         (tab-rows (render-tab-bar "Settings" *settings-tab-names* (if (string=? q "") tab -1) width)))
    (wrap-panel-chrome
     (map (lambda (l) (truncate-to-width l width "…"))
          (append
           (cons "" tab-rows)
           (list "")
           (if *provider-form*
               (provider-form-lines)
               (append
                 (if (string=? q "")
                     '()
                     (list (string-append " " (theme-fg 'accent "┃ ") q "\x1b[7m \x1b[27m")))
                 (if (= n 0)
                     (list (string-append "   " (dim "No setting matches")))
                     '())
                 (let loop ((rs (map cdr shown)) (i 0) (acc '()))
                   (if (null? rs)
                       (reverse acc)
                       (let* ((r (car rs)) (sel? (= i idx)) (label (vector-ref r 0)))
                         (loop (cdr rs) (+ i 1)
                               (cons (string-append " " (if sel? (theme-fg 'accent "›") " ") " "
                                                    (theme-fg (if sel? 'accent 'text) label)
                                                    (make-string (+ 3 (- label-w (string-length label))) #\space)
                                                    (theme-fg (if sel? 'strong 'muted) ((vector-ref r 1) (ts-cfg ts))))
                                     acc)))))
                 (list ""
                       (string-append "   " (theme-fg 'muted desc)))))))
     width)))

(define (tui-handle-settings-key! ts key)
  (let* ((st (ts-settings ts))
         (tab (car st))
         (ntabs (length *settings-tab-names*))
         (q *settings-query*)
         (shown (settings-shown-rows tab (ts-cfg ts)))
         (n (length shown))
         (idx (max 0 (min (cdr st) (- n 1))))
         (cur (and (> n 0) (list-ref shown idx)))
         (act! (if cur (vector-ref (cdr cur) 2) (lambda (ts dir) #f)))
         (label (and cur (vector-ref (cdr cur) 0)))
         (deleting *provider-delete*)
         (query! (lambda (s) (set! *settings-query* s) (ts-settings-set! ts (cons tab 0)))))
    (set! *provider-delete* #f)
    (cond
      ((eq? key 'ctrl-v) (tui-paste-clipboard! ts))
      (*provider-form* (tui-handle-provider-form-key! ts key))
      ((and (eq? key 'delete) cur (= (car cur) 4) (assoc label (user-providers)))
       (if (equal? deleting label)
           (provider-delete! ts label)
           (set! *provider-delete* label)))
      ((and (eq? key 'esc) (not (string=? q ""))) (query! ""))
      ((or (eq? key 'esc) (eq? key 'ctrl-c)) (ts-settings-set! ts #f))
      ((memq key '(tab shift-tab))
       (set! *settings-query* "")
       (ts-settings-set! ts (cons (modulo ((if (eq? key 'tab) + -) tab 1) ntabs) 0)))
      ((eq? key 'backspace)
       (when (> (string-length q) 0)
         (query! (substring q 0 (utf8-prev-index q (string-length q))))))
      ((and (equal? key " ") (string=? q "")) (act! ts 1))
      ((string? key) (query! (string-append q key)))
      ((not cur) #f)
      ((eq? key 'up)        (ts-settings-set! ts (cons tab (modulo (- idx 1) n))))
      ((eq? key 'down)      (ts-settings-set! ts (cons tab (modulo (+ idx 1) n))))
      ((eq? key 'left)      (act! ts -1))
      ((or (eq? key 'right) (eq? key 'enter)) (act! ts (if (eq? key 'enter) 0 1))))
    (ts-dirty?-set! ts #t)))

;;; ---------------------------------------------------------------------------
;;; Settings: Providers tab
;;; ---------------------------------------------------------------------------

(define *builtin-providers* '("anthropic" "openai" "openrouter" "codex" "claude-code"))
(define *provider-apis* '("openai-chat" "openai-responses" "anthropic"))

;; The add or edit form: #(field name api base-url key editing error), field 0..3,
;; editing the name of the saved provider being changed or #f.
(define *provider-form* #f)
;; The saved provider a first `d` selected for deletion.
(define *provider-delete* #f)

(define (provider-stored-key? name)
  (let ((a (auth-get name)))
    (and a (string? (sexp-ref a 'key #f)) #t)))

(define (provider-key-label name pc)
  (let ((nonempty (lambda (k) (let ((v (sexp-ref pc k #f))) (and (string? v) (> (string-length v) 0) v)))))
    (cond ((nonempty "apiKey")         "key")
          ((nonempty "apiKeyFile")     "key file")
          ((nonempty "apiKeyEnv")      => identity)
          ((provider-stored-key? name) "key")
          (else                        #f))))

(define (provider-rows cfg)
  (let* ((saved (user-providers))
         (env-key? (lambda (var) (let ((k (cfg-secret-or-env cfg var))) (and k (> (string-length k) 0)))))
         (signed-in? (lambda (name) (and (auth-get name) #t)))
         (login (lambda (name)
                  (lambda (ts dir)
                    (when (= dir 0)
                      (ts-settings-set! ts #f)
                      (tui-start-login! ts name))))))
    (append
     (list
      (vector "anthropic"
              (lambda (cfg) (if (env-key? "ANTHROPIC_API_KEY") "ANTHROPIC_API_KEY" "no key"))
              (lambda (ts dir) #f)
              "Key from ANTHROPIC_API_KEY, in secretEnv or the environment")
      (vector "openai"
              (lambda (cfg) (if (env-key? "OPENAI_API_KEY") "OPENAI_API_KEY" "no key"))
              (lambda (ts dir) #f)
              "Key from OPENAI_API_KEY, in secretEnv or the environment")
      (vector "openrouter"
              (lambda (cfg) (cond ((signed-in? "openrouter") "signed in")
                                  ((env-key? "OPENROUTER_API_KEY") "OPENROUTER_API_KEY")
                                  (else "not signed in")))
              (login "openrouter")
              "Enter signs in. /usage shows the credits")
      (vector "codex"
              (lambda (cfg) (if (signed-in? "codex") "signed in" "not signed in"))
              (login "codex")
              "Enter signs in with ChatGPT")
      (vector "claude-code"
              (lambda (cfg) (if (signed-in? "claude-code") "claude CLI" "not set up"))
              (login "claude-code")
              "Enter signs the claude CLI in. /usage shows the plan, or that the CLI is signed out"))
     (map (lambda (p)
            (let ((name (car p)) (pc (cdr p)) (mine? (assoc (car p) saved)))
              (vector name
                      (lambda (cfg)
                        (let ((kl (provider-key-label name pc)))
                          (string-append (sexp-ref pc "api" "openai-chat") " · " (sexp-ref pc "baseUrl" "")
                                         (if kl (string-append " · " kl) ""))))
                      (lambda (ts dir)
                        (when (and mine? (= dir 0))
                          (set! *provider-form*
                                (vector 0 name (sexp-ref pc "api" "openai-chat") (sexp-ref pc "baseUrl" "")
                                        "" name #f))))
                      (if mine?
                          "Enter edits. Delete twice deletes"
                          "Declared outside config.sexp. Change it there"))))
          (filter (lambda (p) (and (pair? p) (string? (car p)) (list? (cdr p))
                                   (not (member (car p) *builtin-providers*))))
                  (cfg-providers cfg)))
     (list (vector "+ add" (lambda (cfg) "")
                   (lambda (ts dir)
                     (when (= dir 0)
                       (set! *provider-form* (vector 0 "" "openai-chat" "" "" #f #f))))
                   "A server that speaks the OpenAI or Anthropic API")))))

(define (provider-name-ok? s)
  (and (> (string-length s) 0)
       (not (any (lambda (c) (not (or (char-alphabetic? c) (char-numeric? c) (memv c '(#\. #\_ #\-)))))
                 (string->list s)))))

;; Why the form's current field cannot be accepted, or #f.
(define (provider-form-error f cfg)
  (let ((name (vector-ref f 1)) (url (vector-ref f 3)))
    (case (vector-ref f 0)
      ((0) (cond ((not (provider-name-ok? name)) "A name of letters, digits, . _ or -")
                 ((member name *builtin-providers*) "That is the name of a built-in provider")
                 ((and (not (equal? name (vector-ref f 5))) (assoc name (cfg-providers cfg)))
                  "A provider of that name exists")
                 (else #f)))
      ((2) (if (and (or (str-prefix? "http://" url) (str-prefix? "https://" url))
                    (not (any char-whitespace? (string->list url))))
               #f
               "A URL that starts with http:// or https://"))
      (else #f))))

(define (provider-form-lines)
  (let* ((f *provider-form*)
         (field (vector-ref f 0))
         (editing (vector-ref f 5))
         (prev (and editing (let ((p (assoc editing (user-providers)))) (and p (cdr p)))))
         (key-src (and editing (provider-key-label editing (or prev '()))))
         (key (vector-ref f 4))
         (shown (vector (vector-ref f 1)
                        (if (= field 1) (string-append "‹ " (vector-ref f 2) " ›") (vector-ref f 2))
                        (vector-ref f 3)
                        (cond ((> (string-length key) 0) (str-repeat "•" (string-length key)))
                              ((= field 3) "")
                              ((equal? key-src "key") "stored")
                              (key-src key-src)
                              (else "none"))))
         (help (vector "The name /models and --provider use"
                       "Left and Right choose the API the server speaks"
                       "The URL the API paths go under, such as https://host/v1"
                       (if key-src
                           "Stored in auth.sexp, not config.sexp. Empty keeps the current key"
                           "Stored in auth.sexp, not config.sexp. Empty: no key, as for a local server")))
         (row (lambda (i label)
                (let ((on? (= i field)))
                  (string-append " " (if on? (theme-fg 'accent "›") " ") " "
                                 (theme-fg (if on? 'accent 'text) label)
                                 (make-string (- 12 (string-length label)) #\space)
                                 (theme-fg (if on? 'strong 'muted) (vector-ref shown i))
                                 (if (and on? (not (= i 1))) "\x1b[7m \x1b[27m" ""))))))
    (list (row 0 "name") (row 1 "api") (row 2 "base URL") (row 3 "key")
          ""
          (string-append "   " (if (vector-ref f 6)
                                   (theme-fg 'error (vector-ref f 6))
                                   (theme-fg 'muted (vector-ref help field)))))))

(define (tui-handle-provider-form-key! ts key)
  (let* ((f *provider-form*)
         (field (vector-ref f 0))
         (slot (case field ((0) 1) ((2) 3) ((3) 4) (else #f))))
    (vector-set! f 6 #f)
    (cond
      ((or (eq? key 'esc) (eq? key 'ctrl-c)) (set! *provider-form* #f))
      ((and (= field 1) (memq key '(left right)))
       (vector-set! f 2 (cycle-in-list *provider-apis* (vector-ref f 2) (if (eq? key 'left) -1 1))))
      ((eq? key 'up) (when (> field 0) (vector-set! f 0 (- field 1))))
      ((or (eq? key 'enter) (eq? key 'down))
       (let ((err (provider-form-error f (ts-cfg ts))))
         (cond (err (vector-set! f 6 err))
               ((< field 3) (vector-set! f 0 (+ field 1)))
               ((eq? key 'enter) (provider-save! ts f)))))
      ((not slot) #f)
      ((eq? key 'backspace)
       (let ((s (vector-ref f slot)))
         (when (> (string-length s) 0)
           (vector-set! f slot (substring s 0 (utf8-prev-index s (string-length s)))))))
      ((eq? key 'ctrl-u) (vector-set! f slot ""))
      ((string? key)
       (vector-set! f slot (string-append (vector-ref f slot)
                                          (list->string (filter (lambda (c) (char>? c #\space))
                                                                (string->list key)))))))))

;; Write the form to config.sexp and the key to auth.sexp, then use the providers as
;; the files now have them.
(define (provider-save! ts f)
  (let* ((cfg (ts-cfg ts))
         (name (vector-ref f 1))
         (key (vector-ref f 4))
         (old (vector-ref f 5))
         (renamed? (and old (not (string=? old name))))
         (ups (user-providers))
         (prev (if old (cdr (or (assoc old ups) (cons old '()))) '()))
         (drop-keys (if (> (string-length key) 0)
                        '("api" "baseUrl" "apiKey" "apiKeyFile" "apiKeyEnv")
                        '("api" "baseUrl")))
         (entry (cons name (append `(("api" . ,(vector-ref f 2)) ("baseUrl" . ,(vector-ref f 3)))
                                   (filter (lambda (kv) (not (member (car kv) drop-keys))) prev))))
         (next (if (and old (assoc old ups))
                   (map (lambda (p) (if (equal? (car p) old) entry p)) ups)
                   (append ups (list entry)))))
    (handle-exceptions exn
      (vector-set! f 6 (string-append "Not saved: " (condition->message exn)))
      (save-user-providers! next)
      (cond ((> (string-length key) 0) (auth-save! name `((key . ,key))))
            ((and renamed? (provider-stored-key? old)) (auth-save! name (auth-get old))))
      (when (and renamed? (auth-get old)) (auth-delete! old))
      (cfg-providers-set! cfg (layered-providers))
      (when (and renamed? (equal? (cfg-provider cfg) old))
        (cfg-provider-set! cfg name))
      (when (and (ts-session ts)
                 (eq? (ts-phase ts) 'idle)
                 (or (equal? (cfg-provider cfg) name)
                     (equal? (ss-provider (ts-session ts)) (or old name))))
        (session-refresh-endpoint! (ts-session ts) cfg))
      (set! *provider-form* #f))))

(define (provider-delete! ts name)
  (handle-exceptions exn
    (tui-flash! ts (string-append "Not deleted: " (condition->message exn)) 3000 #t)
    (save-user-providers! (filter (lambda (p) (not (equal? (car p) name))) (user-providers)))
    (when (auth-get name) (auth-delete! name))
    (cfg-providers-set! (ts-cfg ts) (layered-providers))))

;;; ---------------------------------------------------------------------------
;;; Secrets, SUDO_ASKPASS / SSH_ASKPASS FIFO prompt, and Outbound Egress Gate
;;; ---------------------------------------------------------------------------

;; What a command printed, as the screen shows it: safe to draw, and without the
;; session's secrets or active ephemeral askpass passwords.
(define (tui-shown-output ts sj)
  (let* ((ss (ts-session ts))
         (raw (shell-job-output-string sj))
         (all-sec (append (ts-ephemeral-secrets ts)
                          (if ss (secrets-read (ss-dir ss)) '()))))
    (display-safe-text (if (pair? all-sec) (secrets-redact raw all-sec) raw))))

(define *asks-scanned-ms* 0)

(define (tui-secret-answer! req-path answer)
  (handle-exceptions _ #f (delete-file req-path))
  (handle-exceptions _ #f
    (write-file-atomic! (string-append (substring req-path 0 (- (string-length req-path) 4)) ".done")
                        (string-append answer "\n") #o600)))

(define (tui-askpass-answer! ap ok? secret)
  (let ((fifo (vector-ref ap 1))
        (req  (vector-ref ap 2)))
    (handle-exceptions _ #f (when (file-exists? req) (delete-file req)))
    (sys-write-fifo-nb! fifo (if ok? (string-append "1" secret "\n") "0\n"))))

;; The commands running now: the model's, then yours.
(define (tui-running-commands ts)
  (append (if (ts-tool-job ts) (list (car (ts-tool-job ts))) '())
          (if (ts-user-job ts) (list (vector-ref (ts-user-job ts) 0)) '())))

;; Keep paragraphs but do not let requests style or control the terminal.
(define (credential-text text)
  (str-trim (str-join (map terminal-label (str-split-lines text)) "\n")))

;; A running command may be waiting for a secret (*.req) or password (*.askpass).
(define (tui-asks-tick! ts now)
  (let ((ss (ts-session ts))
        (sc (ts-secret ts))
        (ap (ts-askpass ts))
        (commands (tui-running-commands ts)))
    (cond
      ((and sc (null? commands))
       (tui-secret-answer! (vector-ref sc 2) "refused")
       (ts-secret-set! ts #f)
       (ts-dirty?-set! ts #t))
      ((and ap (null? commands))
       (tui-askpass-answer! ap #f "")
       (ts-askpass-set! ts #f)
       (ts-dirty?-set! ts #t))
      ((and ss (not sc) (not ap) (pair? commands) (>= (- now *asks-scanned-ms*) 200))
       (set! *asks-scanned-ms* now)
       (let* ((dir (asks-dir (ss-dir ss)))
              (entries (if (directory-exists? dir) (handle-exceptions _ '() (directory dir)) '()))
              (ask (find (lambda (f) (str-suffix? ".askpass" f)) entries))
              (req (find (lambda (f) (str-suffix? ".req" f)) entries)))
         (cond
           (ask
            (let* ((path (make-pathname dir ask))
                   (raw (read-request-file path *ask-request-limit*)))
              (if (not raw)
                  (handle-exceptions _ #f (delete-file path))
                  (let* ((fifo (string-append (substring path 0 (- (string-length path) 8)) ".fifo"))
                         (prompt (credential-text raw))
                         ;; If two commands run, either may be the one that asks.
                         (cmd (str-join (map (lambda (sj) (string-append "$ " (credential-text (sj-command sj)))) commands)
                                        "\n")))
                    (ts-askpass-set! ts (vector (if (string=? prompt "") "Password:" prompt) fifo path "" 0 cmd))
                    (tui-emit-progress! ts 'paused)
                    (tui-alert! ts (string-append (tui-project-name) ": needs your password")
                                (one-line-summary cmd 160))
                    (ts-dirty?-set! ts #t)))))
           (req
            (let* ((path (make-pathname dir req))
                   (raw (read-request-file path *ask-request-limit*))
                   (nl (and raw (str-index-of raw "\n")))
                   (name (and nl (str-trim (substring raw 0 nl)))))
              (if (and name (secret-allowed-name? name))
                  (let ((why (credential-text (substring raw (+ nl 1)))))
                    (ts-secret-set! ts (vector name why path "" 0))
                    (tui-emit-progress! ts 'paused)
                    (tui-alert! ts (string-append (tui-project-name) ": needs a secret")
                                (one-line-summary (if (string=? why "") name (string-append name ": " why)) 160))
                    (ts-dirty?-set! ts #t))
                  (tui-secret-answer! path "refused"))))))))))

(define (credential-page-size rows)
  (max 1 (- rows 7)))

(define (credential-render ts width rows)
  (let* ((ap (ts-askpass ts))
         (ask (or ap (ts-secret ts)))
         (inner (max 1 (- width 3)))
         (wrap (lambda (text slot)
                 (if (string=? text "") '()
                     (map (lambda (line) (string-append "   " (theme-fg slot line)))
                          (wrap-text-with-ansi text inner)))))
         (details (if ap
                      (append (wrap (vector-ref ap 5) 'text) (wrap (vector-ref ap 0) 'strong))
                      (wrap (vector-ref ask 1) 'muted)))
         (total (length details))
         (page (credential-page-size rows))
         (last-top (max 0 (- total page)))
         (top (min last-top (vector-ref ask 4)))
         (dim (lambda (s) (theme-fg 'dim s)))
         (typed (vector-ref ask 3))
         (dots (let loop ((i 0) (n 0))
                 (if (or (>= i (string-length typed)) (>= n (- width 4)))
                     (str-repeat "•" n)
                     (receive (_ next) (utf8-decode-at typed i) (loop next (+ n 1))))))
         (input (string-append " " (theme-fg (if ap 'warning 'change) "┃") " " dots "\x1b[7m \x1b[27m"))
         (scroll-hint (if (> last-top 0)
                          (string-append "↑↓ scroll (" (number->string (+ top 1)) "–"
                                         (number->string (min total (+ top page))) "/"
                                         (number->string total) ") · ")
                          ""))
         (lines (append
                 (list (string-append "   "
                                      (if ap (theme-fg 'warning (theme-bold "Password prompt"))
                                          (string-append (dim "Secret · ") (theme-fg 'strong (vector-ref ask 0))))))
                 (take (drop details top) page)
                 (if (>= rows 8)
                     (list (string-append "   " (dim (if ap "Sent once, never stored." "Stored for later commands."))))
                     '())
                 (list input)
                 (if (>= rows 7)
                     (list (string-append "   " (dim (string-append scroll-hint
                                                                  (if ap "enter send once · esc cancel" "enter store · esc refuse")))))
                     '()))))
    (vector-set! ask 4 top)
    (let ((clipped (map (lambda (line) (truncate-to-width line width "…")) lines)))
      (if (> rows 5) (wrap-panel-chrome clipped width) clipped))))

(define (tui-handle-secret-key! ts key)
  (let* ((sc (ts-secret ts))
         (typed (vector-ref sc 3)))
    (cond
      ((or (eq? key 'esc) (eq? key 'ctrl-c))
       (tui-secret-answer! (vector-ref sc 2) "refused")
       (ts-secret-set! ts #f)
       (tui-emit-progress! ts 'indeterminate))
      ((eq? key 'enter)
       (when (> (string-length typed) 0)
         (tui-secret-answer! (vector-ref sc 2)
                             (if (secret-store! (ss-dir (ts-session ts)) (vector-ref sc 0) typed) "ok" "refused"))
         (ts-secret-set! ts #f)
         (tui-emit-progress! ts 'indeterminate)))
      ((eq? key 'backspace)
       (when (> (string-length typed) 0)
         (vector-set! sc 3 (substring typed 0 (utf8-prev-index typed (string-length typed))))))
      ((eq? key 'ctrl-u) (vector-set! sc 3 ""))
      ((string? key) (vector-set! sc 3 (string-append typed key))))
    (ts-dirty?-set! ts #t)))

(define (tui-handle-askpass-key! ts key)
  (let* ((ap (ts-askpass ts))
         (typed (vector-ref ap 3)))
    (cond
      ((or (eq? key 'esc) (eq? key 'ctrl-c))
       (tui-askpass-answer! ap #f "")
       (ts-askpass-set! ts #f)
       (tui-emit-progress! ts 'indeterminate))
      ((eq? key 'enter)
       (when (> (string-length typed) 0)
         (ts-ephemeral-secrets-set! ts (cons (cons "password" typed) (ts-ephemeral-secrets ts))))
       (tui-askpass-answer! ap #t typed)
       (ts-askpass-set! ts #f)
       (tui-emit-progress! ts 'indeterminate))
      ((eq? key 'backspace)
       (when (> (string-length typed) 0)
         (vector-set! ap 3 (substring typed 0 (utf8-prev-index typed (string-length typed))))))
      ((eq? key 'ctrl-u) (vector-set! ap 3 ""))
      ((string? key) (vector-set! ap 3 (string-append typed key))))
    (ts-dirty?-set! ts #t)))

(define (egress-gate-render ts width)
  (let* ((eg (ts-egress-gate ts))
         (findings (vector-ref eg 0))
         (n (length findings))
         (ss (ts-session ts))
         (dest (if ss (ss-base-url ss) "remote API"))
         (dim (lambda (s) (theme-fg 'dim s)))
         (shown (take findings (min 5 n)))
         (extra (max 0 (- n 5)))
         (rows (map (lambda (f)
                      (string-append "   " (theme-fg 'warning "• ")
                                     (theme-fg 'text (ef-label f)) "   "
                                     (theme-fg 'muted (ef-masked f))))
                    shown)))
    (wrap-panel-chrome
     (map (lambda (l) (truncate-to-width l width "…"))
          (append
           (list ""
                 (string-append "   " (theme-fg 'warning (theme-bold "Outbound Egress Gate"))
                                (dim (string-append " · " (number->string n)
                                                    (if (= n 1) " potential secret" " potential secrets")
                                                    " before sending to " dest)))
                 "")
           rows
           (if (> extra 0) (list (string-append "     " (dim (string-append "… +" (number->string extra) " more")))) '())
           (list ""
                 (string-append "   "
                                (theme-fg 'accent "[r]") (dim " redact & send   ")
                                (theme-fg 'change "[s]") (dim " send anyway (allow this session)   ")
                                (theme-fg 'error "[c]") (dim " cancel turn"))
                 (string-append "   "
                                (theme-fg 'accent "[R]") (dim " always redact   ")
                                (theme-fg 'change "[S]") (dim " always send")))))
     width)))

(define (tui-finish-tool-batch! ts results edit-st steer?)
  (let ((ss (ts-session ts)))
    (tui-jobs-look-now! ts)
    (tui-jobs-tick! ts (now-ms))
    (when (pair? results)
      (let* ((wakes (ts-wake-queue ts))
             (wake-note (and (pair? wakes) (str-join wakes "\n\n"))))
        (ts-wake-queue-set! ts '())
        (session-append-tool-results! ss results (and (string? edit-st) edit-st)
                                      (tui-capture-snapshot! ts) wake-note)))
    (ts-reverted-once?-set! ts #f)
    (if steer?
        (tui-deliver-steering! ts)
        (tui-start-llm-turn! ts))))

(define (tui-handle-egress-gate-key! ts key)
  (let* ((eg (ts-egress-gate ts))
         (findings (vector-ref eg 0))
         (results  (vector-ref eg 1))
         (edit-st  (vector-ref eg 2))
         (steer?   (vector-ref eg 3))
         (always (cond ((equal? key "R") "redact") ((equal? key "S") "off") (else #f))))
    (when always
      (cfg-egress-gate-set! (ts-cfg ts) always)
      (handle-exceptions _ #f (save-user-setting! "egressGate" always)))
    (cond
      ((or (equal? key "r") (equal? key "R") (eq? key 'enter))
       (let ((redacted (map (lambda (kv) (cons (car kv) (egress-redact (cdr kv) findings))) results)))
         (ts-egress-gate-set! ts #f)
         (tui-emit-progress! ts 'indeterminate)
         (tui-flash! ts (if always "egress · always redact"
                            (string-append "egress · redacted " (number->string (length findings))))
                     1800)
         (tui-finish-tool-batch! ts redacted edit-st steer?)))
      ((or (equal? key "s") (equal? key "S"))
       (ts-egress-allowed-set! ts (append (map ef-raw findings) (ts-egress-allowed ts)))
       (ts-egress-gate-set! ts #f)
       (tui-emit-progress! ts 'indeterminate)
       (tui-flash! ts (if always "egress · always send" "egress · allowed for this session") 1800)
       (tui-finish-tool-batch! ts results edit-st steer?))
      ((or (equal? key "c") (equal? key "C") (eq? key 'esc) (eq? key 'ctrl-c))
       (let ((redacted (map (lambda (kv) (cons (car kv) (egress-redact (cdr kv) findings))) results))
             (ss (ts-session ts)))
         (ts-egress-gate-set! ts #f)
         (when (and ss (pair? redacted))
           (session-append-tool-results! ss redacted (and (string? edit-st) edit-st)))
         (ts-phase-set! ts 'idle)
         (tui-run-end! ts #t))))
    (ts-dirty?-set! ts #t)))

;; Evaluate outbound tool results before dispatching the next LLM turn:
;; 1. Always hard-redact collar's own API keys.
;; 2. For non-local API URLs, enforce cfg-egress-gate ("ask" | "redact" | "off").
(define (tui-egress-check-and-continue! ts results edit-st steer?)
  (let* ((cfg (ts-cfg ts))
         (ss (ts-session ts))
         (own-secs (handle-exceptions _ '() (cfg-own-secrets cfg)))
         (own-hits 0)
         (clean-results
          (map (lambda (kv)
                 (let ((hits (egress-scan-own (cdr kv) own-secs)))
                   (if (pair? hits)
                       (begin
                         (set! own-hits (+ own-hits (length hits)))
                         (cons (car kv) (egress-redact (cdr kv) hits)))
                       kv)))
               results)))
    (when (> own-hits 0)
      (tui-flash! ts "egress · scrubbed own API key" 2200))
    (let ((mode (cfg-egress-gate cfg)))
      (if (or (local-url? (ss-base-url ss)) (string=? mode "off"))
          (tui-finish-tool-batch! ts clean-results edit-st steer?)
          (let ((findings (append-map (lambda (kv) (egress-scan-patterns (cdr kv) (ts-egress-allowed ts)))
                                      clean-results)))
            (cond
              ((null? findings)
               (tui-finish-tool-batch! ts clean-results edit-st steer?))
              ((string=? mode "redact")
               (let ((redacted (map (lambda (kv) (cons (car kv) (egress-redact (cdr kv) findings))) clean-results)))
                 (tui-flash! ts (string-append "egress · redacted " (number->string (length findings))) 1800)
                 (tui-finish-tool-batch! ts redacted edit-st steer?)))
              (else
               (ts-egress-gate-set! ts (vector findings clean-results edit-st steer?))
               (tui-emit-progress! ts 'paused)
               (tui-alert! ts (string-append (tui-project-name) ": held a message")
                           (one-line-summary (string-append "It may contain a secret: " (str-join (delete-duplicates (map ef-label findings)) ", ")) 160))
               (ts-dirty?-set! ts #t))))))))

