;;;; auth.scm — Lazy credential store, OAuth PKCE (/login openrouter, codex),
;;;; Claude Code CLI login, token refresh, and non-blocking model catalog fetch.
;;;;
;;;; Secrets hygiene:
;;;; - Never read at startup before frame 0 paints (strictly lazy).
;;;; - Stored in ~/.local/state/collar/auth.sexp with mode 0600 inside 0700 dir.
;;;; - Token exchanges and API calls pass secrets via 0600 curl -K / temp files,
;;;;   never in process argv.

(import (chicken base)
        (chicken file)
        (chicken io)
        (chicken pathname)
        (chicken port)
        (chicken process-context)
        (chicken sort)
        (chicken string)
        (srfi 4))

;;; ---------------------------------------------------------------------------
;;; 0600 XDG auth store (~/.local/state/collar/auth.sexp)
;;; ---------------------------------------------------------------------------

(define (auth-store-path)
  (make-pathname (collar-state-dir) "auth.sexp"))

(define (models-cache-path)
  (make-pathname (collar-state-dir) "models-cache.sexp"))

(define (auth-load)
  (let ((form (read-sexp-file (auth-store-path))))
    (if (and (pair? form) (eq? (car form) 'collar-auth-v1) (list? (cdr form)))
        (cdr form)
        '())))

(define (auth-write! entries)
  (let* ((path (auth-store-path))
         (dir (pathname-directory path))
         (out-str (call-with-output-string
                    (lambda (p)
                      (display "(collar-auth-v1" p)
                      (for-each (lambda (e)
                                  (display "\n  " p)
                                  (write e p))
                                entries)
                      (display ")\n" p)))))
    (when dir (mkdir-p-mode! dir #o700))
    (write-file-atomic! path out-str #o600)))

(define (auth-get provider)
  (let ((p (assoc provider (auth-load))))
    (and p (list? (cdr p)) (cdr p))))

(define (auth-save! provider entry)
  (let* ((cur (auth-load))
         (next (cons (cons provider entry)
                     (filter (lambda (p) (not (equal? (car p) provider))) cur))))
    (auth-write! next)))

(define (auth-delete! provider)
  (let* ((cur (auth-load))
         (next (filter (lambda (p) (not (equal? (car p) provider))) cur)))
    (auth-write! next)))

(define (auth-logged-in-providers)
  (filter-map (lambda (p) (and (pair? p) (string? (car p)) (car p))) (auth-load)))

;;; ---------------------------------------------------------------------------
;;; Shared helpers: PATH search, browser launch, safe curl POST
;;; ---------------------------------------------------------------------------

(define (auth-find-bin name)
  (let ((path-env (or (get-environment-variable "PATH") "")))
    (let loop ((dirs (string-split path-env ":")))
      (if (null? dirs)
          #f
          (let ((cand (make-pathname (car dirs) name)))
            (if (and (file-exists? cand) (file-executable? cand))
                cand
                (loop (cdr dirs))))))))

(define (auth-curl-esc s)
  (str-replace-all (str-replace-all s "\\" "\\\\") "\"" "\\\""))

(define (auth-open-browser! url)
  (let ((opener (or (auth-find-bin "xdg-open")
                    (auth-find-bin "open"))))
    (if opener
        (let ((proc (proc-spawn (list opener url) '() #f #f)))
          (when proc
            (when (>= (vector-ref proc 1) 0) (fd-close! (vector-ref proc 1))))
          #t)
        #f)))

;; Synchronous short HTTP request via curl with 0600 -K config + optional body file.
;; Returns (cons http-status body-string).
(define (auth-curl-sync method url headers body #!optional (timeout-s 20))
  (let* ((dir (collar-state-dir))
         (tag (string-append "auth-" (number->string (sys-getpid)) "-" (number->string (now-ms))))
         (cfg-path (make-pathname dir (string-append tag ".cfg")))
         (body-path (and body (make-pathname dir (string-append tag ".body"))))
         (curl-bin (or (get-environment-variable "COLLAR_CURL") (sys-default-curl)))
         (hdr-lines (apply string-append
                           (map (lambda (kv)
                                  (string-append "header = \""
                                                 (auth-curl-esc (car kv)) ": "
                                                 (auth-curl-esc (cdr kv)) "\"\n"))
                                headers)))
         (cfg-text (string-append
                    "url = \"" (auth-curl-esc url) "\"\n"
                    hdr-lines
                    "write-out = \"\\n__COLLAR_STATUS__:%{http_code}\\n\"\n")))
    (mkdir-p-mode! dir #o700)
    (write-file-atomic! cfg-path cfg-text #o600)
    (when body-path (write-file-atomic! body-path body #o600))
    (let* ((argv (append (list curl-bin "-sS" "--connect-timeout" "15"
                               "--max-time" (number->string timeout-s)
                               "-X" method "-K" cfg-path)
                         (if body-path
                             (list "--data-binary" (string-append "@" body-path))
                             '())))
           (proc (proc-spawn argv '() #t #f)))
      (let ((res
             (if (not proc)
                 (cons 0 "failed to spawn curl")
                 (let ((pid (vector-ref proc 0))
                       (fd (vector-ref proc 1))
                       (fds (make-s32vector 1 0))
                       (evs (make-s32vector 1 POLLIN))
                       (revs (make-s32vector 1 0))
                       (deadline (+ (now-ms) (* (+ timeout-s 2) 1000))))
                   (s32vector-set! fds 0 fd)
                   (let loop ((chunks '()))
                     (let ((c (fd-read-nb fd 16384)))
                       (cond
                         ((not c)
                          (fd-close! fd)
                          (proc-wait-nb pid)
                          (let* ((raw (apply string-append (reverse chunks)))
                                 (marker "\n__COLLAR_STATUS__:")
                                 (idx (str-last-index-of raw marker)))
                            (if idx
                                (let* ((st-str (str-trim (substring raw (+ idx (string-length marker)))))
                                       (code (or (string->number st-str) 0)))
                                  (cons code (substring raw 0 idx)))
                                (cons 0 raw))))
                         ((string=? c "")
                          (if (>= (now-ms) deadline)
                              (begin (proc-kill-group! pid SIGKILL) (fd-close! fd) (proc-wait-nb pid)
                                     (cons 0 "request timed out"))
                              (begin (sys-poll fds evs revs 1 100) (loop chunks))))
                         (else (loop (cons c chunks))))))))))
        (when (file-exists? cfg-path) (handle-exceptions _ #f (delete-file cfg-path)))
        (when (and body-path (file-exists? body-path)) (handle-exceptions _ #f (delete-file body-path)))
        res))))

;;; ---------------------------------------------------------------------------
;;; Claude Code subscription CLI helpers (matching pi-agent claude-control.ts)
;;; ---------------------------------------------------------------------------

(define (claude-subscription-env-unset)
  (let ((vars (get-environment-variables)))
    (filter-map
     (lambda (kv)
       (let ((k (car kv)))
         (and (or (str-prefix? "ANTHROPIC_" k)
                  (str-prefix? "CLAUDE_CODE_USE_" k)
                  (str-prefix? "CLAUDE_CODE_OAUTH_" k)
                  (string=? k "CLAUDE_CODE_EXTRA_BODY")
                  (string=? k "CLAUDECODE"))
              (cons k #f))))
     vars)))

(define (with-tmp-cwd thunk)
  (let ((orig (handle-exceptions _ #f (current-directory)))
        (tmp (or (get-environment-variable "TMPDIR") "/tmp")))
    (if (and orig tmp (directory-exists? tmp))
        (dynamic-wind
          (lambda () (handle-exceptions _ #f (change-directory tmp)))
          thunk
          (lambda () (handle-exceptions _ #f (change-directory orig))))
        (thunk))))

(define (claude-auth-status)
  (let ((cbin (auth-find-bin "claude")))
    (if (not cbin)
        (values #f #f "claude CLI not found on PATH")
        (let ((proc (with-tmp-cwd
                     (lambda ()
                       (proc-spawn (list cbin "--setting-sources" "" "auth" "status")
                                   (claude-subscription-env-unset)
                                   #f #f)))))
          (if (not proc)
              (values #f #f "Cannot verify the Claude subscription. Run `claude auth login` and check `claude auth status`.")
              (let ((pid (vector-ref proc 0))
                    (fd (vector-ref proc 1))
                    (fds (make-s32vector 1 0))
                    (evs (make-s32vector 1 POLLIN))
                    (revs (make-s32vector 1 0))
                    (deadline (+ (now-ms) 10000)))
                (s32vector-set! fds 0 fd)
                (let loop ((chunks '()))
                  (let ((c (fd-read-nb fd 8192)))
                    (cond
                      ((not c)
                       (fd-close! fd)
                       (proc-wait-nb pid)
                       (let* ((raw (str-trim (apply string-append (reverse chunks))))
                              (obj (json-parse-safe raw)))
                         (cond
                           ((not (and obj (json-object? obj)))
                            (values #f #f "Cannot verify the Claude subscription. Run `claude auth login` and check `claude auth status`."))
                           ((and (eq? (json-alist-ref obj "loggedIn" #f) #t)
                                 (equal? (json-alist-ref obj "authMethod" #f) "claude.ai")
                                 (equal? (json-alist-ref obj "apiProvider" #f) "firstParty"))
                            (values #t
                                    (or (json-alist-ref obj "email" #f) "claude.ai")
                                    "ok"))
                           (else
                            (values #f #f "Claude subscription login required. Run `claude auth login`.")))))
                      ((string=? c "")
                       (if (>= (now-ms) deadline)
                           (begin (proc-kill-group! pid SIGKILL) (fd-close! fd) (proc-wait-nb pid)
                                  (values #f #f "Cannot verify the Claude subscription. Run `claude auth login` and check `claude auth status`."))
                           (begin (sys-poll fds evs revs 1 50) (loop chunks))))
                      (else (loop (cons c chunks))))))))))))

;; Cache valid Claude subscription auth checks for 5 minutes (never cache failures).
(define *claude-auth-ttl-ms* 300000)
(define *claude-auth-cache* '())

(define (claude-auth-cache-key)
  (string-append (or (get-environment-variable "CLAUDE_CONFIG_DIR") "")
                 "\x00"
                 (or (get-environment-variable "HOME") "")
                 "\x00"
                 (or (get-environment-variable "PATH") "")))

(define (invalidate-claude-subscription-auth!)
  (let ((key (claude-auth-cache-key)))
    (set! *claude-auth-cache*
          (filter (lambda (p) (not (string=? (car p) key))) *claude-auth-cache*))))

(define (verify-claude-subscription-auth! #!optional (now-fn now-ms))
  (let* ((key (claude-auth-cache-key))
         (now (now-fn))
         (hit (assoc key *claude-auth-cache*)))
    (if (and hit (< (- now (cdr hit)) *claude-auth-ttl-ms*))
        #t
        (receive (ok? _who detail) (claude-auth-status)
          (if ok?
              (begin
                (set! *claude-auth-cache*
                      (cons (cons key now)
                            (filter (lambda (p) (not (string=? (car p) key))) *claude-auth-cache*)))
                #t)
              (error detail))))))

;;; ---------------------------------------------------------------------------
;;; OpenAI Codex OAuth constants, JWT claim extraction, and token refresh
;;; ---------------------------------------------------------------------------

(define *codex-client-id*    "app_EMoamEEZ73f0CkXaXp7hrann")
(define *codex-redirect-uri* "http://localhost:1455/auth/callback")
(define *codex-auth-url*     "https://auth.openai.com/oauth/authorize")
(define *codex-token-url*    "https://auth.openai.com/oauth/token")
(define *codex-base-url*     "https://chatgpt.com/backend-api/codex")
;; The model list leaves out every model that needs a later client release than the
;; request claims. collar is no release of that client, so it claims one later than
;; any: a model it cannot drive then fails where the operator sees it, not by absence.
(define *codex-client-version* "99.0.0")

(define (jwt-extract-codex-account-id token)
  (if (not (string? token))
      #f
      (let ((parts (string-split token ".")))
        (if (< (length parts) 2)
            #f
            (let ((obj (json-parse-safe (base64url-decode (cadr parts)))))
              (and obj (json-object? obj)
                   (let ((auth (json-alist-ref obj "https://api.openai.com/auth" #f)))
                     (and (json-object? auth)
                          (let ((aid (json-alist-ref auth "chatgpt_account_id" #f)))
                            (and (string? aid) (> (string-length aid) 0) aid))))))))))

(define (codex-refresh-token! cred)
  (let ((rt (sexp-ref cred 'refresh #f)))
    (if (not (and (string? rt) (> (string-length rt) 0)))
        #f
        (let* ((body (string-append
                      "grant_type=refresh_token"
                      "&client_id=" (url-encode *codex-client-id*)
                      "&refresh_token=" (url-encode rt)))
               (res (auth-curl-sync "POST" *codex-token-url*
                                    '(("Content-Type" . "application/x-www-form-urlencoded")
                                      ("Accept" . "application/json"))
                                    body 20))
               (code (car res))
               (obj (and (>= code 200) (< code 300) (json-parse-safe (cdr res)))))
          (if (and obj (json-object? obj) (string? (json-alist-ref obj "access_token" #f)))
              (let* ((acc (json-alist-ref obj "access_token" ""))
                     (nrt (or (json-alist-ref obj "refresh_token" #f) rt))
                     (exp-in (let ((e (json-alist-ref obj "expires_in" 3600)))
                               (if (number? e) (inexact->exact (truncate e)) 3600)))
                     (exp-at (+ (now-epoch) (max 60 (- exp-in 60))))
                     (aid (or (jwt-extract-codex-account-id acc)
                              (jwt-extract-codex-account-id (json-alist-ref obj "id_token" #f))
                              (sexp-ref cred 'account-id #f)))
                     (entry `((type . "oauth")
                              (access . ,acc)
                              (refresh . ,nrt)
                              (expires . ,exp-at)
                              ,@(if aid `((account-id . ,aid)) '()))))
                (auth-save! "codex" entry)
                entry)
              #f)))))

;; Returns (values access-token account-id-or-#f) or (values #f #f).
(define (auth-resolve-codex!)
  (let ((cred (auth-get "codex")))
    (if (not cred)
        (values #f #f)
        (let* ((exp (sexp-ref cred 'expires 0))
               (cur (if (and (number? exp) (> exp 0) (>= (now-epoch) exp))
                        (or (codex-refresh-token! cred) cred)
                        cred))
               (acc (sexp-ref cur 'access #f))
               (aid (sexp-ref cur 'account-id #f)))
          (if (and (string? acc) (> (string-length acc) 0))
              (values acc aid)
              (values #f #f))))))

;;; ---------------------------------------------------------------------------
;;; Non-blocking OAuth PKCE login session (openrouter, codex)
;;; ---------------------------------------------------------------------------

(define-record-type login-session
  (make-login-session provider listen-fd verifier state auth-url redirect-uri deadline-ms)
  login-session?
  (provider     ls-provider)
  (listen-fd    ls-listen-fd    ls-listen-fd-set!)
  (verifier     ls-verifier)
  (state        ls-state)
  (auth-url     ls-auth-url)
  (redirect-uri ls-redirect-uri)
  (deadline-ms  ls-deadline-ms))

(define (login-abort! ls)
  (when (and ls (>= (ls-listen-fd ls) 0))
    (fd-close! (ls-listen-fd ls))
    (ls-listen-fd-set! ls -1)))

(define (login-start-oauth! provider)
  (let* ((verifier (base64url-encode (sys-random-bytes 32)))
         (challenge (base64url-encode (sha256-bytes verifier)))
         (state (bytes->hex (sys-random-bytes 16)))
         (deadline (+ (now-ms) 300000)))
    (cond
      ((string=? provider "openrouter")
       (let* ((bound (tcp-listen-loopback 0))
              (lfd (if bound (car bound) -1))
              (port (if bound (cdr bound) 18745))
              (redir (string-append "http://localhost:" (number->string port) "/callback"))
              (url (string-append "https://openrouter.ai/auth"
                                  "?callback_url=" (url-encode redir)
                                  "&code_challenge=" (url-encode challenge)
                                  "&code_challenge_method=S256")))
         (auth-open-browser! url)
         (make-login-session "openrouter" lfd verifier state url redir deadline)))
      ((string=? provider "codex")
       (let* ((bound (tcp-listen-loopback 1455))
              (lfd (if bound (car bound) -1))
              (redir *codex-redirect-uri*)
              (url (string-append *codex-auth-url*
                                  "?response_type=code"
                                  "&client_id=" (url-encode *codex-client-id*)
                                  "&redirect_uri=" (url-encode redir)
                                  "&scope=" (url-encode "openid profile email offline_access")
                                  "&code_challenge=" (url-encode challenge)
                                  "&code_challenge_method=S256"
                                  "&state=" (url-encode state)
                                  "&id_token_add_organizations=true"
                                  "&codex_cli_simplified_flow=true"
                                  "&originator=codex_cli_rs")))
         (auth-open-browser! url)
         (make-login-session "codex" lfd verifier state url redir deadline)))
      (else
       (error "login-start-oauth!: unsupported provider" provider)))))

(define (login-exchange-code! ls code got-state)
  (login-abort! ls)
  (let ((prov (ls-provider ls)))
    (cond
      ((string=? prov "openrouter")
       (let* ((payload (json->string
                        `(("code" . ,code)
                          ("code_verifier" . ,(ls-verifier ls))
                          ("code_challenge_method" . "S256"))))
              (res (auth-curl-sync "POST" "https://openrouter.ai/api/v1/auth/keys"
                                   '(("Content-Type" . "application/json")
                                     ("Accept" . "application/json"))
                                   payload 20))
              (st (car res))
              (obj (and (>= st 200) (< st 300) (json-parse-safe (cdr res))))
              (key (and obj (json-object? obj) (json-alist-ref obj "key" #f))))
         (if (and (string? key) (> (string-length key) 0))
             (begin
               (auth-save! "openrouter" `((type . "api-key") (key . ,key)))
               (cons 'ok "Logged in to openrouter (API key saved to ~/.local/state/collar/auth.sexp)."))
             (cons 'error (string-append "OpenRouter key exchange failed (HTTP "
                                         (number->string st) "): " (cdr res))))))
      ((string=? prov "codex")
       (if (and (string? got-state) (> (string-length got-state) 0)
                (not (string=? got-state (ls-state ls))))
           (cons 'error "Codex OAuth state mismatch — login rejected.")
           (let* ((body (string-append
                         "grant_type=authorization_code"
                         "&client_id=" (url-encode *codex-client-id*)
                         "&code=" (url-encode code)
                         "&code_verifier=" (url-encode (ls-verifier ls))
                         "&redirect_uri=" (url-encode (ls-redirect-uri ls))))
                  (res (auth-curl-sync "POST" *codex-token-url*
                                       '(("Content-Type" . "application/x-www-form-urlencoded")
                                         ("Accept" . "application/json"))
                                       body 20))
                  (st (car res))
                  (obj (and (>= st 200) (< st 300) (json-parse-safe (cdr res))))
                  (acc (and obj (json-object? obj) (json-alist-ref obj "access_token" #f))))
             (if (and (string? acc) (> (string-length acc) 0))
                 (let* ((rt (or (json-alist-ref obj "refresh_token" #f) ""))
                        (exp-in (let ((e (json-alist-ref obj "expires_in" 3600)))
                                  (if (number? e) (inexact->exact (truncate e)) 3600)))
                        (exp-at (+ (now-epoch) (max 60 (- exp-in 60))))
                        (aid (or (jwt-extract-codex-account-id acc)
                                 (jwt-extract-codex-account-id (json-alist-ref obj "id_token" #f)))))
                   (auth-save! "codex"
                               `((type . "oauth")
                                 (access . ,acc)
                                 (refresh . ,rt)
                                 (expires . ,exp-at)
                                 ,@(if aid `((account-id . ,aid)) '())))
                   (cons 'ok (string-append "Logged in to codex"
                                            (if aid (string-append " (account " (substring aid 0 (min 8 (string-length aid))) "…)") "")
                                            ".")))
                 (cons 'error (string-append "Codex token exchange failed (HTTP "
                                             (number->string st) "): " (cdr res)))))))
      (else (cons 'error "Unsupported OAuth provider.")))))

;; Parse query parameters from an HTTP request line or pasted callback URL.
(define (extract-code-state-from-text text)
  (let* ((t (str-trim text))
         (qpos (str-index-of t "?"))
         (qs (if qpos
                 (let* ((after (substring t (+ qpos 1)))
                        (sp (or (str-index-of after " ") (str-index-of after "#"))))
                   (if sp (substring after 0 sp) after))
                 #f)))
    (if qs
        (let* ((params (parse-query-string qs))
               (code (let ((p (assoc "code" params))) (and p (cdr p))))
               (st   (let ((p (assoc "state" params))) (and p (cdr p))))
               (err  (let ((p (assoc "error" params))) (and p (cdr p)))))
          (values code st err))
        (values #f #f #f))))

;; Poll loopback listener for OAuth redirect.
;; Returns #f if still waiting, or (cons 'ok msg) / (cons 'error msg).
(define (login-poll-oauth! ls)
  (cond
    ((>= (now-ms) (ls-deadline-ms ls))
     (login-abort! ls)
     (cons 'error (string-append "Login to " (ls-provider ls) " timed out.")))
    ((< (ls-listen-fd ls) 0) #f)
    (else
     (let ((cfd (tcp-accept-nb (ls-listen-fd ls))))
       (cond
         ((or (not cfd) (eq? cfd 'error)) #f)
         (else
          ;; Read HTTP request headers briefly (non-blocking poll up to 500ms)
          (let ((fds (make-s32vector 1 cfd))
                (evs (make-s32vector 1 POLLIN))
                (revs (make-s32vector 1 0))
                (deadline (+ (now-ms) 500)))
            (let rloop ((acc ""))
              (if (or (str-contains? acc "\r\n\r\n") (str-contains? acc "\n\n")
                      (>= (string-length acc) 8192) (>= (now-ms) deadline))
                  (let* ((lines (str-split-lines acc))
                         (req-line (if (pair? lines) (car lines) ""))
                         (parts (string-split req-line " "))
                         (target (if (>= (length parts) 2) (cadr parts) "")))
                    (receive (code st err) (extract-code-state-from-text target)
                      (cond
                        (err
                         (fd-write-all! cfd
                                        (string-append "HTTP/1.1 400 Bad Request\r\nContent-Type: text/html; charset=utf-8\r\nConnection: close\r\n\r\n"
                                                       "<!doctype html><html><body><h3>collar login failed: " err "</h3></body></html>"))
                         (fd-close! cfd)
                         (login-abort! ls)
                         (cons 'error (string-append "OAuth error: " err)))
                        ((and (string? code) (> (string-length code) 0))
                         (fd-write-all! cfd
                                        "HTTP/1.1 200 OK\r\nContent-Type: text/html; charset=utf-8\r\nConnection: close\r\n\r\n<!doctype html><html><body style=\"font-family:monospace;background:#07060B;color:#EBE9F1;padding:2rem\"><h2>Logged in to collar</h2><p>You may close this tab and return to your terminal.</p></body></html>")
                         (fd-close! cfd)
                         (login-exchange-code! ls code st))
                        (else
                         ;; Ignore favicon.ico or stray probe without closing listener
                         (fd-write-all! cfd "HTTP/1.1 404 Not Found\r\nConnection: close\r\n\r\n")
                         (fd-close! cfd)
                         #f))))
                  (let ((c (fd-read-nb cfd 4096)))
                    (cond
                      ((not c) (rloop acc))
                      ((string=? c "") (sys-poll fds evs revs 1 50) (rloop acc))
                      (else (rloop (string-append acc c))))))))))))))

;; Handle manual paste while login is active (callback URL, raw code, or sk-or-... key).
(define (login-submit-manual! ls text)
  (let ((t (str-trim text)))
    (cond
      ((and (string=? (ls-provider ls) "openrouter") (str-prefix? "sk-or-" t))
       (login-abort! ls)
       (auth-save! "openrouter" `((type . "api-key") (key . ,t)))
       (cons 'ok "Saved OpenRouter API key to ~/.local/state/collar/auth.sexp."))
      (else
       (receive (code st err) (extract-code-state-from-text t)
         (cond
           (err
            (login-abort! ls)
            (cons 'error (string-append "OAuth error: " err)))
           ((and (string? code) (> (string-length code) 0))
            (login-exchange-code! ls code st))
           ((> (string-length t) 6)
            (login-exchange-code! ls t (ls-state ls)))
           (else
            (cons 'error "Expected callback URL, authorization code, or API key."))))))))

;;; ---------------------------------------------------------------------------
;;; Model catalog representation, built-in defaults, cache & async refresh
;;; ---------------------------------------------------------------------------

;; Model entry: (vector provider id name thinking-levels context-window thinking-mode default-level
;;                      catalog-levels catalog-default)
;; thinking-mode: 'default | 'effort | 'budget | 'none
;;
;; A thinking level is the word the provider's API defines, sent as it is. Two words are
;; collar's own: "off" (the way that API turns thinking off) and "default" (the field is
;; left out and the provider decides). A level that is a number is a budget in tokens.
;; `levels` and `default` are what a catalog said; settings may replace them.
(define (make-model-entry prov id #!optional (name #f) (levels #f) (ctx #f) (thinking-mode 'default) (default #f))
  (let* ((ov (thinking-override prov id))
         (lv (cond (ov (car ov))
                   ((and (string? default) levels (member default levels)) levels)
                   (else (let ((l (or levels (provider-thinking-levels prov id))))
                           (if (member "default" l) l (cons "default" l))))))
         (df (or (and ov (cdr ov) (member (cdr ov) lv) (cdr ov))
                 (and (member "default" lv) "default")
                 (and (string? default) (member default lv) default)
                 (car lv))))
    (vector prov id (or name id) lv
            (or ctx (model-default-ctx-window id))
            thinking-mode df levels default)))

(define (me-provider m)      (vector-ref m 0))
(define (me-id m)            (vector-ref m 1))
(define (me-name m)          (vector-ref m 2))
(define (me-levels m)        (vector-ref m 3))
(define (me-ctx m)           (vector-ref m 4))
(define (me-thinking-mode m) (vector-ref m 5))
(define (me-default-level m) (vector-ref m 6))

(define (claude-5-model? id)
  (let ((lo (string-downcase id)))
    (and (str-prefix? "claude-" lo)
         (or (str-contains? lo "-5-")
             (str-suffix? "-5" lo)))))

(define (claude-fixed-budget-model? version)
  (let ((lo (string-downcase version)))
    (and (str-prefix? "claude-" lo)
         (or (str-contains? lo "3-7")
             (str-contains? lo "-4")
             (claude-5-model? lo)))))

(define (claude-1m-disabled?)
  (let ((v (get-environment-variable "CLAUDE_CODE_DISABLE_1M_CONTEXT")))
    (and (string? v)
         (member (string-downcase (str-trim v)) '("1" "true" "yes" "on"))
         #t)))

(define (claude-4-6-short-model? version)
  (let ((lo (string-downcase version)))
    (or (string=? lo "claude-opus-4-6")
        (string=? lo "claude-sonnet-4-6")
        (str-prefix? "claude-opus-4-6-" lo)
        (str-prefix? "claude-sonnet-4-6-" lo))))

;; The stops of a model no catalog describes: the values its protocol defines.
(define (provider-thinking-levels prov id)
  (cond
    ((or (string=? id "DeepSeek-V4.1-Flash-TF")
         (string=? id "DeepSeek-V4.1-Flash-TF-Ablit"))
     '("off" "low" "high" "max"))
    ((or (string=? prov "anthropic") (string=? prov "claude-code"))
     '("low" "medium" "high" "xhigh" "max"))
    (else *thinking-levels*)))

;; The order stops are shown in: the order of the known words, then the rest as given.
(define (order-thinking-levels levels)
  (let ((known '("default" "off" "between_tools" "minimal" "low" "medium" "high" "xhigh" "max")))
    (append (filter (lambda (k) (member k levels)) known)
            (filter (lambda (l) (not (member l known))) levels))))

;; What settings declare for a model under "thinkingLevels": its stops, or the model whose
;; stops it takes. Returns (levels . default) or #f. A model named this way is read with
;; its own declared stops, and does not lead on to a third.
(define thinking-like-open? (make-parameter #t))

(define (thinking-override prov id)
  (let ((v (sexp-ref *thinking-levels-by-model* (model-key prov id) #f)))
    (cond
      ((pair? v) (cons v #f))
      ((and (string? v) (thinking-like-open?))
       (let ((sl (str-index-of v "/")))
         (and sl
              (let ((m (parameterize ((thinking-like-open? #f))
                         (model-lookup-entry (substring v 0 sl)
                                             (substring v (+ sl 1) (string-length v))))))
                (cons (me-levels m) (me-default-level m))))))
      (else #f))))

(define (model-default-ctx-window id)
  (let ((m (string-downcase id)))
    (cond
      ((str-contains? m "[1m]")    (if (claude-1m-disabled?) 200000 1000000))
      ((str-contains? m "fable-5") (if (claude-1m-disabled?) 200000 1000000))
      ((str-contains? m "deepseek-v4") 1048576)
      ((str-contains? m "gemini")  1000000)
      ((str-contains? m "gpt-5")   400000)
      ((str-contains? m "gpt-6")   400000)
      (else 200000))))

;; The level a model runs at: the one asked for if the model has it, else the one last
;; chosen for it, else the one configuration names if the model has it, else its own.
;; A level is never carried from one model to another.
(define (entry-resolve-thinking m asked remembered configured)
  (let ((has (lambda (l) (and (string? l) (member l (me-levels m)) l))))
    (or (has asked) (has remembered) (has configured) (me-default-level m))))

(define (model-resolve-thinking cfg prov id asked)
  (entry-resolve-thinking (model-lookup-entry prov id) asked
                          (model-used-level prov id) (cfg-default-thinking cfg)))

;; Curated fallback models for built-in/logged-in providers (instant offline display)
(define (builtin-models-for-provider prov)
  (cond
    ((string=? prov "codex")
     (list (make-model-entry "codex" "gpt-5.4"           "GPT-5.4 (Codex)")
           (make-model-entry "codex" "gpt-5.3-codex"     "GPT-5.3 Codex")
           (make-model-entry "codex" "gpt-5.2-codex"     "GPT-5.2 Codex")
           (make-model-entry "codex" "gpt-5.1-codex"     "GPT-5.1 Codex")
           (make-model-entry "codex" "gpt-5.1-codex-mini" "GPT-5.1 Codex Mini")))
    ((string=? prov "claude-code")
     (list (make-model-entry "claude-code" "claude-opus-4-6"       "Claude Opus 4.6")
           (make-model-entry "claude-code" "claude-opus-4-6[1m]"   "Claude Opus 4.6 (1M)")
           (make-model-entry "claude-code" "claude-sonnet-4-6"     "Claude Sonnet 4.6")
           (make-model-entry "claude-code" "claude-sonnet-4-6[1m]" "Claude Sonnet 4.6 (1M)")
           (make-model-entry "claude-code" "claude-haiku-4-5"      "Claude Haiku 4.5")))
    ((string=? prov "openrouter")
     (list (make-model-entry "openrouter" "anthropic/claude-sonnet-4.5" "Claude Sonnet 4.5")
           (make-model-entry "openrouter" "anthropic/claude-opus-4.6"   "Claude Opus 4.6")
           (make-model-entry "openrouter" "openai/gpt-5.2"              "GPT-5.2")
           (make-model-entry "openrouter" "google/gemini-2.5-pro"       "Gemini 2.5 Pro")
           (make-model-entry "openrouter" "deepseek/deepseek-r1"        "DeepSeek R1")))
    ((string=? prov "anthropic")
     (list (make-model-entry "anthropic" "claude-opus-4-6"   "Claude Opus 4.6")
           (make-model-entry "anthropic" "claude-sonnet-4-6" "Claude Sonnet 4.6")
           (make-model-entry "anthropic" "claude-sonnet-4-5" "Claude Sonnet 4.5")
           (make-model-entry "anthropic" "claude-haiku-4-5"  "Claude Haiku 4.5")))
    ((string=? prov "openai")
     (list (make-model-entry "openai" "gpt-5"      "GPT-5")
           (make-model-entry "openai" "gpt-5-mini" "GPT-5 Mini")
           (make-model-entry "openai" "o3"         "o3")))
    (else '())))

;; A model is known to settings and state as "provider/id".
(define (model-key prov id) (string-append prov "/" id))

;; When each model was last used and the thinking level last chosen for it:
;; (collar-models-used-v2 (key epoch) (key epoch level) ...). The first version held
;; (key . epoch).
(define (models-used-path)
  (make-pathname (collar-state-dir) "models-used.sexp"))

(define (models-used-read)
  (let ((form (read-sexp-file (models-used-path))))
    (if (and (pair? form)
             (memq (car form) '(collar-models-used-v1 collar-models-used-v2))
             (list? (cdr form)))
        (filter-map
         (lambda (p)
           (cond
             ((not (and (pair? p) (string? (car p)))) #f)
             ((integer? (cdr p)) (list (car p) (cdr p)))
             ((and (list? p) (<= 2 (length p) 3) (integer? (cadr p))
                   (or (null? (cddr p)) (valid-thinking-level? (caddr p))))
              p)
             (else #f)))
         (cdr form))
        '())))

(define (models-used-write! rows)
  (handle-exceptions _ #f
    (mkdir-p-mode! (collar-state-dir) #o700)
    (write-file-atomic! (models-used-path)
                        (call-with-output-string
                          (lambda (p)
                            (write (cons 'collar-models-used-v2
                                         (if (> (length rows) 200) (take rows 200) rows))
                                   p)
                            (newline p)))
                        #o600)))

(define (model-used-level prov id)
  (let ((row (assoc (model-key prov id) (models-used-read))))
    (and row (pair? (cddr row)) (caddr row))))

;; Put the row of a model first, with this time and this level (#f: no level).
(define (model-used-put! prov id level)
  (let ((key (model-key prov id)))
    (models-used-write!
     (cons (cons key (cons (now-epoch) (if level (list level) '())))
           (filter (lambda (p) (not (string=? (car p) key))) (models-used-read))))))

;; Note that a model is in use now. Written at most once a minute for the same model.
(define *model-used-noted* #f)

(define (model-used! prov id)
  (let ((key (model-key prov id))
        (now (now-epoch)))
    (unless (and *model-used-noted*
                 (string=? (car *model-used-noted*) key)
                 (< (- now (cdr *model-used-noted*)) 60))
      (set! *model-used-noted* (cons key now))
      (model-used-put! prov id (model-used-level prov id)))))

;; Persistent disk cache of discovered model lists:
;; (collar-models-cache-v2 (prov . ((id name ctx levels thinking-mode default) ...)) ...)
;; levels and default are what the catalog said, #f where it said nothing.
(define (models-cache-load)
  (let ((form (read-sexp-file (models-cache-path))))
    (if (and (pair? form) (eq? (car form) 'collar-models-cache-v2) (list? (cdr form)))
        (cdr form)
        '())))

(define (decode-cached-model-row prov row)
  (and (list? row) (>= (length row) 1) (string? (car row))
       (let* ((id (car row))
              (nm (if (and (>= (length row) 2) (string? (cadr row))) (cadr row) id))
              (cx (if (and (>= (length row) 3) (number? (caddr row))) (caddr row) #f))
              (lv (if (and (>= (length row) 4)
                           (list? (list-ref row 3))
                           (null? (filter (lambda (x) (not (valid-thinking-level? x)))
                                          (list-ref row 3))))
                      (list-ref row 3)
                      #f))
              (tm (if (and (>= (length row) 5)
                           (memq (list-ref row 4) '(default effort budget none)))
                      (list-ref row 4)
                      'default))
              (df (and (>= (length row) 6) (valid-thinking-level? (list-ref row 5))
                       (list-ref row 5))))
         (make-model-entry prov id nm lv cx tm df))))

(define (model-lookup-entry prov id)
  (let* ((cache (models-cache-load))
         (c-entry (and (string? prov) (assoc prov cache)))
         (hit (and c-entry (list? (cdr c-entry))
                   (find (lambda (row) (and (list? row) (pair? row) (equal? (car row) id)))
                         (cdr c-entry)))))
    (or (and hit (decode-cached-model-row prov hit))
        (make-model-entry prov id))))

(define (model-thinking-levels prov id)
  (me-levels (model-lookup-entry prov id)))

(define (model-ctx-window prov id)
  (me-ctx (model-lookup-entry prov id)))

(define (claude-default-cached-model)
  (let ((c-entry (assoc "claude-code" (models-cache-load))))
    (and c-entry (list? (cdr c-entry)) (pair? (cdr c-entry))
         (list? (cadr c-entry)) (pair? (cadr c-entry)) (string? (caadr c-entry))
         (caadr c-entry))))

(define (models-cache-save! prov entries)
  (let* ((cur (models-cache-load))
         (serialized (map (lambda (m)
                            (list (me-id m) (me-name m) (me-ctx m)
                                  (vector-ref m 7) (me-thinking-mode m) (vector-ref m 8)))
                          entries))
         (next (cons (cons prov serialized)
                     (filter (lambda (p) (not (equal? (car p) prov))) cur)))
         (path (models-cache-path))
         (dir (pathname-directory path))
         (out (call-with-output-string
                (lambda (p)
                  (display "(collar-models-cache-v2" p)
                  (for-each (lambda (e) (display "\n  " p) (write e p)) next)
                  (display ")\n" p)))))
    (when dir (mkdir-p-mode! dir #o700))
    (handle-exceptions _ #f (write-file-atomic! path out #o600))))

;; Deduplicate model entries by (provider, id), preserving earlier entries.
(define (dedup-models lst)
  (let ((seen (make-hash-table equal?)))
    (let loop ((xs lst) (acc '()))
      (if (null? xs)
          (reverse acc)
          (let* ((m (car xs))
                 (k (cons (me-provider m) (me-id m))))
            (if (hash-table-ref/default seen k #f)
                (loop (cdr xs) acc)
                (begin
                  (hash-table-set! seen k #t)
                  (loop (cdr xs) (cons m acc)))))))))

;; Collect initial snapshot of available models across configured + logged-in providers.
(define (collect-available-models cfg #!optional (cur-prov #f) (cur-model #f))
  (cfg-ensure-secrets! cfg)
  (let* ((cache (models-cache-load))
         (logged (auth-logged-in-providers))
         (custom-names (filter-map (lambda (p) (and (pair? p) (string? (car p)) (car p)))
                                   (cfg-providers cfg)))
         (env-provs (filter identity
                            (list (and (cfg-secret-or-env cfg "ANTHROPIC_API_KEY") "anthropic")
                                  (and (cfg-secret-or-env cfg "OPENROUTER_API_KEY") "openrouter")
                                  (and (cfg-secret-or-env cfg "OPENAI_API_KEY") "openai")
                                  (and (auth-find-bin "claude") "claude-code"))))
         (all-provs (delete-duplicates (append (if cur-prov (list cur-prov) '())
                                               custom-names logged env-provs)))
         (models '()))
    ;; Always include currently active model first
    (when (and (string? cur-prov) (string? cur-model)
               (> (string-length cur-prov) 0) (> (string-length cur-model) 0)
               (not (string=? cur-prov "unconfigured")))
      (set! models (cons (model-lookup-entry cur-prov cur-model) models)))
    ;; Include cached & configured & builtin models for every available provider
    (for-each
     (lambda (pname)
       (let* ((c-entry (assoc pname cache))
              (has-cache? (and c-entry (list? (cdr c-entry)) (pair? (cdr c-entry)))))
         (when has-cache?
           (for-each (lambda (row)
                       (let ((me (decode-cached-model-row pname row)))
                         (when me (set! models (cons me models)))))
                     (cdr c-entry)))
         (let ((custom (assoc pname (cfg-providers cfg))))
           (when (and custom (list? (cdr custom)))
             (let ((ms (sexp-ref (cdr custom) "models" '())))
               (when (list? ms)
                 (for-each (lambda (mid)
                             (when (string? mid)
                               (set! models (cons (make-model-entry pname mid) models))))
                           ms)))))
         ;; For claude-code, rely on live CLI discovery / cache (avoid stale hardcoded versions).
         (unless (string=? pname "claude-code")
           (for-each (lambda (bm) (set! models (cons bm models)))
                     (builtin-models-for-provider pname)))))
     all-provs)
    (dedup-models (reverse models))))

;;; Catalogs are cached on disk and refetched at most once per five minutes.
;;; The cache file's mtime is the clock, so the limit holds across processes;
;;; the last attempt is remembered too, so a failing provider is not hammered.
;;; A provider that has no list yet (you have just signed in) does not wait for that
;;; clock: it is asked when the picker opens, though no more often than every half minute.
(define *catalog-ttl-s* 300)
(define *catalog-retry-s* 30)
(define *catalog-last-attempt* 0)
(define *catalog-asked* '())             ; (provider . epoch) of this process's requests
(define (catalog-mark!) (set! *catalog-last-attempt* (now-epoch)))
(define (catalog-stale?)
  (let ((mt (file-mtime-ms (models-cache-path))))
    (>= (- (now-epoch) (max (if mt (quotient mt 1000) 0) *catalog-last-attempt*)) *catalog-ttl-s*)))

;;; Non-blocking model catalog refresh jobs (multiplexed by TUI poll(2) loop)

(define-record-type catalog-job
  (make-catalog-job provider kind pid fd cfg-path chunks deadline-ms done?)
  catalog-job?
  (provider    cj-provider)
  (kind        cj-kind)        ;; 'openai | 'openrouter | 'anthropic | 'codex | 'claude-code
  (pid         cj-pid)
  (fd          cj-fd          cj-fd-set!)
  (cfg-path    cj-cfg-path)
  (chunks      cj-chunks      cj-chunks-set!)
  (deadline-ms cj-deadline-ms)
  (done?       cj-done?       cj-done?-set!))

(define (catalog-job-abort! cj)
  (when cj
    (when (>= (cj-fd cj) 0)
      (fd-close! (cj-fd cj))
      (cj-fd-set! cj -1))
    (when (> (cj-pid cj) 0)
      (proc-kill-group! (cj-pid cj) SIGTERM)
      (proc-wait-nb (cj-pid cj)))
    (when (and (cj-cfg-path cj) (file-exists? (cj-cfg-path cj)))
      (handle-exceptions _ #f (delete-file (cj-cfg-path cj))))
    (cj-done?-set! cj #t)))

(define (catalog-spawn-curl prov kind url headers)
  (let* ((dir (collar-state-dir))
         (tag (string-append "cat-" prov "-" (number->string (sys-getpid)) "-" (number->string (now-ms))))
         (cfg-path (make-pathname dir (string-append tag ".cfg")))
         (curl-bin (or (get-environment-variable "COLLAR_CURL") (sys-default-curl)))
         (hdr-lines (apply string-append
                           (map (lambda (kv)
                                  (string-append "header = \""
                                                 (auth-curl-esc (car kv)) ": "
                                                 (auth-curl-esc (cdr kv)) "\"\n"))
                                headers)))
         (cfg-text (string-append "url = \"" (auth-curl-esc url) "\"\n" hdr-lines)))
    (mkdir-p-mode! dir #o700)
    (write-file-atomic! cfg-path cfg-text #o600)
    (let ((proc (proc-spawn (list curl-bin "-sS" "--connect-timeout" "8" "--max-time" "12" "-K" cfg-path)
                            '() #f #f)))
      (if (not proc)
          (begin (when (file-exists? cfg-path) (delete-file cfg-path)) #f)
          (make-catalog-job prov kind (vector-ref proc 0) (vector-ref proc 1)
                            cfg-path '() (+ (now-ms) 13000) #f)))))

(define (catalog-spawn-claude-code)
  (let ((cbin (auth-find-bin "claude")))
    (if (not cbin)
        #f
        (let ((proc (with-tmp-cwd
                     (lambda ()
                       (proc-spawn
                        (list cbin "-p"
                              "--input-format" "stream-json"
                              "--output-format" "stream-json"
                              "--verbose"
                              "--tools" ""
                              "--setting-sources" ""
                              "--settings" "{\"disableAllHooks\":true}"
                              "--strict-mcp-config"
                              "--disable-slash-commands"
                              "--no-session-persistence")
                        (claude-subscription-env-unset)
                        #f #t)))))
          (if (not proc)
              #f
              (let ((pid (vector-ref proc 0))
                    (rfd (vector-ref proc 1))
                    (wfd (vector-ref proc 2)))
                (sys-ignore-sigpipe!)
                (fd-write-all! wfd "{\"type\":\"control_request\",\"request_id\":\"initialize\",\"request\":{\"subtype\":\"initialize\"}}\n")
                (fd-close! wfd)
                (make-catalog-job "claude-code" 'claude-code pid rfd #f '() (+ (now-ms) 8000) #f)))))))

;; Start background catalog refresh jobs for the configured and signed-in providers:
;; all of them, or only those that have no cached list yet.
(define (catalog-start-refreshes! cfg #!optional (only-missing? #f))
  (cfg-ensure-secrets! cfg)
  (let ((jobs '())
        (seen (make-hash-table equal?))
        (cache (if only-missing? (models-cache-load) '()))
        (now (now-epoch)))
    (define (wanted? prov)
      (or (not only-missing?)
          (and (not (assoc prov cache))
               (let ((a (assoc prov *catalog-asked*)))
                 (or (not a) (>= (- now (cdr a)) *catalog-retry-s*))))))
    (define (add-job! prov j)
      (when j
        (set! *catalog-asked*
              (cons (cons prov now) (filter (lambda (p) (not (equal? (car p) prov))) *catalog-asked*)))
        (set! jobs (cons j jobs))))
    ;; Custom providers from config.sexp
    (for-each
     (lambda (entry)
       (when (and (pair? entry) (string? (car entry)) (list? (cdr entry)))
         (let* ((pname (car entry))
                (pcfg (cdr entry))
                (api (or (sexp-ref pcfg "api" "openai-chat") "openai-chat"))
                (burl (sexp-ref pcfg "baseUrl" #f))
                (key (cfg-resolve-custom-key cfg pcfg)))
           (hash-table-set! seen pname #t)
           (when (and (wanted? pname)
                      (string? burl) (> (string-length burl) 0) (string? key) (> (string-length key) 0))
             (let ((base (if (str-suffix? "/" burl) (substring burl 0 (- (string-length burl) 1)) burl)))
               (if (string=? api "anthropic")
                   (add-job! pname (catalog-spawn-curl pname 'anthropic (string-append base "/v1/models")
                                                       `(("x-api-key" . ,key) ("anthropic-version" . "2023-06-01"))))
                   (add-job! pname (catalog-spawn-curl pname 'openai (string-append base "/models")
                                                       `(("Authorization" . ,(string-append "Bearer " key))
                                                         ("Accept" . "application/json"))))))))))
     (cfg-providers cfg))
    ;; OpenRouter (auth.sexp or OPENROUTER_API_KEY)
    (unless (or (hash-table-ref/default seen "openrouter" #f) (not (wanted? "openrouter")))
      (let* ((cred (auth-get "openrouter"))
             (key (or (and cred (sexp-ref cred 'key #f))
                      (cfg-secret-or-env cfg "OPENROUTER_API_KEY"))))
        (when (and (string? key) (> (string-length key) 0))
          (add-job! "openrouter" (catalog-spawn-curl "openrouter" 'openrouter
                                        "https://openrouter.ai/api/v1/models/user"
                                        `(("Authorization" . ,(string-append "Bearer " key))
                                          ("Accept" . "application/json")))))))
    ;; Codex (auth.sexp)
    (unless (or (hash-table-ref/default seen "codex" #f) (not (wanted? "codex")))
      (receive (acc aid) (auth-resolve-codex!)
        (when (and (string? acc) (> (string-length acc) 0))
          (add-job! "codex" (catalog-spawn-curl "codex" 'codex
                                        (string-append *codex-base-url* "/models?client_version=" *codex-client-version*)
                                        (append `(("Authorization" . ,(string-append "Bearer " acc))
                                                  ("originator" . "codex_cli_rs")
                                                  ("Accept" . "application/json"))
                                                (if aid `(("ChatGPT-Account-Id" . ,aid)) '())))))))
    ;; Claude Code (auth.sexp or claude CLI on PATH)
    (unless (or (hash-table-ref/default seen "claude-code" #f) (not (wanted? "claude-code")))
      (when (or (auth-get "claude-code") (auth-find-bin "claude"))
        (add-job! "claude-code" (catalog-spawn-claude-code))))
    ;; Anthropic env key
    (unless (or (hash-table-ref/default seen "anthropic" #f) (not (wanted? "anthropic")))
      (let ((ak (cfg-secret-or-env cfg "ANTHROPIC_API_KEY")))
        (when (and ak (> (string-length ak) 0))
          (add-job! "anthropic" (catalog-spawn-curl "anthropic" 'anthropic "https://api.anthropic.com/v1/models"
                                        `(("x-api-key" . ,ak) ("anthropic-version" . "2023-06-01")))))))
    ;; OpenAI env key
    (unless (or (hash-table-ref/default seen "openai" #f) (not (wanted? "openai")))
      (let ((ok (cfg-secret-or-env cfg "OPENAI_API_KEY")))
        (when (and ok (> (string-length ok) 0))
          (add-job! "openai" (catalog-spawn-curl "openai" 'openai "https://api.openai.com/v1/models"
                                        `(("Authorization" . ,(string-append "Bearer " ok))))))))
    (reverse jobs)))

(define (claude-build-catalog-models rows)
  (let ((entries '()))
    (define (upsert! id entry skip-if-exists?)
      (let ((exists? (any (lambda (e) (string=? (me-id e) id)) entries)))
        (cond
          ((and skip-if-exists? exists?) #f)
          (exists?
           (set! entries (map (lambda (e) (if (string=? (me-id e) id) entry e)) entries)))
          (else
           (set! entries (append entries (list entry)))))))
    (for-each
     (lambda (row)
       (when (json-object? row)
         (let* ((val (json-alist-ref row "value" ""))
                (resolved (json-alist-ref row "resolvedModel" #f))
                (target (if (and (string? resolved) (> (string-length resolved) 0)) resolved val)))
           (when (and (string? val) (> (string-length val) 0) (string? target))
             (let* ((version (if (str-suffix? "[1m]" target)
                                 (substring target 0 (- (string-length target) 4))
                                 target)))
               (when (str-prefix? "claude-" version)
                 (let* ((extended? (or (str-suffix? "[1m]" val) (str-suffix? "[1m]" target)))
                        (id (if extended? (string-append version "[1m]") version))
                        (eff-raw (json-alist-ref row "supportedEffortLevels" #f))
                        (effort (if (vector? eff-raw)
                                    (filter valid-thinking-level? (vector->list eff-raw))
                                    '()))
                        (supports-off? (not (eq? (json-alist-ref row "supportsThinkingOff" #t) #f)))
                        (fixed-budget? (and (null? effort) supports-off? (claude-fixed-budget-model? version)))
                        (levels (order-thinking-levels
                                 (append (if supports-off? '("off") '()) effort)))
                        (mode (cond
                                ((pair? effort) 'effort)
                                (fixed-budget? 'budget)
                                (else 'none)))
                        (short? (or (claude-1m-disabled?)
                                    (and (not extended?) (claude-4-6-short-model? version))))
                        (row-ctx (json-alist-ref row "contextWindow" #f))
                        (known-ctx (cond
                                     ((and (number? row-ctx) (> row-ctx 0))
                                      (inexact->exact (truncate row-ctx)))
                                     ((str-contains? (string-downcase version) "fable-5") 1000000)
                                     (else 200000)))
                        (ctx (cond
                               (short? (min 200000 known-ctx))
                               (extended? 1000000)
                               (else known-ctx)))
                        (disp (json-alist-ref row "displayName" #f))
                        (nm (if (string=? val "default")
                                id
                                (if (and (string? disp) (> (string-length disp) 0)) disp id)))
                        (entry (make-model-entry "claude-code" id nm levels ctx mode)))
                   (upsert! id entry (string=? val "default")))))))))
     rows)
    entries))

;; The thinking stops a catalog row declares and the level the model starts at, as
;; (levels . default), or #f where the row says nothing. Their "none" is collar's "off".
(define (catalog-row-thinking kind row)
  (let* ((off (lambda (l) (if (equal? l "none") "off" l)))
         (th
          (case kind
            ((codex)
             (let ((ls (json-alist-ref row "supported_reasoning_levels" #f)))
               (and (vector? ls)
                    (cons (filter-map (lambda (l) (and (json-object? l) (json-alist-ref l "effort" #f)))
                                      (vector->list ls))
                          (json-alist-ref row "default_reasoning_level" #f)))))
            ((openrouter)
             ;; A row with no "reasoning" is a model that does not reason. In one,
             ;; "supported_efforts" null is every value of the gateway, and "mandatory"
             ;; is a model that cannot be told "none".
             (let ((r (json-alist-ref row "reasoning" #f)))
               (if (not (json-object? r))
                   (cons '() #f)
                   (let* ((es (json-alist-ref r "supported_efforts" #f))
                          (all (cond ((eq? es 'null) '("none" "minimal" "low" "medium" "high" "xhigh" "max"))
                                     ((vector? es) (vector->list es))
                                     (else '()))))
                     (cons (if (eq? (json-alist-ref r "mandatory" #f) #t)
                               (filter (lambda (l) (not (equal? l "none"))) all)
                               all)
                           (json-alist-ref r "default_effort" #f))))))
            ((anthropic)
             (let* ((caps (json-alist-ref row "capabilities" #f))
                    (sub (lambda (o k) (and (json-object? o) (json-alist-ref o k #f))))
                    (yes? (lambda (o k) (eq? (sub (sub o k) "supported") #t)))
                    (eff (sub caps "effort")))
               ;; an effort goes with adaptive thinking, so a model without it has none
               (and (json-object? caps)
                    (let ((types (sub (sub caps "thinking") "types")))
                      (cons (append (if (yes? types "disabled") '("none") '())
                                    (if (yes? types "between_tools") '("between_tools") '())
                                    (if (and (yes? types "adaptive") (json-object? eff))
                                        (filter (lambda (k) (yes? eff k)) (map car eff))
                                        '()))
                            #f)))))
            (else #f))))
    (and th
         (cons (order-thinking-levels (map off (filter valid-thinking-level? (car th))))
               (and (valid-thinking-level? (cdr th)) (off (cdr th)))))))

(define (catalog-parse-output prov kind raw)
  (case kind
    ((claude-code)
     (let loop ((lines (str-split-lines raw)))
       (if (null? lines)
           '()
           (let* ((obj (json-parse-safe (str-trim (car lines))))
                  (resp (and obj (json-object? obj) (json-alist-ref obj "response" #f)))
                  (req-id (and (json-object? resp) (json-alist-ref resp "request_id" #f)))
                  (sub (and (json-object? resp) (json-alist-ref resp "subtype" #f)))
                  (inner (and (equal? req-id "initialize") (equal? sub "success")
                              (json-alist-ref resp "response" #f)))
                  (ms (and (json-object? inner) (json-alist-ref inner "models" #f))))
             (if (vector? ms)
                 (claude-build-catalog-models (vector->list ms))
                 (loop (cdr lines)))))))
    (else
     (let ((obj (json-parse-safe raw)))
       (if (not (and obj (json-object? obj)))
           '()
           (let ((arr (or (json-alist-ref obj "data" #f)
                          (json-alist-ref obj "models" #f))))
             (if (not (vector? arr))
                 '()
                 (filter-map
                  (lambda (row)
                    (and (json-object? row)
                         (let* ((id (or (json-alist-ref row "id" #f)
                                        (json-alist-ref row "slug" #f)))
                                (nm (or (json-alist-ref row "name" #f)
                                        (json-alist-ref row "display_name" #f)
                                        id))
                                (ctx (or (json-alist-ref row "context_length" #f)
                                         (json-alist-ref row "context_window" #f))))
                           (and (string? id) (> (string-length id) 0)
                                (not (str-suffix? ":batch" id))
                                ;; codex marks the rows its own picker leaves out
                                (or (not (eq? kind 'codex))
                                    (equal? (json-alist-ref row "visibility" "list") "list"))
                                (if (eq? kind 'openrouter)
                                    ;; Filter to chat models supporting tools when metadata is present
                                    (let ((sp (json-alist-ref row "supported_parameters" #f)))
                                      (or (not (vector? sp))
                                          (any (lambda (x) (equal? x "tools")) (vector->list sp))))
                                    #t)
                                (let ((th (catalog-row-thinking kind row)))
                                  (make-model-entry prov id nm (and th (car th)) (and (number? ctx) ctx)
                                                    'default (and th (cdr th))))))))
                  (vector->list arr)))))))))

;; Pump one catalog job. Returns #f while still running, or list of discovered model-entries when done.
(define (catalog-job-pump! cj)
  (if (cj-done? cj)
      '()
      (begin
        (when (>= (now-ms) (cj-deadline-ms cj))
          (catalog-job-abort! cj))
        (if (cj-done? cj)
            '()
            (let loop ()
              (let ((c (fd-read-nb (cj-fd cj) 16384)))
                (cond
                  ((not c)
                   (fd-close! (cj-fd cj))
                   (cj-fd-set! cj -1)
                   (proc-wait-nb (cj-pid cj))
                   (when (and (cj-cfg-path cj) (file-exists? (cj-cfg-path cj)))
                     (handle-exceptions _ #f (delete-file (cj-cfg-path cj))))
                   (cj-done?-set! cj #t)
                   (let* ((raw (apply string-append (reverse (cj-chunks cj))))
                          (parsed (catalog-parse-output (cj-provider cj) (cj-kind cj) raw)))
                     (when (pair? parsed)
                       (models-cache-save! (cj-provider cj) parsed))
                     parsed))
                  ((string=? c "") #f)
                  (else
                   (cj-chunks-set! cj (cons c (cj-chunks cj)))
                   (loop)))))))))
