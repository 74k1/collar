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
        ;; a codex sign-in from before collar registered as a client of its own is no use
        (filter (lambda (p)
                  (not (and (pair? p) (equal? (car p) "codex") (list? (cdr p))
                            (sexp-ref (cdr p) 'type #f) (not (sexp-ref (cdr p) 'client-id #f)))))
                (cdr form))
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
  ;; a record without a type keeps a registration, not a sign-in
  (filter-map (lambda (p) (and (pair? p) (string? (car p)) (list? (cdr p)) (sexp-ref (cdr p) 'type #f) (car p)))
              (auth-load)))

;;; ---------------------------------------------------------------------------
;;; Curl requests
;;; ---------------------------------------------------------------------------

(define (auth-curl-esc s)
  (str-replace-all (str-replace-all s "\\" "\\\\") "\"" "\\\""))

(define (auth-curl-result raw)
  (let* ((marker "\n__COLLAR_STATUS__:")
         (idx (str-last-index-of raw marker)))
    (if idx
        (cons (or (string->number (str-trim (substring raw (+ idx (string-length marker))))) 0)
              (substring raw 0 idx))
        (cons 0 raw))))

;; Synchronous short HTTP request via curl with 0600 -K config + optional body file.
;; Returns (cons http-status body-string).
(define (auth-curl-sync method url headers body #!optional (timeout-s 20))
  (let* ((dir (collar-state-dir))
         (tag (string-append "auth-" (number->string (sys-getpid)) "-" (number->string (now-ms))))
         (cfg-path (make-pathname dir (string-append tag ".cfg")))
         (body-path (and body (make-pathname dir (string-append tag ".body"))))
         (curl-bin (or (get-environment-variable "COLLAR_CURL") (sys-default-curl)))
         (hdr-lines (string-concat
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
    (let* ((argv (append (list curl-bin "-q" "-sS" "--max-filesize" (if body "65536" "16777216") "--connect-timeout" "15"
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
                          (proc-reap! pid)
                          (auth-curl-result (string-concat-rev chunks)))
                         ((string=? c "")
                          (if (>= (now-ms) deadline)
                              (begin (proc-kill-group! pid SIGKILL) (fd-close! fd) (proc-reap! pid)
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
  (let ((cbin (find-in-path "claude")))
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
                       (proc-reap! pid)
                       (let* ((raw (str-trim (string-concat-rev chunks)))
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
                           (begin (proc-kill-group! pid SIGKILL) (fd-close! fd) (proc-reap! pid)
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
;;; Codex: Sign in with ChatGPT for open-source clients, and token refresh
;;; ---------------------------------------------------------------------------
;;; https://developers.openai.com/siwc/token-sharing-open-source
;;; The first sign-in registers collar as a client of the operator's ChatGPT account;
;;; later sign-ins and every refresh use the client id that registration issued.
;;; Requests go to the public API with the access token.

(define *codex-auth-url*   "https://auth.openai.com/api/accounts/authorize")
(define *codex-token-url*  "https://auth.openai.com/api/accounts/oauth/token")
(define *codex-issuer*     "https://auth.openai.com")
(define *codex-base-url*   "https://api.openai.com/v1")
(define *codex-scope*      "openid profile email offline_access resource.invoke chatgpt.tokens.use.direct")
(define *codex-plan-scope* "chatgpt.tokens.use.direct")

;; Refresh errors after which the refresh token is of no use.
(define *codex-dead-refresh-codes*
  '("invalid_grant" "invalid_refresh_token" "token_expired" "refresh_token_expired"
    "refresh_token_invalidated" "refresh_token_reused"))

;; The claims of a JSON Web Token, its signature unchecked; #f if malformed.
(define (jwt-claims token)
  (and (string? token)
       (let ((parts (string-split token ".")))
         (and (>= (length parts) 2)
              (let ((obj (json-parse-safe (base64url-decode (cadr parts)))))
                (and (json-object? obj) obj))))))

;; The claims of the ID token a sign-in returned, if it names OpenAI's issuer, this
;; client, this attempt's nonce and a time not yet past; else #f. The signature is not
;; checked: the token came from the token endpoint over TLS (OpenID Connect Core 1.0,
;; 3.1.3.7, item 6).
(define (codex-id-token-claims token client-id nonce)
  (let ((c (jwt-claims token)))
    (and c
         (equal? (json-alist-ref c "iss" #f) *codex-issuer*)
         (let ((aud (json-alist-ref c "aud" #f)))
           (or (equal? aud client-id)
               (and (vector? aud) (member client-id (vector->list aud)) #t)))
         (let ((exp (json-alist-ref c "exp" #f)))
           (and (number? exp) (> exp (now-epoch))))
         (equal? (json-alist-ref c "nonce" #f) nonce)
         (string? (json-alist-ref c "sub" #f))
         c)))

;; A random host identifier: a version 4 UUID as a URN (RFC 9562).
(define (codex-new-host-id)
  (let* ((h (bytes->hex (sys-random-bytes 16)))
         (variant (string-ref "89ab" (modulo (string->number (substring h 16 17) 16) 4))))
    (string-append "urn:uuid:" (substring h 0 8) "-" (substring h 8 12)
                   "-4" (substring h 13 16) "-" (string variant) (substring h 17 20)
                   "-" (substring h 20 32))))

;; The record auth.sexp keeps for codex. The registration and the identity outlive a
;; sign-out; the tokens, and the type that marks a signed-in record, do not.
(define (codex-record reg #!optional tokens)
  (append (if tokens '((type . "oauth")) '())
          (filter (lambda (p) (memq (car p) '(client-id host-id subject email))) reg)
          (or tokens '())))

;; The token fields of a token response. A response without a refresh token or scopes
;; keeps those of prev.
(define (oauth-tokens prev obj)
  (let ((exp-in (json-alist-ref obj "expires_in" 3600))
        (old (lambda (k) (and prev (sexp-ref prev k #f)))))
    `((access  . ,(json-alist-ref obj "access_token" ""))
      (refresh . ,(or (json-alist-ref obj "refresh_token" #f) (old 'refresh) ""))
      (expires . ,(+ (now-epoch)
                     (max 60 (- (if (number? exp-in) (inexact->exact (truncate exp-in)) 3600) 60))))
      (scopes  . ,(let ((s (json-alist-ref obj "scope" #f)))
                    (if (string? s) s (or (old 'scopes) "")))))))

(define (codex-plan-granted? rec)
  (and (member *codex-plan-scope* (string-split (sexp-ref rec 'scopes "") " ")) #t))

(define (oauth-token-current? rec)
  (let ((exp (sexp-ref rec 'expires 0))
        (acc (sexp-ref rec 'access #f)))
    (and (number? exp) (< (now-epoch) exp) (string? acc) (> (string-length acc) 0))))

;; The code of an OAuth error body or of an API error object; #f if neither.
(define (codex-error-code obj)
  (and (json-object? obj)
       (let ((e (json-alist-ref obj "error" #f)))
         (cond ((string? e) e)
               ((json-object? e) (json-alist-ref e "code" #f))
               (else #f)))))

;; Trade the refresh token for new tokens. Refresh tokens rotate, so collar processes
;; take turns: under the lock, a record another process renewed meanwhile is used as
;; it is. Returns the record to use, or #f when the sign-in is gone.
(define (oauth-refresh-token! provider cred)
  (let ((lfd (file-lock! (make-pathname (collar-state-dir) "auth.lock"))))
    (if (< lfd 0)
        cred
        (dynamic-wind
         void
         (lambda ()
           (let ((cur (auth-get provider)))
             (cond ((not (and cur (sexp-ref cur 'type #f))) #f)
                   ((oauth-token-current? cur) cur)
                   ((string=? provider "grok") (grok-refresh-locked! cur))
                   (else (codex-refresh-locked! cur)))))
         (lambda () (fd-close! lfd))))))

(define (codex-refresh-locked! cred)
  (let ((rt (sexp-ref cred 'refresh #f))
        (cid (sexp-ref cred 'client-id #f)))
    (if (not (and (string? rt) (> (string-length rt) 0) (string? cid)))
        cred
        (let* ((res (auth-curl-sync "POST" *codex-token-url*
                                    '(("Content-Type" . "application/x-www-form-urlencoded")
                                      ("Accept" . "application/json"))
                                    (string-append "grant_type=refresh_token"
                                                   "&client_id=" (url-encode cid)
                                                   "&refresh_token=" (url-encode rt)
                                                   "&resource=" (url-encode *codex-base-url*))
                                    20))
               (code (car res))
               (obj (json-parse-safe (cdr res))))
          (cond
            ((and (>= code 200) (< code 300) (json-object? obj)
                  (string? (json-alist-ref obj "access_token" #f)))
             (let ((next (codex-record cred (oauth-tokens cred obj))))
               (auth-save! "codex" next)
               next))
            ((member (codex-error-code obj) *codex-dead-refresh-codes*)
             (auth-save! "codex" (codex-record cred))
             #f)
            (else cred))))))

(define (auth-resolve-oauth! provider)
  (let* ((cred (auth-get provider))
         (cur (and cred (sexp-ref cred 'type #f)
                   (if (oauth-token-current? cred) cred (oauth-refresh-token! provider cred))))
         (acc (and cur (sexp-ref cur 'access #f))))
    (and (string? acc) (> (string-length acc) 0) acc)))

;; Sign out of codex: ask OpenAI to end the renewable session, then drop the tokens and
;; keep the registration. Returns #f if OpenAI did not confirm the end.
(define (codex-logout!)
  (let* ((cred (or (auth-get "codex") '()))
         (rt (sexp-ref cred 'refresh #f))
         (cid (sexp-ref cred 'client-id #f))
         (ended?
          (or (not (and (string? rt) (> (string-length rt) 0) (string? cid)))
              (let* ((disc (auth-curl-sync "GET" (string-append *codex-issuer* "/.well-known/openid-configuration")
                                           '(("Accept" . "application/json")) #f 10))
                     (obj (and (= (car disc) 200) (json-parse-safe (cdr disc))))
                     (url (and (json-object? obj) (json-alist-ref obj "revocation_endpoint" #f))))
                (and (string? url) (str-prefix? (string-append *codex-issuer* "/") url)
                     (= 200 (car (auth-curl-sync "POST" url
                                                 '(("Content-Type" . "application/x-www-form-urlencoded"))
                                                 (string-append "token=" (url-encode rt)
                                                                "&token_type_hint=refresh_token"
                                                                "&client_id=" (url-encode cid))
                                                 20))))))))
    (auth-save! "codex" (codex-record cred))
    ended?))

;; Remove the stored sign-in of provider. Returns #f, or a warning for the operator.
(define (auth-logout! provider)
  (cond
    ((string=? provider "codex")
     (and (not (codex-logout!))
          "Logged out of codex, but OpenAI did not confirm the end of the session. Disconnect collar in ChatGPT Settings."))
    ((string=? provider "grok") (grok-logout!))
    (else (auth-delete! provider) #f)))

;;; ---------------------------------------------------------------------------
;;; Non-blocking OAuth PKCE login session (openrouter, codex)
;;; ---------------------------------------------------------------------------

(define-record-type login-session
  (make-login-session provider listen-fd verifier state auth-url redirect-uri deadline-ms
                      nonce client-id)
  login-session?
  (provider     ls-provider)
  (listen-fd    ls-listen-fd    ls-listen-fd-set!)
  (verifier     ls-verifier)
  (state        ls-state)
  (auth-url     ls-auth-url)
  (redirect-uri ls-redirect-uri)
  (deadline-ms  ls-deadline-ms)
  (nonce        ls-nonce)          ; codex: the OpenID nonce of this attempt
  (client-id    ls-client-id))     ; codex: the client id the request named

(define (login-abort! ls)
  (when (grok-login? ls) (catalog-job-abort! (gl-job ls)))
  (when (and (login-session? ls) (>= (ls-listen-fd ls) 0))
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
         (make-login-session "openrouter" lfd verifier state url redir deadline #f #f)))
      ((string=? provider "codex")
       (let* ((reg (or (auth-get "codex") '()))
              (issued (sexp-ref reg 'client-id #f))
              ;; the host keeps one identifier from before its first sign-in on
              (host (or (sexp-ref reg 'host-id #f)
                        (let ((h (codex-new-host-id)))
                          (auth-save! "codex" (cons (cons 'host-id h) reg))
                          h)))
              (client (or issued "dynamic_agent_client"))
              (email (and issued (sexp-ref reg 'email #f)))
              (bound (tcp-listen-loopback 0))
              (lfd (if bound (car bound) -1))
              (port (if bound (cdr bound) 1455))
              (redir (string-append "http://127.0.0.1:" (number->string port) "/auth/callback"))
              (nonce (bytes->hex (sys-random-bytes 16)))
              (url (string-append *codex-auth-url*
                                  "?client_id=" (url-encode client)
                                  (if issued "" "&agent_name_hint=collar")
                                  "&ext_agent_host_id=" (url-encode host)
                                  (if (string? email) (string-append "&login_hint=" (url-encode email)) "")
                                  ;; the operator declined use of the plan before: ask again
                                  (if (and issued (sexp-ref reg 'scopes #f) (not (codex-plan-granted? reg)))
                                      "&prompt=consent"
                                      "")
                                  "&response_type=code"
                                  "&redirect_uri=" (url-encode redir)
                                  "&scope=" (url-encode *codex-scope*)
                                  "&resource=" (url-encode *codex-base-url*)
                                  "&state=" (url-encode state)
                                  "&nonce=" (url-encode nonce)
                                  "&code_challenge_method=S256"
                                  "&code_challenge=" (url-encode challenge))))
         (make-login-session "codex" lfd verifier state url redir deadline nonce client)))
      (else
       (error "login-start-oauth!: unsupported provider" provider)))))

(define (login-exchange-code! ls code got-state #!optional got-cid)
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
       (codex-exchange-code! ls code got-state got-cid))
      (else (cons 'error "Unsupported OAuth provider.")))))

;; Finish a codex sign-in: take the client id the callback issued, trade the code for
;; tokens, and keep them if the ID token names this client, attempt and account.
(define (codex-exchange-code! ls code got-state got-cid)
  (let* ((sent (ls-client-id ls))
         (new? (string=? sent "dynamic_agent_client"))
         (got (and (string? got-cid) (> (string-length got-cid) 0) got-cid))
         (cid (cond
                (new? (and got (not (string=? got sent)) got))
                ((or (not got) (string=? got sent)) sent)
                (else #f)))
         (reg (or (auth-get "codex") '())))
    (cond
      ((not (equal? got-state (ls-state ls)))
       (cons 'error "Codex sign-in: the state does not match this attempt. The result is rejected."))
      ((not cid)
       (cons 'error (if new?
                        "Codex sign-in: the callback names no issued client, so the registration is incomplete. Paste the whole callback URL."
                        "Codex sign-in: the callback names a client other than this registration. The result is rejected.")))
      (else
       ;; a registration is kept even if the exchange fails: the next attempt reuses it
       (when new?
         (auth-save! "codex" (codex-record (cons (cons 'client-id cid) reg))))
       (let* ((res (auth-curl-sync "POST" *codex-token-url*
                                   '(("Content-Type" . "application/x-www-form-urlencoded")
                                     ("Accept" . "application/json"))
                                   (string-append "grant_type=authorization_code"
                                                  "&client_id=" (url-encode cid)
                                                  "&code=" (url-encode code)
                                                  "&code_verifier=" (url-encode (ls-verifier ls))
                                                  "&redirect_uri=" (url-encode (ls-redirect-uri ls))
                                                  "&resource=" (url-encode *codex-base-url*))
                                   20))
              (st (car res))
              (obj (and (>= st 200) (< st 300) (json-parse-safe (cdr res))))
              (claims (and (json-object? obj)
                           (string? (json-alist-ref obj "access_token" #f))
                           (codex-id-token-claims (json-alist-ref obj "id_token" #f) cid (ls-nonce ls))))
              (sub (and claims (json-alist-ref claims "sub" #f)))
              (email (and claims (json-alist-ref claims "email" #f)))
              (known (sexp-ref reg 'subject #f)))
         (cond
           ((not (json-object? obj))
            (cons 'error (string-append "Codex token exchange failed (HTTP " (number->string st) "): " (cdr res))))
           ((not claims)
            (cons 'error "Codex sign-in: the ID token does not name this issuer, client and attempt, or has expired. The result is rejected."))
           ((and (not new?) known (not (equal? known sub)))
            (cons 'error "Codex sign-in: this is another account than the one registered. The result is rejected."))
           (else
            (let ((rec (codex-record `((client-id . ,cid)
                                       (host-id . ,(sexp-ref reg 'host-id ""))
                                       (subject . ,sub)
                                       ,@(if (string? email) `((email . ,email)) '()))
                                     (oauth-tokens #f obj))))
              (auth-save! "codex" rec)
              (if (codex-plan-granted? rec)
                  (cons 'ok (string-append "Logged in to codex"
                                           (if (string? email) (string-append " as " email) "") "."))
                  (cons 'error "Signed in to codex, but use of the ChatGPT plan was not allowed. Run /login codex again and allow it."))))))))))

;; Parse query parameters from an HTTP request line or pasted callback URL: the code,
;; state, error and issued client id, each #f if absent.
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
               (err  (let ((p (assoc "error" params))) (and p (cdr p))))
               (cid  (let ((p (assoc "client_id" params))) (and p (cdr p)))))
          (values code st err cid))
        (values #f #f #f #f))))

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
                    (receive (code st err cid) (extract-code-state-from-text target)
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
                         (login-exchange-code! ls code st cid))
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
       (receive (code st err cid) (extract-code-state-from-text t)
         (cond
           (err
            (login-abort! ls)
            (cons 'error (string-append "OAuth error: " err)))
           ((and (string? code) (> (string-length code) 0))
            (login-exchange-code! ls code st cid))
           ((> (string-length t) 6)
            (login-exchange-code! ls t (ls-state ls)))
           (else
            (cons 'error "Expected callback URL, authorization code, or API key."))))))))

;;; ---------------------------------------------------------------------------
;;; Model catalog representation, built-in defaults, cache & async refresh
;;; ---------------------------------------------------------------------------

;; Model entry: (vector provider id name thinking-levels context-window thinking-mode default-level
;;                      catalog-levels catalog-default images)
;; thinking-mode: 'default | 'effort | 'budget | 'none
;; images: #t or #f as the catalog says, 'unknown when it does not say. Every claude-code
;; model reads images.
;;
;; A thinking level is the word the provider's API defines, sent as it is. Two words are
;; collar's own: "off" (the way that API turns thinking off) and "default" (the field is
;; left out and the provider decides). A level that is a number is a budget in tokens.
;; `levels` and `default` are what a catalog said; settings may replace them.
(define (make-model-entry prov id #!optional (name #f) (levels #f) (ctx #f) (thinking-mode 'default) (default #f)
                          (images 'unknown))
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
            thinking-mode df levels default
            (if (equal? prov "claude-code") #t images))))

(define (me-provider m)      (vector-ref m 0))
(define (me-id m)            (vector-ref m 1))
(define (me-name m)          (vector-ref m 2))
(define (me-levels m)        (vector-ref m 3))
(define (me-ctx m)           (vector-ref m 4))
(define (me-thinking-mode m) (vector-ref m 5))
(define (me-default-level m) (vector-ref m 6))
(define (me-images m)        (vector-ref m 9))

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
    ;; Google lists a thinking flag, not the levels accepted by each model.
    ((string=? prov "gemini")
     (if (equal? id "gemini-3.5-flash-lite") '("minimal" "low" "medium" "high") '()))
    ((string=? prov "grok")
     (cond ((member id '("grok-4.7" "grok-4.6")) '("low" "medium" "high" "xhigh"))
           ((string=? id "grok-4.5") '("low" "medium" "high"))
           ((string=? id "grok-4.3") '("off" "low" "medium"))
           ((string=? id "grok-5-beta") '("low" "medium" "high" "max"))
           (else '())))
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
      ((member m '("grok-4.7" "grok-4.6" "grok-4.5")) 500000)
      ((equal? m "grok-4.3") 1000000)
      ((equal? m "grok-5-beta") 576000)
      ((str-contains? m "gemini")  1000000)
      ((str-contains? m "gpt-5")   400000)
      ((str-contains? m "gpt-6")   400000)
      (else 200000))))

;; The window as the provider's catalog has it, else the public price list, else #f: a size
;; that collar only guessed from the name is nothing for the model to plan by.
(define (me-known-ctx m)
  (let ((ctx (me-ctx m)) (id (me-id m)) (prov (me-provider m)))
    (cond
      ((not (= ctx (model-default-ctx-window id))) ctx)
      ;; Claude Code opens the long window of an older model only for its "[1m]" name
      ((equal? prov "claude-code")
       (if (and (claude-5-model? id) (not (claude-1m-disabled?))) (price-context id) ctx))
      ((and (equal? prov "grok") (pair? (provider-thinking-levels prov id))) ctx)
      ((member prov '("anthropic" "openai" "openai-responses" "openrouter")) (price-context id))
      (else #f))))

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
    ((string=? prov "grok") (list (make-model-entry prov *grok-default-model*)))
    ((string=? prov "codex")
     ;; the catalog of the signed-in account is the list; this is its stand-in until then
     (list (make-model-entry "codex" "gpt-6.3-astra" "gpt-6.3-astra")))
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
    ((string=? prov "gemini")
     (list (make-model-entry "gemini" *gemini-default-model* "Gemini 3.5 Flash Lite")))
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
                       (list-ref row 5)))
              (im (if (and (>= (length row) 7) (memq (list-ref row 6) '(#t #f unknown)))
                      (list-ref row 6)
                      'unknown)))
         (make-model-entry prov id nm lv cx tm df im))))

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

(define (claude-default-cached-model)
  (let ((c-entry (assoc "claude-code" (models-cache-load))))
    (and c-entry (list? (cdr c-entry)) (pair? (cdr c-entry))
         (list? (cadr c-entry)) (pair? (cadr c-entry)) (string? (caadr c-entry))
         (caadr c-entry))))

(define (models-cache-save! prov entries)
  (let* ((cur (models-cache-load))
         (serialized (map (lambda (m)
                            (list (me-id m) (me-name m) (me-ctx m)
                                  (vector-ref m 7) (me-thinking-mode m) (vector-ref m 8) (me-images m)))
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
                                  (and (cfg-secret-or-env cfg "GEMINI_API_KEY") "gemini")
                                  (and (cfg-secret-or-env cfg "OPENAI_API_KEY") "openai")
                                  (and (find-in-path "claude") "claude-code"))))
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
  (kind        cj-kind)
  (pid         cj-pid)
  (fd          cj-fd          cj-fd-set!)
  (cfg-path    cj-cfg-path)
  (chunks      cj-chunks      cj-chunks-set!)
  (deadline-ms cj-deadline-ms)
  (done?       cj-done?       cj-done?-set!))

;; Once a job is done its process has been reaped, and its number may be another's.
(define (catalog-job-abort! cj)
  (when (and cj (not (cj-done? cj)))
    (when (>= (cj-fd cj) 0)
      (fd-close! (cj-fd cj))
      (cj-fd-set! cj -1))
    (when (> (cj-pid cj) 0)
      (proc-kill-group! (cj-pid cj) SIGTERM)
      (proc-reap! (cj-pid cj)))
    (when (and (cj-cfg-path cj) (file-exists? (cj-cfg-path cj)))
      (handle-exceptions _ #f (delete-file (cj-cfg-path cj))))
    (cj-done?-set! cj #t)))

(define (catalog-spawn-curl prov kind url headers #!optional body)
  (let* ((dir (collar-state-dir))
         (tag (string-append "cat-" prov "-" (number->string (sys-getpid)) "-" (number->string (now-ms))))
         (cfg-path (make-pathname dir (string-append tag ".cfg")))
         (curl-bin (or (get-environment-variable "COLLAR_CURL") (sys-default-curl)))
         (hdr-lines (string-concat
                     (map (lambda (kv)
                            (string-append "header = \""
                                           (auth-curl-esc (car kv)) ": "
                                           (auth-curl-esc (cdr kv)) "\"\n"))
                          headers)))
         (cfg-text (string-append "url = \"" (auth-curl-esc url) "\"\n" hdr-lines
                      (if body
                          (string-append "data = \"" (auth-curl-esc body) "\"\n"
                                         "max-filesize = 65536\n"
                                         "write-out = \"\\n__COLLAR_STATUS__:%{http_code}\\n\"\n")
                          ""))))
    (mkdir-p-mode! dir #o700)
    (write-file-atomic! cfg-path cfg-text #o600)
    (let ((proc (proc-spawn (list curl-bin "-q" "-sS" "--connect-timeout" "8" "--max-time" "12" "-K" cfg-path)
                            '() #f #f)))
      (if (not proc)
          (begin (when (file-exists? cfg-path) (delete-file cfg-path)) #f)
          (make-catalog-job prov kind (vector-ref proc 0) (vector-ref proc 1)
                            cfg-path '() (+ (now-ms) 13000) #f)))))

(define (catalog-spawn-claude-code)
  (let ((cbin (find-in-path "claude")))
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
                (key (cfg-resolve-custom-key cfg pname pcfg))
                (keyed? (> (string-length key) 0)))
           (hash-table-set! seen pname #t)
           ;; a server without a key, such as a local one, is asked without one
           (when (and (wanted? pname) (string? burl) (> (string-length burl) 0))
             (let ((base (if (str-suffix? "/" burl) (substring burl 0 (- (string-length burl) 1)) burl)))
               (if (string=? api "anthropic")
                   (add-job! pname (catalog-spawn-curl pname 'anthropic (string-append base "/v1/models")
                                                       (append (if keyed? `(("x-api-key" . ,key)) '())
                                                               '(("anthropic-version" . "2023-06-01")))))
                   (add-job! pname (catalog-spawn-curl pname 'openai (string-append base "/models")
                                                       (append (if keyed? `(("Authorization" . ,(string-append "Bearer " key))) '())
                                                               '(("Accept" . "application/json")))))))))))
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
    (for-each
     (lambda (prov kind url)
       (unless (or (hash-table-ref/default seen prov #f) (not (wanted? prov)))
         (let ((acc (auth-resolve-oauth! prov)))
           (when acc
             (add-job! prov (catalog-spawn-curl prov kind url
                              `(("Authorization" . ,(string-append "Bearer " acc))
                                ("Accept" . "application/json"))))))))
     '("codex" "grok") '(codex grok)
     (list (string-append *codex-base-url* "/models")
           (string-append *grok-base-url* "/language-models")))
    ;; Claude Code (auth.sexp or claude CLI on PATH)
    (unless (or (hash-table-ref/default seen "claude-code" #f) (not (wanted? "claude-code")))
      (when (or (auth-get "claude-code") (find-in-path "claude"))
        (add-job! "claude-code" (catalog-spawn-claude-code))))
    ;; Anthropic env key
    (unless (or (hash-table-ref/default seen "anthropic" #f) (not (wanted? "anthropic")))
      (let ((ak (cfg-secret-or-env cfg "ANTHROPIC_API_KEY")))
        (when (and ak (> (string-length ak) 0))
          (add-job! "anthropic" (catalog-spawn-curl "anthropic" 'anthropic "https://api.anthropic.com/v1/models"
                                        `(("x-api-key" . ,ak) ("anthropic-version" . "2023-06-01")))))))
    (unless (or (hash-table-ref/default seen "gemini" #f) (not (wanted? "gemini")))
      (let ((key (cfg-secret-or-env cfg "GEMINI_API_KEY")))
        (when (and key (positive? (string-length key)))
          (add-job! "gemini" (catalog-spawn-curl "gemini" 'gemini
                                "https://generativelanguage.googleapis.com/v1beta/models?pageSize=1000"
                                `(("x-goog-api-key" . ,key)))))))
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
;; Whether a catalog row says the model reads images: #t, #f, or 'unknown. Anthropic
;; says it in "capabilities", OpenRouter in "architecture", codex in the row; OpenAI's
;; /v1/models and the servers that copy it do not say.
(define (catalog-row-images row)
  (let* ((cap (json-alist-ref row "capabilities" #f))
         (img (and (json-object? cap) (json-alist-ref cap "image_input" #f)))
         (arch (json-alist-ref row "architecture" #f))
         (mods (or (and (json-object? arch) (json-alist-ref arch "input_modalities" #f))
                   (json-alist-ref row "input_modalities" #f))))
    (cond
      ((json-object? img) (eq? (json-alist-ref img "supported" #f) #t))
      ((vector? mods) (if (member "image" (vector->list mods)) #t #f))
      (else 'unknown))))

(define (catalog-row-thinking kind row)
  (let* ((off (lambda (l) (if (equal? l "none") "off" l)))
         (th
          (case kind
            ((grok)
             (let* ((cap (json-alist-ref row "capabilities"))
                    (ls (json-alist-ref cap "reasoning_effort")))
               (and (vector? ls)
                    (cons (vector->list ls) (json-alist-ref cap "default_reasoning_effort")))))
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
                         (let* ((g? (eq? kind 'gemini))
                                (name (json-alist-ref row "name"))
                                (methods (json-alist-ref row "supportedGenerationMethods"))
                                (id (if g?
                                        (and (string? name) (str-prefix? "models/gemini-" name)
                                             (vector? methods) (member "generateContent" (vector->list methods))
                                             (substring name 7))
                                        (or (json-alist-ref row "id" #f)
                                            (json-alist-ref row "slug" #f))))
                                (nm (or (if g? (json-alist-ref row "displayName") name)
                                        (json-alist-ref row "display_name" #f)
                                        id))
                                (ctx (or (and g? (json-alist-ref row "inputTokenLimit"))
                                         (json-alist-ref row "context_length" #f)
                                         (json-alist-ref row "context_window" #f)
                                         (json-alist-ref row "max_input_tokens" #f)     ; Anthropic
                                         (json-alist-ref row "max_model_len" #f))))     ; vLLM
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
                                                    'default (and th (cdr th)) (catalog-row-images row)))))))
                  (vector->list arr)))))))))

;; Pump one background job. Returns #f while it runs, then everything it printed
;; ("" if it was aborted or ran out of time).
(define (cj-pump-output! cj)
  (if (cj-done? cj)
      ""
      (begin
        (when (>= (now-ms) (cj-deadline-ms cj))
          (catalog-job-abort! cj))
        (if (cj-done? cj)
            ""
            (let loop ()
              (let ((c (fd-read-nb (cj-fd cj) 16384)))
                (cond
                  ((not c)
                   (fd-close! (cj-fd cj))
                   (cj-fd-set! cj -1)
                   (proc-reap! (cj-pid cj))
                   (when (and (cj-cfg-path cj) (file-exists? (cj-cfg-path cj)))
                     (handle-exceptions _ #f (delete-file (cj-cfg-path cj))))
                   (cj-done?-set! cj #t)
                   (string-concat-rev (cj-chunks cj)))
                  ((string=? c "") #f)
                  ((>= (length (cj-chunks cj)) 4096)          ; 64 MB at most
                   (catalog-job-abort! cj)
                   "")
                  (else
                   (cj-chunks-set! cj (cons c (cj-chunks cj)))
                   (loop)))))))))

;; Pump one catalog job. Returns #f while still running, or list of discovered model-entries when done.
(define (catalog-job-pump! cj)
  (let ((raw (cj-pump-output! cj)))
    (and raw
         (let ((parsed (if (string=? raw "")
                           '()
                           (catalog-parse-output (cj-provider cj) (cj-kind cj) raw))))
           (when (pair? parsed)
             (models-cache-save! (cj-provider cj) parsed))
           parsed))))
