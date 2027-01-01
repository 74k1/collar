;;;; Grok subscription: OAuth device authorization (RFC 8628).

(define *grok-client* "client_id=b1a00492-073a-47ea-816f-4c329264a828")
(define *grok-token-url* "https://auth.x.ai/oauth2/token")
(define *grok-verify-url* "https://accounts.x.ai/oauth2/device")
(define *grok-form* '(("Content-Type" . "application/x-www-form-urlencoded")))

(define (grok-token? s)
  (and (string? s) (<= 1 (string-length s) 16384)
       (let loop ((i 0))
         (or (= i (string-length s))
             (and (<= 33 (char->integer (string-ref s i)) 126) (loop (+ i 1)))))))

(define (grok-record prev obj)
  (let ((exp (json-alist-ref obj "expires_in" 3600)))
    (and (grok-token? (json-alist-ref obj "access_token"))
         (grok-token? (json-alist-ref obj "refresh_token" (and prev (sexp-ref prev 'refresh #f))))
         (integer? exp) (<= 60 exp 31536000)
         (cons '(type . "oauth") (oauth-tokens prev obj)))))

(define (grok-refresh-locked! cred)
  (let ((rt (sexp-ref cred 'refresh #f)))
    (and (grok-token? rt)
         (let* ((res (auth-curl-sync "POST" *grok-token-url* *grok-form*
                       (string-append *grok-client* "&grant_type=refresh_token&refresh_token=" (url-encode rt))))
                (obj (json-parse-safe (cdr res)))
                (next (and (= (car res) 200) (grok-record cred obj))))
           (cond (next (auth-save! "grok" next) next)
                 ((and (= (car res) 400) (equal? (json-alist-ref obj "error") "invalid_grant"))
                  (auth-delete! "grok") #f)
                 (else cred))))))

(define (grok-logout!)
  (let* ((rt (sexp-ref (or (auth-get "grok") '()) 'refresh #f))
         (ok (or (not (grok-token? rt))
                 (handle-exceptions _ #f
                   (= 200 (car (auth-curl-sync "POST" "https://auth.x.ai/oauth2/revoke" *grok-form*
                                 (string-append *grok-client* "&token_type_hint=refresh_token&token="
                                                (url-encode rt)) 8)))))))
    (auth-delete! "grok")
    (and (not ok) "Logged out of grok locally. xAI did not confirm revocation.")))

(define-record-type grok-login
  (make-grok-login job code user interval next deadline)
  grok-login?
  (job gl-job gl-job-set!)
  (code gl-code gl-code-set!)
  (user gl-user gl-user-set!)
  (interval gl-interval gl-interval-set!)
  (next gl-next gl-next-set!)
  (deadline gl-deadline gl-deadline-set!))

(define (grok-start!)
  (let ((job (catalog-spawn-curl "grok-login" 'device "https://auth.x.ai/oauth2/device/code" *grok-form*
               (string-append *grok-client* "&scope=openid+offline_access+grok-cli%3Aaccess+api%3Aaccess&referrer=collar"))))
    (unless job (error "Cannot start curl for Grok sign-in"))
    (make-grok-login job #f #f 0 0 (+ (now-ms) 15000))))

(define (grok-device! ls obj now)
  (let ((code (json-alist-ref obj "device_code"))
        (user (json-alist-ref obj "user_code"))
        (interval (json-alist-ref obj "interval" 5))
        (ttl (json-alist-ref obj "expires_in")))
    (and (equal? (json-alist-ref obj "verification_uri") *grok-verify-url*)
         (grok-token? code) (grok-token? user) (<= (string-length user) 32)
         (integer? ttl) (<= 1 ttl 3600) (integer? interval) (<= 1 interval ttl)
         (begin
           (gl-code-set! ls code)
           (gl-user-set! ls user)
           (gl-interval-set! ls (* interval 1000))
           (gl-deadline-set! ls (+ now (* ttl 1000)))
           #t))))

;; A pending response schedules the next request from completion, not dispatch.
(define (grok-response! ls res now)
  (let* ((status (car res))
         (obj (json-parse-safe (cdr res)))
         (err (json-alist-ref obj "error"))
         (tokens (and (gl-code ls) (= status 200) (grok-record #f obj))))
    (cond
      (tokens (auth-save! "grok" tokens) '(ok . "Logged in to grok."))
      ((not (gl-code ls))
       (if (and (= status 200) (grok-device! ls obj now))
           (cons 'open *grok-verify-url*)
           '(error . "Cannot get a Grok device code. Run /login grok again.")))
      ((and (memv status '(400 429)) (member err '("authorization_pending" "slow_down")))
       (when (equal? err "slow_down") (gl-interval-set! ls (+ 5000 (gl-interval ls))))
       #f)
      ((or (= status 0) (<= 500 status 599))
       (gl-interval-set! ls (* 2 (gl-interval ls))) #f)
      ((equal? err "access_denied") '(error . "Grok sign-in denied."))
      ((equal? err "expired_token") '(error . "Grok device code expired. Run /login grok again."))
      (else '(error . "Grok sign-in failed. Run /login grok again.")))))

(define (grok-poll! ls now)
  (cond
    ((>= now (gl-deadline ls))
     (login-abort! ls)
     '(error . "Grok sign-in timed out. Run /login grok again."))
    ((gl-job ls)
     (let ((raw (cj-pump-output! (gl-job ls))))
       (and raw
            (let ((res (grok-response! ls (auth-curl-result raw) now)))
              (gl-job-set! ls #f)
              (gl-next-set! ls (+ now (gl-interval ls)))
              res))))
    ((< now (gl-next ls)) #f)
    (else
     (gl-job-set! ls (catalog-spawn-curl "grok-login" 'token *grok-token-url* *grok-form*
                       (string-append *grok-client* "&grant_type=urn:ietf:params:oauth:grant-type:device_code"
                                      "&device_code=" (url-encode (gl-code ls)))))
     (and (not (gl-job ls)) '(error . "Cannot start curl for Grok sign-in.")))))
