;;;; run-tests.scm — Comprehensive unit & mock-API integration tests for collar.

(include "collar.scm")

(import (chicken base)
        (chicken file)
        (only (chicken file posix) create-symbolic-link)
        (chicken format)
        (chicken pathname)
        (chicken port)
        (chicken process)
        (chicken process-context)
        (chicken string))


;; Nothing below reads or writes your own settings, state or data, nor reads what a
;; collar these tests run under exports into its shell.
(define *test-tmp*
  (let* ((root (or (get-environment-variable "TMPDIR") "/tmp"))
         (tmp (make-pathname root (string-append "collar-test-" (number->string (sys-getpid))))))
    (for-each (lambda (p) (when (str-prefix? "COLLAR_" (car p)) (unset-environment-variable! (car p))))
              (get-environment-variables))
    (mkdir-p-mode! tmp #o700)
    (set-environment-variable! "XDG_CONFIG_HOME" (make-pathname tmp "xdg-config"))
    (set-environment-variable! "XDG_STATE_HOME" (make-pathname tmp "xdg-state"))
    ;; A fresh list without a model: nothing here asks for the real one
    (mkdir-p-mode! (collar-state-dir) #o700)
    (write-file-atomic! (prices-path) "(collar-prices-v1)" #o600)
    (set! *prices-asked* (now-epoch))
    tmp))

(define long-command (string-append "printf %s '" (make-string 400000 #\x) "' | wc -c; exit 3"))

;; The rows of a command as the transcript draws them, after the blank row before a part.
(define (tool-rows item mode)
  (receive (rows handles) (tool-item-rows item mode 60 0)
    (cons "" rows)))

(define *tests-passed* 0)
(define *tests-failed* 0)

(define (check-true name expr)
  (if expr
      (set! *tests-passed* (+ *tests-passed* 1))
      (begin
        (set! *tests-failed* (+ *tests-failed* 1))
        (fprintf (current-error-port) "FAIL: ~A\n" name))))

(define (check-equal name actual expected)
  (if (equal? actual expected)
      (set! *tests-passed* (+ *tests-passed* 1))
      (begin
        (set! *tests-failed* (+ *tests-failed* 1))
        (fprintf (current-error-port) "FAIL: ~A\n  expected: ~S\n  actual:   ~S\n"
                 name expected actual))))

(check-equal "voice vocabulary strips score syntax and duplicates"
             (voice-hints "" "collar foo:10" '() '("src/collar.scm" "test-file")) "collar/src/scm/test/file")
(check-equal "send phrase stays together and agent names precede files"
             (voice-hints "send tweet" "draft" (voice-terms "`Parakeet` ```ignore``` `run cmd` `voice.scm`") '("src"))
             "send tweet/draft/Parakeet/voice/scm/src")
(check-equal "send phrase cannot inject hotword syntax"
             (voice-hints "send/foo:10" "" '() '()) "")
(check-equal "voice input uses node name, not serial or sink"
             (voice-devices "[{\"info\":{\"props\":{\"node.name\":\"usb\",\"node.description\":\"Mic\",\"media.class\":\"Audio/Source\"}}},{\"info\":{\"props\":{\"node.name\":\"sink\",\"media.class\":\"Audio/Sink\"}}}]")
             '(#("usb" "Mic" "usb" #f)))
(do ((i 0 (+ i 1))) ((= i 10))
  (let ((last *voice-last*) (bag (map (lambda (_) (voice-pick "shuffle")) (voice-styles))))
    (check-true "voice shuffle does not repeat across bags" (not (equal? last (car bag))))
    (check-true "voice shuffle visits each style" (not (any (lambda (s) (not (member s bag))) (voice-styles))))))
(for-each
  (lambda (s)
    (for-each
      (lambda (width)
        (for-each
          (lambda (text)
            (let ((rows (voice-field s width 1200 1000 65 20 text #f)))
              (check-equal "voice field height" (length rows) 4)
              (check-true "voice field clips by cell" (not (any (lambda (r) (> (visible-width r) width)) rows)))))
          '("" "a long line with wide characters 中日")))
      '(3 10 80)))
  (voice-styles))
(check-true "new voice animations are registered"
            (not (any (lambda (s) (not (member s (voice-styles))))
                      '("terrain" "prism" "aurora" "tide" "rain"))))
(let ((prism-lit (lambda (start lvl-fn)
                   (let loop ((k 0) (rows '()))
                     (if (= k 60)
                         (let ((top (strip-terminal-sequences (list-ref rows 2))))
                           (length (filter (lambda (c) (not (char=? c #\space))) (string->list top))))
                         (loop (+ k 1)
                               (voice-field "prism" 60 (+ start (* k 40)) start (lvl-fn k) 30 "" #f)))))))
  (check-true "quiet microphone speech lifts into upper animation rows"
              (> (prism-lit 2000 (lambda (k) (if (< k 6) 2 18))) 4))
  (check-equal "steady room noise stays quiet on the animation floor"
               (prism-lit 5000 (lambda (k) 10)) 0))

;;; ---------------------------------------------------------------------------
;;; 1. JSON & UTF-8 / ANSI / Base64
;;; ---------------------------------------------------------------------------

(let* ((obj `(("str" . "hello\n\"world\"\\ok")
              ("num" . 42)
              ("flt" . 3.25)
              ("t" . #t)
              ("f" . #f)
              ("n" . null)
              ("arr" . #(1 "two" (("nested" . #t))))))
       (enc (json->string obj))
       (dec (json-parse enc))
       (pdec (json-parse (json->pretty-string obj))))
  (check-equal "json compact round-trip" dec obj)
  (check-equal "json pretty round-trip" pdec obj))

(check-equal "json unicode surrogate pair"
             (json-parse "\"\\uD83D\\uDE00\"") "😀")
(check-equal "json lone surrogate maps to U+FFFD"
             (json-parse "\"\\uD800\"") "\xef\xbf\xbd")
(check-equal "json->string preserves valid multi-byte UTF-8 verbatim"
             (json->string "café 太陽 😀") "\"café 太陽 😀\"")
(check-equal "json->string replaces invalid UTF-8 bytes (telnet IAC, overlong, surrogate, truncated) with U+FFFD"
             (list (json->string "hi\xff\xfb\x01ok")
                   (json->string "\xc0\xaf")
                   (json->string "\xed\xa0\x80")
                   (json->string "cut\xe2\x80")
                   (json->string "\xf4\x90\x80\x80"))
             (list "\"hi\xef\xbf\xbd\xef\xbf\xbd\\u0001ok\""
                   "\"\xef\xbf\xbd\xef\xbf\xbd\""
                   "\"\xef\xbf\xbd\xef\xbf\xbd\xef\xbf\xbd\""
                   "\"cut\xef\xbf\xbd\xef\xbf\xbd\""
                   "\"\xef\xbf\xbd\xef\xbf\xbd\xef\xbf\xbd\xef\xbf\xbd\""))
(check-equal "json malformed rejected"
             (json-parse-safe "{bad json") #f)
(check-equal "json trailing garbage rejected"
             (json-parse-safe "{} extra") #f)

(check-equal "line breaks keep empty lines and strip only CR before LF"
             (str-split-lines "\n\r\n太\r陽\r\r\n") '("" "" "太\r陽\r" ""))
(check-equal "empty input has one line" (str-split-lines "") '(""))

(check-equal "visible-width ASCII + ANSI"
             (visible-width "\x1b[38;2;114;133;254mhello\x1b[39m") 5)
(check-equal "visible-width CJK double-width"
             (visible-width "太陽") 4)
(check-equal "visible-width Braille"
             (visible-width "⠋⠙⠹⠸") 4)
(check-equal "slice-by-column preserves active color"
             (strip-terminal-sequences (slice-by-column "\x1b[32mabcdef\x1b[39m" 2 3 #t)) "cde")
(check-equal "a slice keeps a trailing combining mark with its base"
             (slice-by-column "cafe\xcc\x81!" 0 4) "cafe\xcc\x81")
(check-equal "the next slice starts after the combining mark"
             (slice-by-column "cafe\xcc\x81!" 4 1) "!")
(check-equal "base64-encode RFC 4648"
             (base64-encode "hello world") "aGVsbG8gd29ybGQ=")
(check-equal "base64url round-trip"
             (base64url-decode (base64url-encode "hello+world/test==\x00\xff"))
             "hello+world/test==\x00\xff")
(check-equal "FIPS 180-4 SHA-256 empty string"
             (sha256-hex "")
             "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855")
(check-equal "FIPS 180-4 SHA-256 abc"
             (sha256-hex "abc")
             "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad")
(check-equal "url-encode / url-decode round-trip"
             (url-decode (url-encode "http://localhost:1455/auth/callback?a=1&b=hello world"))
             "http://localhost:1455/auth/callback?a=1&b=hello world")
(check-equal "parse-query-string extracts code and state"
             (parse-query-string "code=abc%2B123&state=deadbeef")
             '(("code" . "abc+123") ("state" . "deadbeef")))
(let* ((hdr (base64url-encode "{\"alg\":\"RS256\"}"))
       (tok (lambda (claims) (string-append hdr "." (base64url-encode (json->string claims)) ".sig")))
       (good `(("iss" . "https://auth.openai.com") ("aud" . "oaiapp_1") ("sub" . "user-1")
               ("nonce" . "n1") ("exp" . ,(+ (now-epoch) 600)) ("email" . "a@example.com"))))
  (check-equal "a codex ID token for this client and attempt gives its claims"
               (json-alist-ref (codex-id-token-claims (tok good) "oaiapp_1" "n1") "sub" #f) "user-1")
  (check-true "one for another client, attempt or issuer, or past its time, is refused"
              (not (or (codex-id-token-claims (tok good) "oaiapp_2" "n1")
                       (codex-id-token-claims (tok good) "oaiapp_1" "n2")
                       (codex-id-token-claims (tok (cons '("iss" . "https://evil.example") good)) "oaiapp_1" "n1")
                       (codex-id-token-claims (tok (cons `("exp" . ,(- (now-epoch) 1)) good)) "oaiapp_1" "n1")
                       (codex-id-token-claims "not-a-token" "oaiapp_1" "n1")))))
(check-true "a codex host id is a version 4 UUID URN"
            (let ((h (codex-new-host-id)))
              (and (= (string-length h) 45) (str-prefix? "urn:uuid:" h)
                   (char=? (string-ref h 23) #\4)
                   (memv (string-ref h 28) '(#\8 #\9 #\a #\b)) #t)))

;;; ---------------------------------------------------------------------------
;;; 2. Spinners & Thinking Labels (all 109 spinners + SFW/NSFW pools)
;;; ---------------------------------------------------------------------------

(check-equal "spinner count matches pi-agent catalog" (spinner-count) 109)
(check-true "pendulum spinner exists" (integer? (spinner-find-index "pendulum")))
(check-true "progressBar spinner exists" (integer? (spinner-find-index "progressBar")))
(check-true "cylonPhosphor spinner exists" (integer? (spinner-find-index "cylonPhosphor")))
(check-true "dolphinLeap spinner exists" (integer? (spinner-find-index "dolphinLeap")))
(check-true "all spinners valid"
            (let loop ((i 0))
              (or (= i (spinner-count))
                  (and (string? (spinner-name-at i))
                       (> (spinner-frame-count-at i) 0)
                       (> (spinner-interval-at i) 0)
                       (>= (car (spinner-load-paced i)) *min-spinner-interval-ms*)
                       (loop (+ i 1))))))
(let* ((i (spinner-find-index "pendulum"))
       (paced (spinner-load-paced i)))
  (check-equal "pendulum swings once in 3s: every other frame, each for 50ms"
               (list (car paced) (vector-length (cdr paced))) '(50 60))
  (check-true "the picker's live frame keeps the pace of the spinner itself"
              (let loop ((k 0))
                (or (= k 130)
                    (and (equal? (spinner-frame-at-ms i (+ (* k 50) 7)) (vector-ref (cdr paced) (modulo k 60)))
                         (loop (+ k 1)))))))

;; The counts come from the tables, so labels can be added or removed without changing these.
(check-true "both label tables have labels" (and (> (sfw-label-count) 0) (> (nsfw-label-count) 0)))
(check-equal "total labels with nsfw=#t" (thinking-label-total #t) (+ (sfw-label-count) (nsfw-label-count)))
(check-equal "total labels with nsfw=#f" (thinking-label-total #f) (sfw-label-count))
(let ((sfw-all (thinking-all-labels #f))
      (both-all (thinking-all-labels #t))
      (one-in (lambda (n) (string-append "This label was 1 in " (number->string n) "..."))))
  (check-true "{total} interpolated for SFW"
              (any (lambda (s) (string=? s (one-in (sfw-label-count)))) sfw-all))
  (check-true "{total} interpolated for SFW+NSFW"
              (any (lambda (s) (string=? s (one-in (+ (sfw-label-count) (nsfw-label-count))))) both-all)))

;;; ---------------------------------------------------------------------------
;;; 3. Markdown & Clean-Copy (ported from ../pi-agent/tests/tui/clean-copy*.mjs)
;;; ---------------------------------------------------------------------------

;; hardWrap keeps every char and carries active color
(let ((rows (cc-hard-wrap "\x1b[32mabc def\x1b[39m" 4)))
  (check-equal "cc-hard-wrap text split" (map strip-terminal-sequences rows) '("abc " "def"))
  (check-true "cc-hard-wrap carries green into continuation" (str-prefix? "\x1b[32m" (cadr rows))))

(define (copy-all md width #!optional (padding-x 1) (prefix ""))
  (let* ((ls (map (lambda (l) (string-append prefix l)) (render-markdown md width padding-x)))
         (vec (list->vector ls))
         (n (vector-length vec))
         (txt (extract-clean-selection vec (sel-pt 0 0 #f) (sel-pt (- n 1) (visible-width (vector-ref vec (- n 1))) #t))))
    (cons ls txt)))

(define *para*
  "This is a long paragraph of normal assistant text that wraps across several rows, so copying it must give back one line.")

(let ((res (copy-all *para* 40)))
  (check-true "prose wrapped into >= 3 rows" (>= (length (car res)) 3))
  (check-equal "wrapped paragraph copies as one line" (cdr res) *para*))

(check-equal "only a break between words restores a space"
             (cc-wrap-prose " abcd ef" 3)
             (list "" (string-append CC-WORD "abc") (string-append CC-WORD "d")
                   (string-append CC-WRAP "ef")))

(let ((src (string-append *para* "\n\nSecond paragraph that is long enough to wrap at forty columns too.\nA soft break.")))
  (check-equal "paragraphs and line breaks stay separate" (cdr (copy-all src 40)) src))

(let ((res (copy-all "- first item that is long enough to wrap around the edge of a narrow terminal\n- second" 30)))
  (check-equal "wrapped list item copies without hanging indent"
               (cdr res)
               "- first item that is long enough to wrap around the edge of a narrow terminal\n- second"))

(let ((item "  12. See http://example.com/page for details."))
  (check-equal "a numbered item keeps its indentation but not the display margin"
               (cdr (copy-all item 24 3)) item))

(let ((res (copy-all "> a quoted line that is long enough to wrap in a narrow terminal" 30)))
  (check-equal "wrapped quote copies without ┃ rail"
               (cdr res)
               "a quoted line that is long enough to wrap in a narrow terminal")
  (check-true "quote border uses heavy ┃ rail"
              (str-contains? (strip-terminal-sequences (caar res)) "┃")))

(check-equal "user rail around Markdown (padding-x=0) does not copy"
             (cdr (copy-all "hello there, a user message that wraps around" 24 0 " ┃ "))
             "hello there, a user message that wraps around")

(let* ((url (string-append "https://example.com/" (make-string 60 #\a) "/end"))
       (src (string-append "see " url " for details, and also this text after it"))
       (res (copy-all src 40)))
  (check-true "long URL wrapped across rows" (>= (length (car res)) 3))
  (check-equal "mid-word broken URL rejoins cleanly" (cdr res) src))

(let ((paint (code-styler "Python")))
  (check-equal "fence plain keywords, strings, numbers and comments"
    (paint "return '#42' + 7 # ...")
    (string-append (theme-fg 'text "return ")
                   (theme-fg 'literal "'#42'") (theme-fg 'text " + ")
                   (theme-fg 'literal "7") (theme-fg 'text " ") (theme-fg 'comment "# ...")))
  (let ((name *palette-name*) (row (string-append (theme-fg 'accent "a") "b")))
    (check-equal "a shaded row keeps its text" (strip-terminal-sequences (shade-row row 0.5)) "ab")
    (check-true "and fades its own colours and the plain text"
                (and (str-contains? (shade-row row 0.5) (rgb-fg-code (mix-rgb (palette-rgb 'accent) (palette-rgb 'bg) 0.5)))
                     (str-contains? (shade-row row 0.5) (rgb-fg-code (mix-rgb (palette-rgb 'text) (palette-rgb 'bg) 0.5)))))
    (let ((was *theme-bg?*))
      (set! *theme-bg?* #t)
      (check-equal "the background keeps its colour"
                   (shade-row (theme-bg 'sel-bg "") 0) (string-append (theme-code 'text #f) (theme-bg 'sel-bg "") "\x1b[0m"))
      (set! *theme-bg?* was))
    (check-equal "an image row is not shaded" (shade-row (image-row-start 7) 0.5) (image-row-start 7))
    (set-palette! "terminal")
    (check-equal "the terminal palette fades with faint" (shade-row "b" 0.5) "\x1b[2mb\x1b[0m")
    (set-palette! name))
  (check-equal "no keyword inside an identifier" (paint "return_42") (theme-fg 'text "return_42")))
(let ((paint (code-styler "c")))
  (check-equal "open block comment" (paint "/* if") (theme-fg 'comment "/* if"))
  (check-equal "end block comment" (paint "*/while")
    (string-append (theme-fg 'comment "*/") (theme-fg 'text "while"))))
(check-equal "unknown fence stays plain" ((code-styler "txt") "if 42") (theme-fg 'text "if 42"))
(let ((paint (code-styler "rust")))
  (check-equal "mutable binding, write, read and literal"
    (paint "let mut n = 0; n += n")
    (string-append (theme-fg 'text "let mut ") (theme-fg 'definition "n") (theme-fg 'text " = ")
                   (theme-fg 'literal "0") (theme-fg 'muted ";") (theme-fg 'text " ")
                   (theme-fg 'change "n") (theme-fg 'text " += n"))))
(let ((paint (code-styler "scheme")))
  (check-true "Scheme parameter" (str-contains? (paint "(define (bump n)") (theme-fg 'definition "n")))
  (check-true "Scheme write" (str-contains? (paint "  (set! n (+ n 1))") (theme-fg 'change "n")))
  (check-true "Scheme read" (str-contains? (paint "  n)") (theme-fg 'text "  n")))
  (check-true "quoted list has no write" (not (str-contains? (paint "'(set! n 0)") (theme-code 'change #f))))
  (check-true "a definition's value is a call, not parameters"
              (str-contains? (paint "(define n (f x))") (theme-fg 'text "f x"))))
(for-each
 (lambda (example)
   (let* ((lang (car example)) (line (cadr example)) (painted ((code-styler lang) line)))
     (check-equal (string-append lang " preserves the source") (strip-terminal-sequences painted) line)
     (check-true (string-append lang " " line)
                 (str-contains? painted (theme-fg (caddr example) (cadddr example))))))
 '(("go" "n := 1" definition "n") ("go" "x.n++" change "n")
   ("haskell" "bump n = n + 1" definition "n") ("rust" "fn f(mut n: i32)" definition "n")
   ("python" "def f(n=1):" definition "n") ("python" "f(n=1)" text "n=")
   ("js" "n === x" text "n === x") ("lua" "local n = 2" definition "n")
   ("nix" "a.b = x;" definition "b") ("c" "int n = 0;" definition "n")
   ("vim" "function! F(n)" definition "F") ("vim" "let l:x = a:n" change "x")
   ("query" "(symbol) @name" definition "@name") ("query" "(#eq? @name)" text "#eq? @name")
   ("wat" "(func $f local.set $x)" change "$x") ("bash" "f() { echo hi; }" definition "f")
   ("typescript" "const f = x => x;" definition "x") ("racket" "(define (f [n 0]) n)" definition "n")
   ("fennel" "(set n (+ n 1))" change "n") ("clj" "(set xs)" text "set xs")
   ("clj" "(let [a 0 b a] b)" definition "b") ("lisp" "(DEFVAR n 0)" definition "n")))
(check-equal "Scheme identifiers and comments" ((code-styler "scm") "set!; ok")
  (string-append (theme-fg 'text "set!") (theme-fg 'comment "; ok")))
(let ((src "const s = \"猫 // α\"; // 1234567890"))
  (check-equal "copy rejoins coloured UTF-8 code" (cdr (copy-all (string-append "```js\n" src "\n```") 16)) src))
(check-equal "a longer fence keeps a shorter one as code" (cdr (copy-all "````\na\n```\nb\n````" 40)) "a\n```\nb")
(check-equal "a closing fence is backticks alone" (cdr (copy-all "```\na\n```js\n```" 40)) "a\n```js")

;; `lines`-framed code block
(let* ((code-src "const demo = { description: \"a deliberately long line with spaces at the breaks\", ok: true };")
       (md (string-append "```ts\n" code-src "\nnext();\n```"))
       (res (copy-all md 32)))
  (check-true "lines code block has top rule with lang"
              (str-contains? (strip-terminal-sequences (caar res)) "─ ts "))
  (check-equal "lines code block skips rules and rejoins wrapped code"
               (cdr res)
               (string-append code-src "\nnext();")))

;;; ---------------------------------------------------------------------------
;;; 4. Box-drawn Tables & Cell-Aware Selection (ported from clean-copy-prose.test.mjs)
;;; ---------------------------------------------------------------------------

(define (mark-highlighted line)
  (let ((len (string-length line)))
    (let loop ((i 0) (active? #f) (open? #f) (acc '()))
      (if (>= i len)
          (apply string-append (reverse (if open? (cons "»" acc) acc)))
          (let ((esc-end (ansi-seq-end line i)))
            (if esc-end
                (let ((seq (substring line i esc-end)))
                  (if (ansi-sgr? seq)
                      (let* ((inner (substring seq 2 (- (string-length seq) 1)))
                             (codes (if (string=? inner "") '(0)
                                        (filter-map string->number (string-split inner ";"))))
                             (next-act (let cloop ((cs codes) (a active?))
                                         (if (null? cs) a
                                             (cond ((= (car cs) 7) (cloop (cdr cs) #t))
                                                   ((or (= (car cs) 27) (= (car cs) 0)) (cloop (cdr cs) #f))
                                                   (else (cloop (cdr cs) a)))))))
                        (loop esc-end next-act open? acc))
                      (loop esc-end active? open? acc)))
                (let* ((acc1 (cond ((and active? (not open?)) (cons "«" acc))
                                   ((and (not active?) open?) (cons "»" acc))
                                   (else acc)))
                       (next-open active?))
                  (loop (+ i 1) active? next-open (cons (string (string-ref line i)) acc1)))))))))

(define (select-detail lines-list anchor focus)
  (let* ((vec (list->vector lines-list))
         (norm (sel-normalize anchor focus))
         (ss (car norm)) (se (cdr norm))
         (painted (apply-selection-to-screen vec vec ss se 0 0 0 0 (- (vector-length vec) 1) 0 200))
         (hl (let loop ((r 0) (acc '()))
               (if (= r (vector-length painted))
                   (reverse acc)
                   (let ((m (str-trim-right (mark-highlighted (vector-ref painted r)))))
                     (loop (+ r 1) (if (str-contains? m "«") (cons (cons r m) acc) acc))))))
         (txt (extract-clean-selection vec ss se)))
    (cons txt hl)))

(define (row-with lines needle)
  (let loop ((ls lines) (i 0))
    (cond ((null? ls) -1)
          ((str-contains? (strip-terminal-sequences (car ls)) needle) i)
          (else (loop (cdr ls) (+ i 1))))))

(define (col-of lines r needle)
  (let ((plain (strip-terminal-sequences (list-ref lines r))))
    (visible-width (substring plain 0 (str-index-of plain needle)))))

;; An answer that grows is drawn from its last mark on, with the rows a full draw gives.
(let ((md (str-join
           '("# Title" "" "A paragraph with **bold** and `code` that is long enough to wrap at this width." ""
             "- one" "- two" "" "```sh" "echo 'open" "still open'" "```" "after" "" "| A | B |" "| --- | --- |"
             "| 1 | 2 |" "| 3 | 4 |" "" "> quoted" "> more" "" "```" "never closed" "" "last")
           "\n")))
  (let loop ((i 1) (mark #f) (kept '()) (bad '()))
    (if (> i (string-length md))
        (check-equal "a growing answer draws the rows of a full draw" bad '())
        (let ((text (substring md 0 i)))
          (receive (rows next) (markdown-rows text 40 2 mark)
            (let* ((before (if mark (vector-ref mark 1) 0))
                   (all (append (take kept before) rows)))
              (loop (+ i 3) next all
                    (if (equal? all (render-markdown text 40 2)) bad (cons i bad)))))))))

(check-equal "rows after the terminal scrolled up" (screen-scrolled (vector "a" "b" "c" "d") 1 3) (vector "b" "c" #f "d"))
(check-equal "and down" (screen-scrolled (vector "a" "b" "c" "d") -1 3) (vector #f "a" "b" "d"))

;; Table alignment & compact rules
(let* ((ls (map (lambda (l) (str-trim-right (strip-terminal-sequences l)))
                (render-markdown "| Left | Right | Mid |\n| :--- | ---: | :---: |\n| a | 1 | x |\n| bb | 22 | yyy |" 60 0))))
  (check-equal "table alignment & compact rules"
               ls
               '("┌──────┬───────┬─────┐"
                 "│ Left │ Right │ Mid │"
                 "├──────┼───────┼─────┤"
                 "│ a    │     1 │  x  │"
                 "│ bb   │    22 │ yyy │"
                 "└──────┴───────┴─────┘")))

(let* ((ls (map strip-terminal-sequences
                (render-markdown "| Name | Note |\n| --- | --- |\n| a | a note long enough to wrap in this narrow table |\n| b | short |" 36 0)))
       (mid-rules (length (filter (lambda (l) (str-prefix? "├" l)) ls))))
  (check-equal "body rules kept when a row wraps" mid-rules 2))

;; Rich table selection scenarios
(let* ((md "| Name | Size |\n| --- | ---: |\n| one | 12 |\n| two | 34 |")
       (lines (append '("before") (render-markdown md 32 0) '("after")))
       (header (row-with lines "Name"))
       (body (row-with lines "12"))
       (last (row-with lines "34")))
  (check-equal "a drag into one cell copies only its selected text"
               (car (select-detail lines (sel-pt 0 0) (sel-pt header (+ (col-of lines header "Name") 1))))
               "before\nNa")
  (check-equal "a drag into two rows includes the header alignment"
               (car (select-detail lines (sel-pt 0 0) (sel-pt body (col-of lines body "one"))))
               "before\n| Name | Size |\n| --- | ---: |\n| one | 12 |")
  (check-equal "a drag out of one cell leaves the following prose on its own line"
               (car (select-detail lines (sel-pt last (col-of lines last "34")) (sel-pt (row-with lines "after") 5)))
               "34\nafter"))
(let* ((md "| left | right |\n| --- | --- |\n| a | b |")
       (lines (render-markdown md 36 0))
       (both (append lines lines)))
  (check-equal "adjacent copies of one table retain both headers"
               (car (select-detail both (sel-pt 0 0) (sel-pt (- (length both) 1) 35 #t)))
               (string-append md "\n" md)))
(for-each
 (lambda (bad)
   (check-equal (string-append "ignore invalid table line index " bad)
                (cc-parse-table-mark (string-append CC-TABLE "id." bad ";\x07")) #f))
 '("" "-1" "1/2" "1.5" "1e9"))

(let* ((tbl "| Name | Size | Note |\n| :--- | ---: | :---: |\n| alpha | 1 | a cell long enough to wrap in a narrow terminal |\n| beta | 22 | pipe \\| inside |")
       (full-res (copy-all (string-append "Before the table.\n\n" tbl "\n\nAfter it.") 50)))
  (check-equal "table copies as Markdown source with surrounding prose"
               (cdr full-res)
               (string-append "Before the table.\n\n"
                              "| Name | Size | Note |\n"
                              "| :--- | ---: | :---: |\n"
                              "| alpha | 1 | a cell long enough to wrap in a narrow terminal |\n"
                              "| beta | 22 | pipe \\| inside |\n\n"
                              "After it.")))

(let* ((md (str-join
            '("| Rank | Model | Params | Score |"
              "| :--- | :--- | :--- | ---: |"
              "| 1 | **Falcon-H1-Tiny-R-0.6B** (TII, Jan 2026) | ~600M | **94.0** |"
              "| 2 | **MobileLLM-R1.5-360M** (Meta, Nov 2025) | 359M | **63.4** |")
            "\n"))
       (lines (render-markdown md 56 1))
       (l1 (row-with lines "Falcon-H1"))
       (l2 (+ l1 1))
       (r2l1 (row-with lines "MobileLLM"))
       (hdr (row-with lines "Model")))
  (check-true "Model cell wrapped onto line 2"
              (str-contains? (strip-terminal-sequences (list-ref lines l2)) "2026"))
  ;; Single-line substring inside cell
  (let ((sub (select-detail lines
                            (sel-pt l1 (col-of lines l1 "Falcon"))
                            (sel-pt l1 (+ (col-of lines l1 "0.6B") 3)))))
    (check-equal "table single-cell substring" (car sub) "Falcon-H1-Tiny-R-0.6B")
    (check-equal "table single-cell substring highlights 1 row" (length (cdr sub)) 1))
  ;; Wrapped cell snaps to cell box with zero neighbor bleed & plain unwrapped text
  (let ((wc (select-detail lines
                           (sel-pt l1 (col-of lines l1 "Falcon"))
                           (sel-pt l2 (+ (col-of lines l2 "2026") 4)))))
    (check-equal "wrapped middle cell copies unwrapped plain text"
                 (car wc) "Falcon-H1-Tiny-R-0.6B (TII, Jan 2026)")
    (check-equal "wrapped middle cell highlights both wrapped rows" (length (cdr wc)) 2)
    (check-true "wrapped middle cell does not bleed into Rank"
                (not (str-contains? (cdar (cdr wc)) "« 1")))
    (check-true "wrapped middle cell does not bleed into Params"
                (not (str-contains? (cdar (cdr wc)) "~600M»"))))
  ;; Vertical single-column drag (body only -> plain lines)
  (let ((vc (select-detail lines
                           (sel-pt l1 (col-of lines l1 "Falcon"))
                           (sel-pt r2l1 (+ (col-of lines l1 "Falcon") 3)))))
    (check-equal "vertical body column drag -> plain lines"
                 (car vc) "Falcon-H1-Tiny-R-0.6B (TII, Jan 2026)\nMobileLLM-R1.5-360M (Meta, Nov 2025)"))
  ;; Vertical single-column drag with header -> 1-col pipe table
  (let ((vh (select-detail lines
                           (sel-pt hdr (col-of lines hdr "Score"))
                           (sel-pt r2l1 (+ (col-of lines hdr "Score") 1)))))
    (check-equal "vertical column drag with header -> 1-col pipe table"
                 (car vh) "| Score |\n| ---: |\n| **94.0** |\n| **63.4** |"))
  ;; Reverse upward multi-row drag across columns including header
  (let ((rev (select-detail lines
                            (sel-pt r2l1 (col-of lines r2l1 "359M"))
                            (sel-pt hdr (col-of lines hdr "Model")))))
    (check-equal "reverse upward drag with header includes alignment row"
                 (car rev)
                 (string-append "| Rank | Model | Params | Score |\n"
                                "| :--- | :--- | :--- | ---: |\n"
                                "| 1 | **Falcon-H1-Tiny-R-0.6B** (TII, Jan 2026) | ~600M | **94.0** |\n"
                                "| 2 | **MobileLLM-R1.5-360M** (Meta, Nov 2025) | 359M | **63.4** |")))
  ;; Rule-only drag returns empty
  (let* ((rule-r (row-with lines "├──"))
         (rd (select-detail lines (sel-pt rule-r 3) (sel-pt rule-r 20))))
    (check-equal "rule-only drag selects nothing" (car rd) #f)
    (check-equal "rule-only drag highlights nothing" (cdr rd) '())))

(check-equal "a click, both ends on one cell, copies nothing"
             (extract-clean-selection (vector "hello") (sel-pt 0 2 #f) (sel-pt 0 2 #f))
             #f)

(let ((ts (tui-state-new (load-config '()) 60 12 #f)))
  (define (click)
    (tui-handle-mouse! ts 0 1 0 #f)
    (tui-handle-mouse! ts 0 1 0 #t)
    (extract-clean-selection (ts-content-vec ts) (ts-sel-anchor ts) (ts-sel-focus ts)))
  (cfg-copy-on-select-set! (ts-cfg ts) #f)
  (ts-content-vec-set! ts (vector "a\x1b[31m/b-c.d\x1b[0m 日x" "e\xcc\x81x y"))
  (check-equal "one click copies nothing" (click) #f)
  (check-equal "two clicks on a slash copy the whole path across colours" (click) "a/b-c.d")
  (check-equal "three clicks copy the line" (click) "a/b-c.d 日x")
  (check-equal "the second cell of a wide character belongs to the same run"
               (tui-word-selection ts 0 9) (cons (sel-pt 0 7) (sel-pt 0 10 #t)))
  (check-equal "a combining mark does not split a word"
               (tui-word-selection ts 1 1) (cons (sel-pt 1 0) (sel-pt 1 2 #t)))
  (check-equal "a combining mark does not shift the next word"
               (tui-word-selection ts 1 3) (cons (sel-pt 1 3) (sel-pt 1 4 #t)))
  (check-equal "past the last cell there is no word" (tui-word-selection ts 1 4) #f))

;; CJK & blockquote-nested table
(let* ((quoted "> | Key | Value |\n> | --- | --- |\n> | foo | bar |\n> | baz | qux |")
       (qls (render-markdown quoted 40 1))
       (fr (row-with qls "foo"))
       (br (row-with qls "baz"))
       (res (select-detail qls (sel-pt fr (col-of qls fr "foo")) (sel-pt br (col-of qls br "qux")))))
  (check-equal "blockquote-nested table rows copy cleanly"
               (car res) "| foo | bar |\n| baz | qux |")
  (check-true "blockquote rail stays unhighlighted"
              (not (str-contains? (cdar (cdr res)) "«┃"))))

;; What a call costs: by name, prompt size and cached input, or as the provider says
(let ((rows (prices-parse
             (json->string
              '(("data" . #((("id" . "anthropic/claude-opus-5.6") ("context_length" . 1000000) ("top_provider" . (("max_completion_tokens" . 128000)))
                             ("pricing" . (("prompt" . "0.000004") ("completion" . "0.00002")
                                           ("input_cache_read" . "0.0000002") ("input_cache_write" . "0.000005"))))
                            (("id" . "openai/gpt-6.3-astra")
                             ("pricing" . (("prompt" . "0.000008") ("completion" . "0.00004")
                                           ("overrides" . #((("utc_start" . "00:00") ("prompt" . "0") ("completion" . "0"))
                                                            (("min_prompt_tokens" . 272000)
                                                             ("prompt" . "0.000016") ("completion" . "0.00006")))))))
                            (("id" . "openai/gpt-6.3-astra:batch") ("pricing" . (("prompt" . "0") ("completion" . "0"))))
                            (("id" . "openrouter/auto") ("pricing" . (("prompt" . "-1") ("completion" . "-1"))))))))))
      (ps (make-prov-stream 'openai-chat -1 -1 #f #f -1 '() "" '() '() '() '() 200 #f 0 0 0 #f #f #f)))
  (check-equal "variants and models without a fixed price are left out" (map car rows) '("claude-opus-5-6" "gpt-6-3-astra"))
  (write-file-atomic! (prices-path) (call-with-output-string (lambda (p) (write (cons 'collar-prices-v1 rows) p))) #o600)
  (set! *prices-mtime* #f)
  (check-equal "the window is the catalog's, else the listed one, else not known"
               (map me-known-ctx
                    (list (make-model-entry "claude-code" "claude-opus-5-6") (make-model-entry "claude-code" "claude-opus-4-6")
                          (make-model-entry "codex" "gpt-6.3-astra" #f #f 272000) (make-model-entry "openai" "gpt-6.3-astra")
                          (make-model-entry "local" "claude-opus-5-6")))
               '(1000000 200000 272000 #f #f))
  (check-equal "list prices, in millionths of a dollar"
               (map (lambda (model in cached)
                      (inexact->exact (round (* 1e6 (usage-cost model (vector in cached 1000 #f))))))
                    '("claude-opus-5-6" "claude-opus-5-6-20261221" "gpt-6.3-astra" "gpt-6.3-astra" "gpt-6.3-astral")
                    '(100000 100000 100000 300000 100000)
                    '(90000 90000 0 0 0))
               '(88000 88000 840000 4860000 315000))
  (check-equal "only Anthropic is sent a limit for the reply: the model's own, if it is listed"
               (map (lambda (proto model)
                      (let ((req (prov-build-request proto model "sys" #() "bash")))
                        (or (json-alist-ref req "max_tokens" #f) (json-alist-ref req "max_output_tokens" #f))))
                    '(anthropic anthropic openai-chat openai-responses)
                    '("claude-opus-5-6" "x" "claude-opus-5-6" "claude-opus-5-6"))
               '(128000 16384 #f #f))
  (ps-process-sse-line! ps "data: {\"choices\":[],\"usage\":{\"prompt_tokens\":10,\"completion_tokens\":5,\"cost\":0.25}}")
  (check-equal "a reported cost is used as it is"
               (usage-cost "claude-opus-5-6" (cdr (assoc 'usage (prov-stream-result ps)))) 0.25)
  (let* ((cfg (load-config '("--provider" "anthropic" "--model" "claude-opus-5-6")))
         (ss (session-create! cfg #f))
         (req (prov-build-request 'anthropic (ss-model ss) "sys" #() "bash"))
         (res `((request . ,req) (usage . #(8000 5000 20 #f)) (written . 3000) (cache-ms . 1000))))
    (session-cache-arm! ss cfg res)
    (let ((wire (cache-request (ss-cache ss))))
      (check-true "refresh reuses the cached input without streaming or generating output"
                  (and (equal? (json-alist-ref wire "messages") #()) (not (assoc "stream" wire))
                       (equal? (json-alist-ref wire "max_tokens") 0)))
      (session-cache-tick! ss cfg 301001)
      (check-equal "never refresh an expired cache" (ss-cache ss) #f)
      (session-cache-arm! ss cfg res)
      (ss-budget-set! ss 0.000001)
      (session-cache-tick! ss cfg 241000)
      (check-equal "skip refresh above budget" (ss-cache ss) #f)))
  (write-file-atomic! (prices-path) "(collar-prices-v1)" #o600)
  (set! *prices-mtime* #f))

;; `>text` is greentext, `> text` is a block quote, `<text` is a reply
(let ((ls (render-markdown "> quote\n>green `code` text\n<reply" 40 0)))
  (check-equal "a block quote ends at greentext"
               (map strip-terminal-sequences ls) '("┃ quote" ">green code text" "<reply"))
  (check-true "greentext stays green after inline code"
              (str-contains? (list-ref ls 1) (string-append (theme-code 'success #f) " text")))
  (check-equal "a reply has its colour; a tag, a link and a comparison do not"
               (map (lambda (s) (str-contains? (car (render-markdown s 40 0)) (theme-code 'warning #f)))
                    '("<reply" "<b>tag</b>" "<https://example.com>" "< 5" "<"))
               '(#t #f #f #f #f)))

;; Streaming Markdown fuzz: render every single character prefix (1..N) of a
;; 5-column table + prose + code + quote across narrow/normal/wide widths.
(let* ((stream-doc
        (string-append
         "Here's the comparison of the three mechanisms:\n\n"
         "| Mechanism | Command / Location | Scope & lifetime | Best for | Provenance / Notes |\n"
         "| :--- | :--- | :---: | ---: | --- |\n"
         "| **Jobs** | `collar jobs` | session + global | commands & status | `log` files |\n"
         "| **Wait** | `collar wait` | session jobs | long builds | pipe \\| escaped |\n"
         "| **Goal** | `collar goal` | one session | repeated checks | `-n` attempts |\n\n"
         "> quoted | pipe\n> ---\n\n"
         "```scheme\n(display \"streaming\")\n```\n"))
       (n (string-length stream-doc))
       (ok? (let loop ((i 1))
              (if (> i n)
                  #t
                  (let ((sub (substring stream-doc 0 i)))
                    (for-each (lambda (w) (render-markdown sub w 1)) '(12 40 80 240))
                    (loop (+ i 1)))))))
  (check-true "streaming Markdown renders every partial table/block prefix without crashing" ok?))
;; Also directly test mismatched column counts passed to md-render-table
(check-true "md-render-table tolerates fewer/more aligns than header cells"
            (and (pair? (md-render-table '("A" "B" "C" "D" "E") '(left) '(("1")) 80))
                 (pair? (md-render-table '("A" "B") '(left center right none) '(("1" "2" "3")) 80))))

;;; ---------------------------------------------------------------------------
;;; 5. Freehand Wire Schemas, Thinking Slider & Reasoning Parameters
;;; ---------------------------------------------------------------------------

;; Animated thinking slider renders 3 rows across all levels and widths
(for-each
 (lambda (lvl)
   (let ((rows (render-thinking-slider 48 *thinking-levels* lvl "thinking" 1234)))
     (check-equal (format "thinking slider 3 rows for ~A" lvl) (length rows) 3)
     (check-true (format "thinking slider shows label ~A" lvl)
                 (str-contains? (strip-terminal-sequences (caddr rows)) lvl))))
 *thinking-levels*)
(check-true "high/xhigh/max slider moving"
            (and (thinking-slider-moving? "high")
                 (thinking-slider-moving? "xhigh")
                 (thinking-slider-moving? "max")
                 (not (thinking-slider-moving? "medium"))
                 (not (thinking-slider-moving? "off"))))

;; Strictly 1 tool across all protocols (including codex & claude-code)
(for-each
 (lambda (proto)
   (for-each
    (lambda (sh)
      (let* ((req (prov-build-request proto "test-model" "sys" #() sh))
             (tools (if (eq? proto 'claude-code)
                        (cdr (assoc 'tools req))
                        (json-alist-ref req "tools" #()))))
        (check-equal (format "strictly 1 tool for ~A/~A" proto sh) (vector-length tools) 1)
        (let* ((t0 (vector-ref tools 0))
               (tname (case proto
                        ((gemini) (json-alist-ref (vector-ref (json-alist-ref t0 "functionDeclarations") 0) "name"))
                        ((openai-chat) (json-alist-ref (json-alist-ref t0 "function" '()) "name" ""))
                        ((codex) (json-alist-ref (vector-ref (json-alist-ref t0 "tools" #()) 0) "name" ""))
                        (else (json-alist-ref t0 "name" "")))))
          (check-equal (format "tool name ~A/~A" proto sh) tname sh))))
    '("bash" "nu")))
 '(gemini anthropic openai-chat openai-responses codex grok claude-code))

(let* ((ps (make-prov-stream 'gemini -1 -1 #f #f -1 '() "" '() '() '() '() 200 #f 0 0 0 #f #f #f))
       (req (prov-build-request 'gemini "gemini-test" "sys" #() "bash"))
       (part '(("functionCall" . (("name" . "bash") ("args" . (("command" . "pwd")))))
               ("thoughtSignature" . "signature")))
       (parts (vector '(("thought" . #t) ("text" . "plan")) part)))
  (check-true "Gemini leaves the default thinking level to Google" (not (assoc "generationConfig" req)))
  (ps-request-set! ps req)
  (ps-process-sse-line! ps (string-append "data: " (json->string
    `(("candidates" . ,(vector `(("content" . (("parts" . ,parts))))))))))
  (check-true "a Gemini command needs a complete stream" (not (sexp-ref (prov-stream-result ps) 'ok?)))
  (ps-process-sse-line! ps "data: {\"candidates\":[{\"index\":0,\"finishReason\":\"STOP\"}]}")
  (ps-process-sse-line! ps "data: {\"usageMetadata\":{\"promptTokenCount\":22,\"toolUsePromptTokenCount\":3,\"cachedContentTokenCount\":6,\"candidatesTokenCount\":4,\"thoughtsTokenCount\":5}}")
  (let* ((res (prov-stream-result ps))
         (msg (car (assistant-items 'gemini "" (sexp-ref res 'thinking-blocks) (sexp-ref res 'tool-calls))))
         (response (car (tool-result-items 'gemini '(("call_0" . "here")) "" msg)))
         (items (vector (user-item 'gemini "where" '(("image/png" . "aQ=="))) msg response))
         (path (make-pathname *test-tmp* "gemini.json")))
    (check-true "Gemini stream finished" (sexp-ref res 'ok?))
    (check-equal "Gemini counts tool prompts as input and thoughts as output" (sexp-ref res 'usage) #(25 6 9 #f))
    (check-equal "unsigned IDs stay off the wire" (gemini-functions response "functionResponse")
                 '((("name" . "bash") ("response" . (("output" . "here"))))))
    (check-equal "Gemini call matches by position" (transcript-check-tools 'gemini items #f) items)
    (prov-write-request! path 'gemini (prov-build-request 'gemini "gemini-test" "sys" items "bash" no-tools?: #t))
    (let ((body (json-parse-safe (read-file-string path))))
      (check-equal "Gemini sends the inline image after the prompt"
                   (json-alist-ref (vector-ref (json-alist-ref body "contents") 0) "parts")
                   '#((("text" . "where")) (("inlineData" . (("mimeType" . "image/png") ("data" . "aQ=="))))))
      (check-equal "Gemini replays the signed part in place" (json-alist-ref (vector-ref (json-alist-ref body "contents") 1) "parts") parts)
      (check-true "no tools or model in the Gemini no-tools body" (not (or (assoc "tools" body) (assoc "model" body)))))))

(let ((stop "data: {\"candidates\":[{\"finishReason\":\"STOP\"}]}")
      (call "data: {\"candidates\":[{\"content\":{\"parts\":[{\"functionCall\":{\"name\":\"bash\",\"args\":{\"command\":\"pwd\"}}}]}}]}"))
  (for-each
   (lambda (events)
     (let ((ps (make-prov-stream 'gemini -1 -1 #f #f -1 '() "" '() '() '() '() 200 #f 0 0 0 #f #f #f)))
       (ps-request-set! ps (prov-build-request 'gemini "gemini-test" "sys" #() "bash"))
       (for-each (lambda (event) (ps-process-sse-line! ps event)) events)
       (check-true "an invalid Gemini stream cannot run a command" (not (sexp-ref (prov-stream-result ps) 'ok?)))))
   (list (list call stop "data: {\"candidates\":[{\"finishReason\":\"SAFETY\"}]}")
         (list call "data: {\"candidates\":[{\"finishReason\":\"STOP\"}],\"promptFeedback\":{\"blockReason\":\"SAFETY\"}}")
         (list stop call)
         (list (str-replace-all call "\"content\"" "\"index\":1,\"content\"") stop)
         (list call "data: {\"candidates\":[{\"index\":1,\"finishReason\":\"STOP\"}]}")
         (list call "data: {\"candidates\":[{\"index\":\"0\",\"finishReason\":\"STOP\"}]}")
         (list (str-replace-all call "\"parts\"" "\"role\":\"user\",\"parts\"") stop)
         (list call "data: {\"candidates\":[false]}" stop)
         (list call "data: {\"candidates\":[{\"content\":false}]}" stop)
         (list call "data: {\"candidates\":[{\"content\":{\"parts\":false}}]}" stop)
         (list call "data: {\"candidates\":[{\"content\":{\"parts\":[null]}}]}" stop)
         (list call "data: {" stop))))

(let ((ps (make-prov-stream 'gemini -1 -1 #f #f -1 '() "" '() '() '() '() 200 #f 0 0 0 #f #f #f)))
  (ps-request-set! ps (prov-build-request 'gemini "gemini-test" "sys" #() "bash" no-tools?: #t))
  (ps-handle-gemini-json! ps
    '(("candidates" . #((("finishReason" . "STOP")
                         ("content" . (("parts" . #((("functionCall" . (("name" . "bash") ("args" . (("command" . "pwd")))))))))))))))
  (check-true "no Gemini call can run without a declaration" (not (sexp-ref (prov-stream-result ps) 'ok?))))

(for-each
 (lambda (reply)
   (let ((ps (make-prov-stream 'gemini -1 -1 #f #f -1 '() "" '() '() '() '() 200 #f 0 0 0 #f #f #f)))
     (ps-handle-gemini-json! ps reply)
     (check-equal "Gemini reports a safety block, not a dropped stream"
                  (sexp-ref (prov-stream-result ps) 'error) "Gemini stopped the response: SAFETY.")))
 '((("promptFeedback" . (("blockReason" . "SAFETY"))))
   (("candidates" . #((("finishReason" . "SAFETY")))))))

(let ((cfg (load-config '("--provider" "gemini"))))
  (check-equal "Gemini starts on the same model in the footer, catalog and request"
               (list (car (cfg-display-model-provider cfg))
                     (me-id (car (builtin-models-for-provider "gemini")))
                     (receive (proto url model . _) (cfg-resolve-endpoint cfg) model))
               (make-list 3 "gemini-3.5-flash-lite"))
  (check-equal "Gemini Flash Lite levels" (model-thinking-levels "gemini" "gemini-3.5-flash-lite")
               '("default" "minimal" "low" "medium" "high"))
  (check-equal "unknown Gemini models keep their default" (model-thinking-levels "gemini" "gemini-test") '("default")))

(let ((models (catalog-parse-output "gemini" 'gemini
                "{\"models\":[{\"name\":\"models/gemini-test\",\"displayName\":\"Test\",\"inputTokenLimit\":1048576,
                 \"supportedGenerationMethods\":[\"generateContent\"]},{\"name\":\"models/gemini-embed\",\"supportedGenerationMethods\":[\"embedContent\"]}]}")))
  (check-equal "Gemini lists only models for generation" (map me-id models) '("gemini-test"))
  (check-equal "Gemini uses the catalog name" (me-name (car models)) "Test")
  (check-equal "Gemini uses the catalog input limit" (me-known-ctx (car models)) 1048576))

;; The transcript and a tree rebuilt from it must agree about the command,
;; even if its output or an appended job report looks like another result.
(let ((meter "\n[harness] turn 2 | context 100 tokens")
      (job "\n\n[job #4 exit 1 · 2s] `test`\nlog: /tmp/log\n\nfailed\n[exit 1]"))
  (define (check-result name output tail status end)
    (let* ((call (vector "r" "bash" '(("command" . "test")) "{\"command\":\"test\"}"))
           (items (list->vector
                   (append (assistant-items 'openai-chat "" '() (list call))
                           (tool-result-items 'openai-chat (list (cons "r" output)) tail))))
           (it (car (transcript->display-items items "bash"))))
      (receive (nodes head next-id) (tree-synthesize-from-items 'openai-chat items)
        (check-equal name
                     (list (vector-ref it 6) (vector-ref it 5) (vector-ref it 10) (tn-err? (car nodes)))
                     (list output status end (eq? status 'error))))))
  (check-result "a printed timeout is output" "log\n[timed out after 2s; exit 1]"
                (string-append "\n[exit 0]" meter) 'success 0)
  (check-result "a printed meter is output even without a final meter" "log\n[harness] turn 1\nmore"
                "\n[exit 2]" 'error 2)
  (check-result "a job does not set the command status" "answer"
                (string-append "\n[exit 0]\n[question answered]\n[harness warning] edit refused" job meter) 'success 0)
  (check-result "a timeout after a printed exit wins" "log\n[exit 0]"
                (string-append "\n[timed out after 2s; exit 1]\n[harness] transcript.json: edited" meter) 'error 'timeout)
  (check-result "a printed job header does not hide a report" "log\n[exit 1]\n\n[job #9]"
                (string-append "\n[exit 0]" job meter) 'success 0)
  (check-result "cancellation survives a job report" "[cancelled before execution]"
                (string-append job meter) 'error 'cancelled)
  (check-result "steering skips a command" "[skipped due to user steering]" meter 'skipped #f)
  (check-result "empty output can fail" "" "\n[exit 255]" 'error 255)
  (check-result "an incomplete timeout stays visible" "log\n[timed out after 2s]" meter 'success #f)
  (check-result "an invalid exit code stays visible" "log\n[exit 256]" meter 'success #f)
  (check-result "an incomplete status stays visible" "log\n[exit 2] extra" meter 'success #f))

(let* ((body (string-append (make-string 2400 #\a) "\n[timed out after 2s; exit 1]"))
       (path (make-pathname *test-tmp* (string-append "output-" (sha256-hex body))))
       (result (lambda (s) `(("role" . "tool") ("content" . ,s))))
       (items (vector (result (string-append body "\n[exit 0]\n[harness] turn 1"))
                      (result (string-append body "\n[exit 2]"))
                      (result (string-append body "\n[exit 0] extra\n[harness] turn 1"))
                      (result (string-append body "\n[exit 0]\n[timed out after 2s; exit 1]"))
                      (result (string-append (make-string 33000 #\b) "\n[exit 0]"))))
       (sent (handoff-items *test-tmp* items)))
  (check-equal "old successful output is recoverable" (read-file-string path) body)
  (check-true "handoff gives a retrieval command and keeps the meter"
              (and (str-contains? (json-alist-ref (vector-ref sent 0) "content")
                                  (string-append "cat \"$COLLAR_SESSION/" (pathname-strip-directory path) "\""))
                   (str-suffix? "[exit 0]\n[harness] turn 1" (json-alist-ref (vector-ref sent 0) "content"))))
  (check-equal "errors, malformed results, timeouts and recent output stay"
               (subvector sent 1 5) (subvector items 1 5))
  (check-true "second handoff leaves references alone" (eq? (handoff-items *test-tmp* sent) sent)))

(let* ((call (vector "q" "bash" '(("command" . "collar ask Where?")) "{}"))
       (ask (assistant-items 'anthropic "" '() (list call)))
       (answer (tool-result-items 'anthropic `(("q" . ,(string-append (make-string 2048 #\x) "\n[exit 0]"))) ""))
       (recent (tool-result-items 'anthropic `(("r" . ,(string-append (make-string 32769 #\y) "\n[exit 0]"))) ""))
       (items (list->vector (append ask answer recent))))
  (check-equal "handoff keeps an answer from the operator" (handoff-items *test-tmp* items) items))

;; A provider can stop after it has already streamed text or the start of a command.
(for-each
 (lambda (proto event expected)
   (let ((ps (make-prov-stream proto -1 -1 #f #f -1 '() "" '() '("partial") '() '() 200 #f 0 0 0 #f #f #f)))
     (ps-process-sse-line! ps (string-append "data: " (json->string event)))
     (let ((res (prov-stream-result ps)))
       (check-true "a failed stream cannot pass as a complete answer"
                   (and (not (cdr (assoc 'ok? res))) (str-contains? (cdr (assoc 'error res)) expected))))))
 '(anthropic openai-responses codex openai-chat anthropic)
 '((("type" . "message_delta") ("delta" . (("stop_reason" . "max_tokens"))))
   (("type" . "response.incomplete") ("response" . (("incomplete_details" . (("reason" . "max_output_tokens"))))))
   (("type" . "response.incomplete") ("response" . (("incomplete_details" . (("reason" . "other"))))))
   (("choices" . #((("finish_reason" . "content_filter")))))
   (("type" . "error") ("error" . (("message" . "overloaded")))))
 '("output limit" "output limit" "incomplete" "content_filter" "overloaded"))

(let ((ps (make-prov-stream 'codex -1 -1 #f #f -1 '() "" '() '() '() '() 200 #f 0 0 0 #f #f #f)))
  (ps-process-sse-line! ps (string-append "data: " (json->string
                                                    '(("type" . "response.failed")
                                                      ("response" . (("status" . "failed")
                                                                     ("error" . (("code" . "subscription_sharing_usage_limit_exceeded")
                                                                                 ("message" . "usage limit reached")))))))))
  (check-equal "a failed response reports the reason the provider gave"
               (cdr (assoc 'error (prov-stream-result ps))) "usage limit reached"))

(let ((ps (make-prov-stream 'openai-chat -1 -1 #f #f -1 '() "" '() '() '() '() 200 #f 0 0 0 #f #f #f)))
  (ps-process-sse-line! ps "data: {\"error\":\"Input validation error: inputs too long\",\"error_type\":\"validation\"}")
  (check-equal "an error given as a string is reported as it was given"
               (cdr (assoc 'error (prov-stream-result ps))) "Input validation error: inputs too long"))

(let ((ps (make-prov-stream 'openai-chat -1 -1 #f #f -1 '() "" '() '() '() '() 200 #f 0 0 0 #f #f #f)))
  (ps-process-sse-line! ps "{\"error\":{\"message\":\"model not loaded\",\"code\":503}}")
  (ps-finalize-non-sse! ps)
  (check-equal "an error sent as the whole body with status 200 is reported too"
               (cdr (assoc 'error (prov-stream-result ps))) "model not loaded"))

(let ((ps (make-prov-stream 'openai-responses -1 -1 #f #f -1 '() "" '() '() '() '() 200 #f 0 0 0 #f #f #f)))
  (ps-process-sse-line! ps "{\"status\":\"incomplete\",\"incomplete_details\":{\"reason\":\"max_output_tokens\"},\"usage\":{\"output_tokens\":12},\"output\":[{\"type\":\"function_call\",\"name\":\"bash\",\"arguments\":\"{\"}]}")
  (ps-finalize-non-sse! ps)
  (let ((res (prov-stream-result ps)))
    (check-true "a truncated non-streamed command also fails with its usage"
                (and (not (cdr (assoc 'ok? res))) (str-contains? (cdr (assoc 'error res)) "output limit (12 tokens)")))))

(let* ((ps (make-prov-stream 'openai-responses -1 -1 #f #f -1 '() "" '() '() '() '() 200 #f 0 0 0 #f #f #f))
       (plan '(("type" . "reasoning") ("summary" . #())
               ("content" . #((("type" . "reasoning_text") ("text" . "PL"))
                              (("type" . "reasoning_text") ("text" . "AN"))))))
       (answer '(("type" . "message") ("role" . "assistant")
                 ("content" . #((("type" . "output_text") ("text" . "Done."))))))
       (summary '(("type" . "reasoning") ("summary" . #((("type" . "summary_text") ("text" . "Summary")))))))
  (ps-process-sse-line! ps (json->string `(("output" . ,(vector summary plan answer)))))
  (ps-finalize-non-sse! ps)
  (let ((res (prov-stream-result ps)))
    (check-equal "non-streamed reasoning is separate from the answer"
                 (list (cdr (assoc 'thinking res)) (cdr (assoc 'text res))) '("PLAN" "Done."))
    (check-equal "Responses replays plaintext reasoning but not a summary alone"
                 (cdr (assoc 'thinking-blocks res)) (list plan answer))))

(check-equal "only GPT-6 and later select live steering"
             (map ws-model? '("gpt-5.6" "gpt-6-astra" "gpt-10" "gpt-6x" "other"))
             '(#f #t #t #f #f))

;; A receipt is not delivery. Only the next response consumes the queued message.
(for-each
 (lambda (outcome)
   (let* ((ps (make-prov-stream 'openai-responses -1 -1 #f #f -1 '() "" '() '() '() '() 0 #f 0 0 0 #f #f #f))
          (prior #f)
          (ws (make-ws-call #f 'ready (lambda (p) (set! prior (prov-stream-result p))))))
     (ps-ws-set! ps ws)
     (ps-ws-message! ps "101")
     (ps-last-data-set! ps 0)
     (ps-ws-message! ps "{\"type\":\"codex.response.metadata\",\"headers\":{}}")
     (check-true "Codex headers before response.created do not start or interrupt the response"
                 (and (not (ps-done? ps)) (not (ws-id ws)) (zero? (ps-last-data ps))))
     (ps-ws-message! ps "{\"type\":\"response.created\",\"response\":{\"id\":\"a\"}}")
     (ps-ws-message! ps "{\"type\":\"response.output_text.delta\",\"delta\":\"first\"}")
     (ws-state-set! ws 'pending)
     (ps-ws-message! ps "{\"type\":\"response.steer.accepted\",\"steer\":{\"id\":\"s\",\"previous_response_id\":\"a\"}}")
     (check-true "accepted steering stays queued" (and (ws-in-flight? ps) (not prior)))
     (if (eq? outcome 'refused)
         (begin
           (ps-ws-message! ps "{\"type\":\"response.steer.failed\",\"steer\":{\"id\":\"s\",\"previous_response_id\":\"a\"}}")
           (ps-ws-message! ps "{\"type\":\"response.completed\",\"response\":{\"id\":\"a\"}}")
           (check-true "late refusal keeps the original answer and does not consume steering"
                       (and (ps-done? ps) (not prior) (sexp-ref (prov-stream-result ps) 'ok?))))
         (begin
           (ps-ws-message! ps (json->string
                                '(("type" . "response.incomplete")
                                  ("response" . (("id" . "a") ("usage" . (("input_tokens" . 17)))
                                                 ("incomplete_details" . (("reason" . "steered"))))))))
           (check-true "a disconnect before the continuation leaves steering queued"
                       (and (not prior) (not (ps-done? ps)) (sexp-ref (prov-stream-result ps) 'ok?)))
           (ps-ws-message! ps "{\"type\":\"response.created\",\"response\":{\"id\":\"b\"}}")
           (check-equal "a continuation records the first response and starts fresh"
                        (list (sexp-ref prior 'text) (vector-ref (sexp-ref prior 'usage) 0)
                              (ps-text-acc ps) (ps-in-tok ps) (ws-id ws) (ws-state ws))
                        '("first" 17 () 0 "b" ready))
           (ps-ws-message! ps "{\"type\":\"response.completed\",\"response\":{\"id\":\"a\"}}")
           (check-true "a stale response cannot finish the continuation" (ps-interrupted? ps))))))
 '(refused continued))

;; Reasoning parameters per protocol
(let ((ar (prov-build-request 'anthropic "claude-sonnet-4-6" "sys" #() "bash" thinking: "high"))
      (cr (prov-build-request 'codex "gpt-5.3-codex" "sys" #() "bash" thinking: "xhigh"))
      (orr (prov-build-request 'openai-chat "anthropic/claude-sonnet-4.5" "sys" #() "bash" provider: "openrouter" thinking: "medium"))
      (dsr (prov-build-request 'openai-chat "local-model" "sys" #() "bash" provider: "example-provider" thinking: "high"))
      (dso (prov-build-request 'openai-chat "local-model" "sys" #() "bash" provider: "example-provider" thinking: "off")))
  (check-equal "an anthropic level is sent as the effort, and the thoughts are asked for"
               (list (json-alist-ref (json-alist-ref ar "output_config" '()) "effort" #f)
                     (json-alist-ref ar "thinking" #f))
               '("high" (("type" . "adaptive") ("display" . "summarized"))))
  (let ((req (lambda (th) (prov-build-request 'anthropic "claude-sonnet-4-6" "sys" #() "bash" thinking: th))))
    (check-equal "anthropic default sends neither field"
                 (list (assoc "thinking" (req "default")) (assoc "output_config" (req "default")))
                 '(#f #f))
    (check-equal "anthropic off and between_tools are thinking types"
                 (list (json-alist-ref (req "off") "thinking" #f)
                       (json-alist-ref (req "between_tools") "thinking" #f))
                 '((("type" . "disabled")) (("type" . "between_tools"))))
    (check-equal "an anthropic level that is a number is a budget, and max_tokens clears it"
                 (list (json-alist-ref (req "16384") "thinking" #f)
                       (> (json-alist-ref (req "16384") "max_tokens" 0) 16384))
                 '((("type" . "enabled") ("budget_tokens" . 16384)) #t)))
  (let ((resp (lambda (model) (prov-build-request 'openai-responses model "sys" #() "bash"))))
    (check-equal "OpenAI is told not to keep the conversation" (json-alist-ref (resp "gpt-5") "store" 'absent) #f)
    (check-equal "a model that reasons by itself is asked for its reasoning, another is not"
                 (map (lambda (m) (and (json-alist-ref (resp m) "include" #f) #t)) '("gpt-5" "o3" "gpt-4.1" "gpt-5-chat-latest"))
                 '(#t #t #f #f)))
  (check-equal "openai has the Responses API at its own address and the Chat API at another"
               (map (lambda (args)
                      (receive (proto . _) (cfg-resolve-endpoint (load-config (append '("--provider" "openai") args))) proto))
                    '(() ("--base-url" "http://127.0.0.1:1/v1")))
               '(openai-responses openai-chat))
  (check-true "the tool names the timeout that a command without one gets"
              (str-contains? (json->string (prov-build-request 'anthropic "m" "sys" #() "bash" default-timeout-s: 3600))
                             "(default 3600)"))
  (let ((chat (lambda (th) (prov-build-request 'openai-chat "gpt-x" "sys" #() "bash" provider: "openai" thinking: th)))
        (resp (lambda (th) (prov-build-request 'openai-responses "gpt-x" "sys" #() "bash" thinking: th))))
    (check-equal "an openai level is sent as it is, off as none, and default not at all"
                 (list (json-alist-ref (chat "minimal") "reasoning_effort" #f)
                       (json-alist-ref (chat "max") "reasoning_effort" #f)
                       (json-alist-ref (chat "off") "reasoning_effort" #f)
                       (assoc "reasoning_effort" (chat "default"))
                       (json-alist-ref (json-alist-ref (resp "max") "reasoning" '()) "effort" #f)
                       (json-alist-ref (json-alist-ref (resp "off") "reasoning" '()) "effort" #f)
                       (json-alist-ref (json-alist-ref (resp "default") "reasoning" '()) "effort" #f))
                 '("minimal" "max" "none" #f "max" "none" #f)))
  (check-equal "codex store is #f" (json-alist-ref cr "store" #t) #f)
  (check-equal "a Responses input starts with the system prompt"
               (map (lambda (proto)
                      (let ((req (prov-build-request proto "m" "sys" (vector '(("role" . "user"))) "bash")))
                        (cons (assoc "instructions" req)
                              (map (lambda (m) (json-alist-ref m "role" #f))
                                   (vector->list (json-alist-ref req "input" #()))))))
                    '(codex openai-responses))
               '((#f "developer" "user") (#f "developer" "user")))
  (check-equal "the calls of a session name one cache, in the field their provider has"
               (map (lambda (proto provider field)
                      (equal? (json-alist-ref (prov-build-request proto "m" "sys" #() "bash" provider: provider session-id: "s-1") field #f)
                              (session-uuid "s-1")))
                    '(codex openai-responses openai-chat openai-chat openai-chat)
                    '("codex" "openai" "openai" "openrouter" "local")
                    '("prompt_cache_key" "prompt_cache_key" "prompt_cache_key" "session_id" "prompt_cache_key"))
               '(#t #t #t #t #f))
  (check-equal "Anthropic models are told to cache"
               (map (lambda (proto provider model)
                      (and (json-alist-ref (prov-build-request proto model "sys" #() "bash" provider: provider) "cache_control" #f) #t))
                    '(anthropic openai-chat openai-chat)
                    '("anthropic" "openrouter" "openrouter")
                    '("claude-opus-5-6" "anthropic/claude-opus-5.6" "deepseek/deepseek-v4.1-flash"))
               '(#t #t #f))
  (check-equal "encrypted reasoning is asked for, but not of a model that may have none"
               (map (lambda (proto th)
                      (json-alist-ref (prov-build-request proto "gpt-x" "sys" #() "bash" thinking: th) "include" #f))
                    '(codex openai-responses openai-responses) '("default" "high" "default"))
               '(#("reasoning.encrypted_content") #("reasoning.encrypted_content") #f))
  (check-equal "codex omits max_output_tokens" (assoc "max_output_tokens" cr) #f)
  (check-equal "codex reasoning effort"
               (json-alist-ref (json-alist-ref cr "reasoning" '()) "effort" "") "xhigh")
  (check-equal "openrouter reasoning effort"
               (json-alist-ref (json-alist-ref orr "reasoning" '()) "effort" "") "medium")
  (check-equal "custom Chat endpoints use the protocol effort field"
               (map (lambda (r) (json-alist-ref r "reasoning_effort" #f)) (list dsr dso)) '("high" "none"))
  (check-equal "no chat template parameters" (assoc "chat_template_kwargs" dsr) #f))

;; The config checker: unknown keys and refused values are reported, not ignored
(check-equal "config problems: a clean form has none"
  (config-problems '(collar-config-v1 (default-model . "m")
                      (settings . (("leash" . "workspace") ("budget" . 5) ("width" . #f)
                                   ("favourites" . ("a/b")) ("kittyKeys" . #t)))))
  '())
(check-equal "config problems: unknown keys and refused values"
  (config-problems '(collar-config-v1 (default-modle . "m")
                      (settings . (("leahs" . "workspace") ("leash" . "landlok")
                                   ("budget" . "five") ("diffLimit" . 5)))))
  '("unknown key default-modle"
    "settings: unknown key \"leahs\""
    "settings: invalid value for \"leash\""
    "settings: invalid value for \"budget\""
    "settings: invalid value for \"diffLimit\""))
(check-equal "config problems: not a config form"
  (config-problems '(settings . ()))
  '("not a (collar-config-v1 ...) form; nothing in it is read"))
(let ((p (make-pathname *test-tmp* "broken.sexp")))
  (with-output-to-file p (lambda () (write '(collar-config-v1 malformed (settings bad)))))
  (set-environment-variable! "COLLAR_DECLARED_CONFIG" p)
  (load-config '())
  (check-equal "config problems: malformed entries do not abort startup" (length *config-problems*) 2)
  (unset-environment-variable! "COLLAR_DECLARED_CONFIG")
  (load-config '())
  (check-equal "config problems: no stale warnings on reload" *config-problems* '())
  (with-output-to-file p (lambda () (display "(collar-config-v1 (settings . ((\"leash\" . \"off\"))")))
  (check-equal "config problems: a file that does not read is reported"
    (config-file-problems p (read-sexp-file p))
    '("does not read as an S-expression; nothing in it is read"))
  (delete-file p)
  (check-equal "config problems: a missing file is not a problem"
    (config-file-problems p (read-sexp-file p)) '()))

(set-environment-variable! "COLLAR_PROVIDER" "claude-code")
(set-environment-variable! "COLLAR_MODEL" "claude-x")
(set-environment-variable! "COLLAR_BASE_URL" "cli://claude")
(let ((endpoint (lambda (args) (let ((cfg (load-config args))) (list (cfg-model cfg) (cfg-base-url cfg))))))
  (check-equal "another provider on the command line drops the inherited model and base URL"
               (endpoint '("--provider" "codex")) '(#f #f))
  (check-equal "the same provider keeps them"
               (endpoint '("--provider" "claude-code")) '("claude-x" "cli://claude"))
  (check-equal "a model and base URL on the command line stay, in any order"
               (endpoint '("-m" "m1" "--base-url" "https://x" "--provider" "codex")) '("m1" "https://x")))
(for-each unset-environment-variable! '("COLLAR_PROVIDER" "COLLAR_MODEL" "COLLAR_BASE_URL"))
(let ((p (make-pathname *test-tmp* "declared.sexp"))
      (endpoint (lambda (cfg) (list (cfg-provider cfg) (cfg-model cfg) (cfg-base-url cfg)))))
  (with-output-to-file p
    (lambda () (write '(collar-config-v1 (default-provider . "anthropic") (default-model . "claude-x")
                                         (base-url . "https://proxy.example")))))
  (set-environment-variable! "COLLAR_DECLARED_CONFIG" p)
  (set-environment-variable! "COLLAR_PROVIDER" "codex")
  (check-equal "another provider in the environment drops the configured model and base URL"
               (endpoint (load-config '())) '("codex" #f #f))
  (unset-environment-variable! "COLLAR_PROVIDER")
  (check-equal "the configured provider keeps them"
               (endpoint (load-config '())) '("anthropic" "claude-x" "https://proxy.example"))
  (let ((cfg (load-config '())))
    (apply-config-sexp! cfg '(collar-config-v1 (default-provider . "openrouter")))
    (check-equal "a later file that names another provider gives it no model of the one before"
                 (endpoint cfg) '("openrouter" #f #f)))
  (unset-environment-variable! "COLLAR_DECLARED_CONFIG")
  (delete-file p))

;; A save from another terminal, including an atomic replacement while a tool runs.
(let* ((path (collar-user-config-path))
       (save! (lambda (api settings)
                (write-user-config-body!
                 `((default-provider . "other") (default-model . "other-model")
                   (providers ("box" ("api" . ,api) ("baseUrl" . "http://localhost/v1")))
                   (settings . ,settings)))))
       (_ (save! "openai-chat" '()))
       (cfg (load-config '("--provider" "box" "--model" "m" "--thinking" "high")))
       (ts (tui-state-new cfg 80 24 #f))
       (ss (tui-ensure-session! ts))
       (thinking (ss-thinking ss)))
  (session-append-user! ss "keep this")
  (cfg-model-named?-set! cfg #f)
  (ts-phase-set! ts 'tool)
  (save! "openai-responses" '(("palette" . "Nord") ("showThoughts" . #f) ("width" . 80)))
  (tui-check-config! ts 1000)
  (check-equal "appearance changes even during a tool call" (list *palette-name* *show-thoughts?* *measure*) '("Nord" #f 80))
  (check-equal "the provider waits until idle" (ss-proto ss) 'openai-chat)
  (ts-phase-set! ts 'idle)
  (tui-check-config! ts 1001)
  (check-equal "a saved protocol takes effect without a restart" (ss-proto ss) 'openai-responses)
  (check-equal "reload does not reapply the startup model on resume" (cfg-model-named? (ts-cfg ts)) #f)
  (check-equal "reload keeps the active model and thinking level"
               (list (ss-provider ss) (ss-model ss) (ss-thinking ss)) (list "box" "m" thinking))
  (check-equal "the converted transcript keeps the prompt"
               (ss-items-vec ss)
               '#((("type" . "message") ("role" . "user")
                   ("content" . #((("type" . "input_text") ("text" . "keep this")))))))
  (write-file-atomic! path "(collar-config-v1 (settings" #o600)
  (tui-check-config! ts 2000)
  (check-equal "an incomplete save keeps the last good config" *palette-name* "Nord")
  (save! "wrong-api" '())
  (tui-check-config! ts 3000)
  (check-equal "an invalid provider does not change the protocol or palette"
               (list (ss-proto ss) *palette-name*) '(openai-responses "Nord"))
  (save! "openai-responses" '())
  (tui-check-config! ts 4000)
  (check-equal "removed settings return to defaults" (list *palette-name* *show-thoughts?* *measure*) '("default" #t #f))
  (delete-file path))

(let ((cfg (load-config '("--provider" "openai"))))
  (cfg-secrets-loaded?-set! cfg #t)
  (cfg-secret-vals-set! cfg '(("ANTHROPIC_API_KEY" . "other") ("OPENROUTER_API_KEY" . "router")))
  (unset-environment-variable! "OPENAI_API_KEY")
  (receive (_proto _url _model key _name _headers) (cfg-resolve-endpoint cfg)
    (check-equal "OpenAI does not borrow a key" key ""))
  (cfg-secret-vals-set! cfg '(("OPENAI_API_KEY" . "openai")))
  (cfg-provider-set! cfg "unknown")
  (receive (_proto _url _model key _name _headers) (cfg-resolve-endpoint cfg)
    (check-equal "an unknown provider gets no key" key "")))

;; Custom provider key resolution (inline apiKey, $ENV indirection, apiKeyEnv, apiKeyFile)
(let ((cfg (load-config '())))
  (apply-config-sexp!
   cfg
   '(collar-config-v1
      (default-provider . "example-provider")
      (default-model . "local-model")
      (providers . (("example-provider" . (("baseUrl" . "https://llm.example.com/v1")
                                   ("api" . "openai-chat")
                                   ("apiKey" . "sk-inline-local")
                                   ("models" . ("local-model"))))))))
  (receive (proto url mod key pname _hdrs) (cfg-resolve-endpoint cfg)
    (check-equal "custom provider protocol" proto 'openai-chat)
    (check-equal "custom provider baseUrl" url "https://llm.example.com/v1")
    (check-equal "custom provider model" mod "local-model")
    (check-equal "custom provider inline apiKey" key "sk-inline-local")
    (check-equal "custom provider name" pname "example-provider")))

(let ((cfg (load-config '())))
  (set-environment-variable! "TEST_EXAMPLE_KEY" "sk-from-env")
  (apply-config-sexp!
   cfg
   '(collar-config-v1
      (default-provider . "example-provider")
      (providers . (("example-provider" . (("baseUrl" . "https://llm.example.com/v1")
                                   ("api" . "openai-chat")
                                   ("apiKey" . "$TEST_EXAMPLE_KEY")
                                   ("models" . ("local-model"))))))))
  (receive (_proto _url mod key _pname _hdrs) (cfg-resolve-endpoint cfg)
    (check-equal "custom provider fallback model from models list" mod "local-model")
    (check-equal "custom provider $ENV apiKey indirection" key "sk-from-env")))

;;; ---------------------------------------------------------------------------
;;; 6. Credentials, user defaults and system prompt
;;; ---------------------------------------------------------------------------

(let ((tmp *test-tmp*))
  ;; Whatever shell runs the tests, the tool under test is bash.
  (set-environment-variable! "COLLAR_SHELL" "bash")

  ;; Auth store & saved user defaults round-trip (isolated in temp XDG)
  (auth-save! "openrouter" '((type . "api-key") (key . "sk-or-test-key")))
  (auth-save! "codex" '((type . "oauth") (access . "tok-old") (refresh . "ref-old") (expires . 9999999999)))
  (check-equal "a codex sign-in from the client collar used before is dropped" (auth-get "codex") #f)
  (auth-save! "codex" '((type . "oauth") (client-id . "oaiapp_1") (host-id . "urn:uuid:x")
                        (access . "tok-abc") (refresh . "ref-xyz") (expires . 9999999999)))
  (check-equal "auth-get openrouter key" (sexp-ref (auth-get "openrouter") 'key #f) "sk-or-test-key")
  (check-equal "Codex access token" (auth-resolve-oauth! "codex") "tok-abc")
  (auth-save! "codex" (codex-record (auth-get "codex")))
  (check-true "a codex registration without tokens is no sign-in"
              (and (not (auth-resolve-oauth! "codex"))
                   (not (member "codex" (auth-logged-in-providers)))
                   (equal? (sexp-ref (auth-get "codex") 'client-id #f) "oaiapp_1")))
  (auth-delete! "openrouter")
  (check-equal "auth-delete! removes provider" (auth-get "openrouter") #f)
  (let* ((ls (make-grok-login #f #f #f 0 0 0))
         (device '(("device_code" . "private") ("user_code" . "ABCD") ("expires_in" . 1800))))
    (check-true "Grok rejects another verification site"
                (not (grok-device! ls (cons '("verification_uri" . "https://example.org") device) 0)))
    (check-equal "Grok displays the user code, not the polling credential"
                 (begin (grok-device! ls (cons (cons "verification_uri" *grok-verify-url*) device) 0)
                        (gl-user ls)) "ABCD")
    (check-equal "a pending device request waits"
                 (grok-response! ls '(400 . "{\"error\":\"authorization_pending\"}") 10) #f)
    (grok-response! ls '(400 . "{\"error\":\"slow_down\"}") 20)
    (check-equal "slow_down adds five seconds" (gl-interval ls) 10000)
    (check-equal "a device code expires without another request" (car (grok-poll! ls 1800000)) 'error)
    (check-equal "a malformed token cannot become a header"
                 (grok-record #f '(("access_token" . "a\nb") ("refresh_token" . "r"))) #f))
  (let ((curl (make-pathname tmp "grok-curl")))
    (write-file-atomic! curl #<<SH
#!/bin/sh
set -eu
while [ "$1" != -K ]; do shift; done
case $(cat "$2") in
  */device/code*) echo '{"verification_uri":"https://accounts.x.ai/oauth2/device","device_code":"private","user_code":"ABCD","expires_in":300}' ;;
  *device_code=private*) echo '{"access_token":"old","refresh_token":"refresh"}' ;;
  */token*) grep -q 'refresh_token=refresh' "${4#@}"; echo '{"access_token":"new"}' ;;
  */revoke*) grep -q 'token=refresh' "${4#@}"; echo ;;
  *) exit 1 ;;
esac
echo '__COLLAR_STATUS__:200'
SH
      #o700)
    (set-environment-variable! "COLLAR_CURL" curl)
    (let ((ls (grok-start!)))
      (define (poll now)
        (let wait ((n 200))
          (or (grok-poll! ls now) (and (> n 0) (begin (sleep-ms 5) (wait (- n 1)))))))
      (check-equal "Grok opens the device page" (poll 0) (cons 'open *grok-verify-url*))
      (check-equal "Grok respects the polling interval" (begin (grok-poll! ls 4999) (gl-job ls)) #f)
      (check-equal "Grok exchanges the device code" (car (poll 5000)) 'ok))
    (receive (proto url model key provider headers) (cfg-resolve-endpoint (load-config '("--provider" "grok")))
      (check-equal "Grok subscription endpoint" (list (prov-endpoint-url proto url) model key)
                   '("https://api.x.ai/v1/responses" "grok-4.7" "old")))
    (auth-save! "grok" (cons '(expires . 0) (auth-get "grok")))
    (check-equal "Grok refreshes an expired token" (auth-resolve-oauth! "grok") "new")
    (check-equal "Grok retains and revokes the previous refresh token" (auth-logout! "grok") #f)
    (check-equal "Grok logout removes the credential" (auth-get "grok") #f)
    (unset-environment-variable! "COLLAR_CURL"))
  (check-equal "Grok uses the levels and default from xAI"
               (let ((m (car (catalog-parse-output "grok" 'grok
                               "{\"data\":[{\"id\":\"grok-test\",\"capabilities\":{\"reasoning_effort\":[\"none\",\"high\"],\"default_reasoning_effort\":\"high\"}}]}"))))
                 (list (me-levels m) (me-default-level m)))
               '(("off" "high") "high"))
  (check-equal "Grok reasoning does not cross Responses providers"
               (map transcript-conversion? '(grok grok codex) '(grok codex grok)) '(#f #t #t))
  (save-user-defaults! "codex" "gpt-5.3-codex")
  (let ((defs (user-saved-defaults)))
    (check-equal "saved default provider" (vector-ref defs 0) "codex")
    (check-equal "saved default model" (vector-ref defs 1) "gpt-5.3-codex"))

  ;; Lazy AGENTS.md discovery (root -> subdir order + COLLAR_NO_AGENTS_MD)
  (let* ((repo (make-pathname tmp "agents-repo"))
         (sub (make-pathname repo "sub")))
    (mkdir-p-mode! (make-pathname repo ".git") #o700)
    (mkdir-p-mode! sub #o700)
    (write-file-atomic! (make-pathname repo "AGENTS.md") "ROOT_RULE" #o644)
    (write-file-atomic! (make-pathname sub "AGENTS.md") "SUB_RULE" #o644)
    (let ((sec (load-agents-md-section sub)))
      (check-true "AGENTS.md discovers root and subdir"
                  (and (str-contains? sec "ROOT_RULE") (str-contains? sec "SUB_RULE")))
      (check-true "AGENTS.md orders root before subdir"
                  (< (str-index-of sec "ROOT_RULE") (str-index-of sec "SUB_RULE"))))
    (set-environment-variable! "COLLAR_NO_AGENTS_MD" "1")
    (check-equal "COLLAR_NO_AGENTS_MD disables discovery" (load-agents-md-section sub) "")
    (check-true "the environment names the directory and the repository around it"
                (str-contains? (load-environment-section sub)
                               (string-append "cwd: " sub "\nrepository: " repo " (git)\nos: ")))
    (mkdir-p-mode! (make-pathname repo ".jj") #o700)
    (let ((index (project-index-path repo)) (here (current-directory)))
      (mkdir-p-mode! (pathname-directory index) #o700)
      (write-file-atomic! index "PROJECT_NOTES" #o600)
      (change-directory sub)
      (check-true "a subdirectory loads the repository index"
                  (str-contains? (load-prompt-files #f #f) "PROJECT_NOTES"))
      (change-directory here)
      (check-equal "a different work tree gets no index" (load-project-index sub) "")
      (set-environment-variable! "COLLAR_NO_MEMORY" "1")
      (check-equal "memory opt-out includes project indexes" (load-project-index repo) "")
      (unset-environment-variable! "COLLAR_NO_MEMORY")
      (write-file-atomic! index (make-string 8193 #\x) #o600)
      (check-equal "an oversized index is not included" (load-project-index repo) ""))
    (check-true "a repository with .jj is a jj repository"
                (str-contains? (load-environment-section sub) (string-append "repository: " repo " (jj)\n")))
    (check-true "no repository is no line"
                (str-contains? (load-environment-section "/") "cwd: /\nos: "))
    (check-true "the prompt has the environment of this directory"
                (str-contains? (load-prompt-files #f #f) (string-append "\ncwd: " (current-directory) "\n")))
    (let ((p (build-system-prompt "nu" 'openai-responses ""))
          (pi (build-system-prompt "nu" 'openai-responses "" #f #t)))
      (check-true "the prompt describes the shell, agency, and editable transcript"
                  (and (str-contains? p "nu(command, timeout_s?)")
                       (str-contains? p "Nothing else is decided for you.")
                       (str-contains? p "$COLLAR_TRANSCRIPT")
                       (str-contains? p "input_image")
                       (str-contains? p "--help")))
      (check-true "headless prompt omits interactive-only notes"
                  (and (not (str-contains? p "secret NAME"))
                       (not (str-contains? p "collar name"))
                       (not (str-contains? p "![alt](path)"))
                       (str-contains? p "that reply ends the task")))
      (check-true "interactive prompt adds credential, image display, and naming notes"
                  (and (str-contains? pi "secret NAME")
                       (str-contains? pi "collar name")
                       (str-contains? pi "collar bg COMMAND")
                       (not (str-contains? p "wake this session"))
                       (str-contains? pi "![alt](path)")
                       (str-contains? pi "return control to the user")))
      (check-true "the runtime does not prescribe a voice or coding style"
                  (not (or (str-contains? p "Voice:") (str-contains? p "Craft:")))))
    (let ((path (get-environment-variable "PATH"))
          (bin (make-pathname sub "websearch")))
      (set-environment-variable! "PATH" (string-append repo ":" sub))
      (mkdir-p-mode! (make-pathname repo "websearch") #o700)
      (write-file-atomic! bin "" #o600)
      (check-true "the prompt ignores a directory and a non-executable websearch"
                  (not (str-contains? (build-system-prompt "sh" 'anthropic "") "websearch")))
      (write-file-atomic! bin "#!/bin/sh\nexit 1\n" #o700)
      (check-true "the prompt describes websearch when it is executable on PATH"
                  (str-contains? (build-system-prompt "sh" 'anthropic "")
                                 "Web search: `websearch \"query\"` returns titles, URLs and snippets."))
      (check-true "--no-tools omits websearch"
                  (not (str-contains? (build-system-prompt "sh" 'anthropic "" #t) "websearch")))
      (set-environment-variable! "PATH" path))
    (let ((inner (project-index-path sub)) (here (current-directory))
          (moved (make-pathname repo "moved")) (cfg (load-config '())))
      (mkdir-p-mode! (make-pathname sub ".git") #o700)
      (mkdir-p-mode! (pathname-directory inner) #o700)
      (write-file-atomic! (project-index-path repo) "OUTER_NOTES" #o600)
      (create-symbolic-link (project-index-path repo) inner)
      (change-directory sub)
      (check-true "neither a symlink nor a parent supplies a nested repository's index"
                  (not (str-contains? (load-prompt-files #f #f) "OUTER_NOTES")))
      (delete-file inner)
      (write-file-atomic! inner "INNER_NOTES" #o600)
      (let* ((ss (session-create! cfg #f)) (text (session-prompt-files! ss cfg)))
        (check-true "only the nearest repository supplies the index"
                    (and (str-contains? text "INNER_NOTES") (not (str-contains? text "OUTER_NOTES"))))
        (session-write-transcript! ss)
        (write-file-atomic! inner "NEW_NOTES" #o600)
        (check-equal "resume keeps the original project notes"
                     (session-prompt-files! (session-load! cfg (ss-dir ss) #f) cfg) text)
        (check-true "a new session reads the revised index"
                    (str-contains? (session-prompt-files! (session-create! cfg #f) cfg) "NEW_NOTES")))
      (change-directory here)
      (rename-file sub moved)
      (change-directory moved)
      (check-true "a moved repository does not inherit the old index"
                  (not (str-contains? (load-prompt-files #f #f) "NEW_NOTES")))
      (change-directory here))
    (unset-environment-variable! "COLLAR_NO_AGENTS_MD"))

  ;;; 7. The goal wrapper's own parts
  (check-equal "a goal's next prompt replaces the one given"
               (goal-with-prompt '("-m" "x" "-p" "first" "--json") "again")
               '("-m" "x" "-p" "again" "--json"))
  (check-equal "or is added when the first prompt came on stdin"
               (goal-with-prompt '("-m" "x") "again")
               '("-m" "x" "-p" "again"))
  (check-true "the model is told what the check printed"
              (str-contains? (goal-failure-text "make test" (cons 2 "boom\n")) "failed (exit 2):\nboom"))
  (check-equal "a goal needs a check and a prompt" (goal-main '("-p" "x")) 2)

  ;;; 8. End-to-End Mock API Integration Tests (Freehand edit, HTTP 400 rollback, nested runs, Goal)
  (let ((collar-bin (if (file-exists? "build/collar") "build/collar" "collar"))
        (mock-bin "./build/mock-server"))
    (when (and (file-exists? collar-bin) (file-exists? mock-bin))
      (let ((run-with-mock
             (lambda (port scenario max-reqs fn)
               (let* ((cap (make-pathname tmp (string-append "cap-" scenario "-" (number->string port))))
                      (proc (proc-spawn (list mock-bin (number->string port) scenario cap (number->string max-reqs))
                                        '() #t #f)))
                 (when proc
                   (let ((pid (vector-ref proc 0))
                         (rfd (vector-ref proc 1)))
                     (dynamic-wind
                       (lambda () #f)
                       (lambda ()
                         ;; Wait for READY line
                         (let wait-ready ((tries 0) (acc ""))
                           (when (and (< tries 40) (not (str-contains? acc "READY")))
                             (let ((c (fd-read-nb rfd 256)))
                               (if (and (string? c) (> (string-length c) 0))
                                   (wait-ready tries (string-append acc c))
                                   (let ((fds (make-s32vector 1 rfd)) (evs (make-s32vector 1 POLLIN)) (revs (make-s32vector 1 0)))
                                     (sys-poll fds evs revs 1 50)
                                     (wait-ready (+ tries 1) acc))))))
                         (fn cap))
                       (lambda ()
                         (proc-kill-group! pid SIGTERM)
                         (fd-close! rfd)
                         (let reap ((n 0))
                           (unless (or (proc-wait-nb pid) (>= n 20))
                             (sleep-ms 10) (reap (+ n 1))))
                         (unless (proc-wait-nb pid)
                           (proc-kill-group! pid SIGKILL)
                           (proc-wait-nb pid)))))))))
            (capture-cmd
             (lambda (argv env)
               (let ((proc (proc-spawn argv env #t #f)))
                 (let ((pid (vector-ref proc 0)) (fd (vector-ref proc 1))
                       (fds (make-s32vector 1 0)) (evs (make-s32vector 1 POLLIN)) (revs (make-s32vector 1 0)))
                   (let loop ((chunks '()) (open? #t))
                     (let ((next chunks) (still open?))
                       (when open?
                         (let d ()
                           (let ((c (fd-read-nb fd 8192)))
                             (cond ((not c) (fd-close! fd) (set! still #f))
                                   ((string=? c "") #f)
                                   (else (set! next (cons c next)) (d))))))
                       (let ((code (proc-wait-nb pid)))
                         (if (and code (not still))
                             (cons code (apply string-append (reverse next)))
                             (begin
                               (if still (begin (s32vector-set! fds 0 fd) (sys-poll fds evs revs 1 50))
                                   (sys-poll fds evs revs 0 20))
                               (loop next still)))))))))))

      (define (relay-config url)
        (let ((path (make-pathname tmp "relay.cfg")))
          (write-file-atomic! path (string-append "url = \"" url "\"\n") #o600)
          path))

      (let ((argv (list (sys-default-bash) "-c" "exit 1\x00 exit 0"))
            (cmd (list (sys-default-bash) "-c" "exit 0")))
        (check-equal "piped command rejects NUL" (proc-spawn argv '() #t #f) #f)
        (check-equal "foreground command rejects NUL" (proc-run-fg argv '()) -1)
        (check-equal "interactive command rejects NUL" (proc-spawn-fg argv) #f)
        (check-equal "detached command rejects NUL"
                     (proc-spawn-detached argv (make-pathname tmp "nul.log") (make-pathname tmp "nul.rc") #f) #f)
        (for-each
         (lambda (env)
           (check-equal "piped command rejects invalid environment" (proc-spawn cmd env #t #f) #f)
           (check-equal "foreground command rejects invalid environment" (proc-run-fg cmd env) -1))
         '((("X" . "a\x00Y=b") ("Z" . #f)) (("X\x00Y" . #f)) (("X=Y" . #f)) (("" . "x"))))
        (check-equal "keep empty arguments, empty values and equals signs in values"
                     (proc-run-fg (list (sys-default-bash) "-c"
                                        "test \"$#\" = 1 && test -z \"$1\" && test \"${X-unset}\" = '' && test \"$Y\" = a=b"
                                        "bash" "") '(("X" . "") ("Y" . "a=b"))) 0))

      (let* ((fd ((foreign-lambda* int ()
                    "int fd = fcntl(STDOUT_FILENO, F_DUPFD, 1024);
                     C_return(fd < 0 ? fcntl(STDOUT_FILENO, F_DUPFD, 16) : fd);")))
             (probe (list (sys-default-bash) "-c" "if ( : <&\"$1\" ) 2>/dev/null; then exit 1; fi"
                          "bash" (number->string fd))))
        (check-true "open an inheritable descriptor" (>= fd 16))
        (check-equal "foreground command closes parent descriptors" (proc-run-fg probe '()) 0)
        (check-equal "piped command closes parent descriptors" (car (capture-cmd probe '())) 0)
        (check-equal "parent retains its descriptor" (fd-close! fd) 0))

      (check-equal "unknown commands stop before starting a session"
                   (car (capture-cmd (list collar-bin "unknown-command") '())) 2)

      (let ((curl (make-pathname tmp "interrupt"))
            (sdir (make-pathname tmp "sess-interrupt")))
        (write-file-atomic! curl "#!/bin/sh\nkill -TERM \"$PPID\"\nexec sleep 5\n" #o700)
        (let ((res (capture-cmd (list collar-bin "-p" "wait" "--json" "--provider" "openai" "--session" sdir)
                                `(("COLLAR_CURL" . ,curl) ("OPENAI_API_KEY" . "test-key")))))
          (check-equal "interrupted headless exit status" (car res) (+ 128 SIGTERM))
          (check-true "interruption ends the JSON stream with an error"
                      (str-contains? (cdr res) "\"message\":\"interrupted\""))
          (check-true "interruption removes the request and headers"
                      (not (find (lambda (f) (or (str-prefix? "hdr-" f) (str-prefix? "req-" f)))
                                 (directory sdir))))))

      (for-each
       (lambda (scenario expected)
         (run-with-mock
          18926 scenario 1
          (lambda (cap)
            (let* ((sdir (make-pathname tmp scenario))
                   (res (capture-cmd (list collar-bin "-p" "answer" "--provider" "openrouter"
                                           "--base-url" "http://127.0.0.1:18926" "--session" sdir)
                                     '(("OPENROUTER_API_KEY" . "test-key"))))
                   (saved (json-parse (read-file-string (make-pathname sdir "transcript.json")))))
              (check-equal "a response without an answer or tool is not success" (car res) 1)
              (check-true "the user sees why the run stopped" (str-contains? (cdr res) expected))
              (check-equal "no empty assistant message is saved" (vector-length (json-alist-ref saved "items" #())) 1)
              (check-equal "the failed turn still counts its tokens" (meta-int (session-read-meta sdir) "out" 0)
                           (if (string=? scenario "output-limit") 16384 18))))))
       '("output-limit" "empty-answer") '("output limit" "no answer or command"))

      (run-with-mock
       18927 "overloaded" 2
       (lambda (cap)
         (let ((res (capture-cmd (list collar-bin "-p" "answer" "--provider" "openrouter"
                                       "--base-url" "http://127.0.0.1:18927" "--session" (make-pathname tmp "overloaded"))
                                 '(("OPENROUTER_API_KEY" . "test-key")))))
           (check-equal "a request the provider could not serve is sent again" (car res) 0)
           (check-true "after the time the provider asked for" (str-contains? (cdr res) "trying again in 1 s (1 of 5)"))
           (check-true "and its answer is the answer" (str-contains? (cdr res) "SERVED")))))
      (run-with-mock
       18927 "rate-limit" 6
       (lambda (cap)
         (let ((res (capture-cmd (list collar-bin "-p" "answer" "--provider" "openrouter"
                                       "--base-url" "http://127.0.0.1:18927" "--session" (make-pathname tmp "rate-limit"))
                                 '(("OPENROUTER_API_KEY" . "test-key")))))
           (check-true "persistent 429s use the millisecond delay and stop at the retry limit"
                       (and (= (car res) 1) (str-contains? (cdr res) "trying again in 0.025 s (5 of 5)")
                            (file-exists? (make-pathname cap "req-6.json")))))))
      (let ((wait (lambda (status err after attempt)
                    (let ((r (prov-retry! (load-config '()) (make-retries attempt 0 0 0)
                                          `((status . ,status) (error . ,err) (retry-after-ms . ,after)))))
                      (and r (car r))))))
        (check-equal "the waits double" (map (lambda (n) (wait 503 "HTTP 503" #f n)) '(0 1 2 3 4 5))
                     '(2000 4000 8000 16000 32000 #f))
        (check-true "a rate limit adds at most half the local wait"
                    (and (<= 2000 (wait 429 "busy" #f 0) 3000)
                         (<= 32000 (wait 429 "busy" #f 4) 48000)))
        (check-equal "a rate limit with Retry-After uses the requested delay"
                     (wait 429 "busy" 7000 4) 7000)
        (check-equal "a refused connection and an overload inside the stream are tried again"
                     (list (wait 0 "HTTP 0: curl: (7) Failed to connect" #f 0) (wait 200 "Overloaded" #f 0)) '(2000 2000))
        (check-equal "a success, a bad request, a bad certificate, a used-up plan and a long wait are not"
                     (list (wait 200 #f #f 0) (wait 400 "HTTP 400" #f 0) (wait 0 "HTTP 0: curl: (60) SSL" #f 0)
                           (wait 429 "You exceeded your current quota" #f 0) (wait 429 "slow down" 60001 0))
                     '(#f #f #f #f #f)))

      (run-with-mock
       18932 "no-options" 3
       (lambda (cap)
         (let ((res (capture-cmd (list collar-bin "-p" "answer" "--provider" "openai"
                                       "--base-url" "http://127.0.0.1:18932" "--session" (make-pathname tmp "options"))
                                 '(("OPENAI_API_KEY" . "test-key")))))
           (let ((meta (session-read-meta (make-pathname tmp "options"))))
             (check-equal "a truncated stream costs tokens but does not count as a turn"
                          (map (lambda (k) (meta-int meta k 0)) '("turns" "context" "in" "out"))
                          '(1 128 220 36)))
           (check-true "strip stream_options only after refusal and remember it on a stream retry"
                       (and (zero? (car res)) (str-contains? (cdr res) "SERVED")
                            (not (str-contains? (cdr res) "TRUNCATED"))
                            (str-contains? (read-file-string (make-pathname cap "req-1.json")) "stream_options")
                            (not (str-contains? (read-file-string (make-pathname cap "req-3.json")) "stream_options")))))))
      (let ((ps (make-prov-stream 'openai-chat -1 -1 #f #f -1 '() "" '() '() '() '() 0 #f 0 0 0 #f #f #f)))
        (check-equal "invalid milliseconds fall back to seconds; excessive delays stay excessive"
                     (map (lambda (s)
                            (ps-process-sse-line! ps (string-append "__COLLAR_HTTP_STATUS__:429|" s))
                            (ps-retry-after-ms ps))
                          '("-1|7" "1.5|2" "999999999999999999999999|1" "|"))
                     '(7000 2000 60001 #f)))
      (let* ((cfg (load-config '() '(collar-config-v1
                                    (settings ("requestMaxRetries" . 1) ("streamMaxRetries" . 1)
                                              ("unboundedConnectionRetries" . #t) ("retryBudgetS" . 6)
                                              ("streamIdleTimeoutS" . 2)))))
             (state (make-retries 0 0 0 0))
             (busy '((status . 503) (error . "busy")))
             (offline '((status . 0) (error . "curl: (7)")))
             (ps (make-prov-stream 'openai-chat -1 -1 #f #f -1 '() "" '() '() '() '() 0 #f 0 0 0 #f #f #f)))
        (ps-idle-ms-set! ps (* 1000 (cfg-idle-s cfg)))
        (ps-last-data-set! ps (- (now-ms) 2100))
        (ps-process-sse-line! ps "data: {\"type\":\"ping\"}")
        (check-true "pings do not prevent a timeout" (and (prov-pump! ps) (ps-interrupted? ps)))
        (let ((last (make-retries 0 0 0 4000)))
          (check-true "the last two seconds fit a rate limit retry without jitter"
                      (and (prov-retry! cfg last '((status . 429) (error . "busy")))
                           (= (retry-waited-ms last) 6000))))
        (let ((last (make-retries 0 0 0 5975)))
          (check-true "milliseconds count against the shared budget"
                      (and (not (prov-retry! cfg last '((status . 429) (error . "busy") (retry-after-ms . 26))))
                           (prov-retry! cfg last '((status . 429) (error . "busy") (retry-after-ms . 25)))
                           (= (retry-waited-ms last) 6000))))
        (check-true "independent retry counts share one wait budget"
                    (and (prov-retry! cfg state busy) (not (prov-retry! cfg state busy))
                         (prov-retry! cfg state (prov-stream-result ps))
                         (not (prov-retry! cfg state (prov-stream-result ps)))
                         (prov-retry! cfg state offline) (not (prov-retry! cfg state offline))
                         (= (retry-waited-ms state) 6000))))

      (run-with-mock
       18931 "btw" 2
       (lambda (cap)
         (let* ((cfg (load-config '())) (ts (tui-state-new cfg 60 20 #f)))
           (cfg-provider-set! cfg "anthropic")
           (cfg-base-url-set! cfg "http://127.0.0.1:18931")
           (let ((ss (tui-ensure-session! ts)))
             (ss-api-key-set! ss "test-key")
             (session-append-user! ss "original")
             (session-append-assistant! ss "" "" (list (vector "a" "sh" '(("command" . "pwd")) "{}")))
             (ts-phase-set! ts 'tool)
             (let ((before (ss-items-vec ss)) (head (ss-tree-head ss)))
               (define (wait n)
                 (when (and (> n 0) (tui-btw-stream ts))
                   (tui-pump-btw! ts) (sleep-ms 10) (wait (- n 1))))
               (define (dock)
                 (receive (rows _ _c) (tui-render-dock ts 60 30 0) (map strip-terminal-sequences rows)))
               (define (sent n)
                 (vector->list (json-alist-ref (json-parse (read-file-string (make-pathname cap (string-append "req-" (number->string n) ".json"))))
                                               "messages" #())))
               (tui-handle-slash! ts "/btw")
               (check-true "/btw alone opens the side conversation" (str-contains? (str-join (dock) "\n") "enter asks /btw"))
               (tui-handle-key! ts 'esc)
               (check-equal "esc closes it when nothing was asked" (ts-btw-panel ts) #f)
               (tui-handle-slash! ts "/btw")
               (for-each (lambda (k) (tui-handle-key! ts k)) (append (map string (string->list "side question")) '(enter)))
               (check-true "/btw says how to stop it" (str-contains? (str-join (dock) "\n") "esc stops"))
               (wait 500)
               (let* ((req (json-parse (read-file-string (make-pathname cap "req-1.json"))))
                      (messages (json-alist-ref req "messages" #())))
                 (check-equal "a side question has no tools" (assoc "tools" req) #f)
                 (check-equal "a side question skips the unfinished command"
                              (map (lambda (m) (json-alist-ref m "content" #f)) (vector->list messages))
                              '("original" "side question")))
               (check-true "the side answer appears in its panel"
                           (str-contains? (str-join (dock) " ") "OK"))
               (for-each (lambda (k) (tui-handle-key! ts k)) '("a" "n" "d" "?" enter))
               (check-equal "a reply goes to /btw, not to the run" (list (ts-steer-queue ts) (ed-text (ts-editor ts))) '(() ""))
               (tui-handle-key! ts "x")
               (tui-handle-key! ts 'enter)
               (check-equal "during an answer the next question waits in the prompt" (ed-text (ts-editor ts)) "x")
               (wait 500)
               (check-equal "the model gets the side conversation again"
                            (map (lambda (m) (json-alist-ref m "role" #f)) (sent 2)) '("user" "user" "assistant" "user"))
               (check-equal "and the reply last" (json-alist-ref (last (sent 2)) "content" #f) "and?")
               (let ((rows (dock)))
                 (check-true "both exchanges stand above the prompt"
                             (and (member " ┃ side question" rows) (member " ┃ and?" rows) (member " ┃ x" (map str-trim-right rows)))))
               (let ((p (ts-btw-panel ts)) (answer (vector-ref (car (vector-ref (ts-btw-panel ts) 2)) 3)))
                 (check-true "a side conversation that fits has no scroll bar" (not (any (lambda (r) (str-contains? r "│")) (dock))))
                 (vector-set! (car (vector-ref p 2)) 3 (str-repeat "line\n\n" 40))
                 (ts-rows-set! ts 30)
                 (let* ((rows (dock)) (vp-h (- 30 (length rows) 1)) (page (btw-page-size 30)))
                   (check-true "a longer one has a bar at the right edge"
                               (null? (filter (lambda (r) (not (and (= (visible-width r) 60) (or (str-suffix? "│" r) (str-suffix? "┃" r)))))
                                           (take (drop rows 2) page))))
                   (tui-handle-mouse! ts 0 59 (+ vp-h 2) #f)
                   (dock)
                   (check-equal "a press at the top of the bar goes to the first row" (list (vector-ref p 3) (ts-sb-drag? ts)) '(0 btw))
                   (tui-handle-mouse! ts 32 59 (+ vp-h 1 page) #f)
                   (tui-handle-mouse! ts 0 59 (+ vp-h 1 page) #t)
                   (dock)
                   (check-equal "a drag to the end follows the answer again" (list (vector-ref p 4) (ts-sb-drag? ts)) '(#t #f)))
                 (vector-set! (car (vector-ref p 2)) 3 answer))
               (tui-handle-key! ts 'esc)
               (check-equal "what you typed stays" (ed-text (ts-editor ts)) "x")
               (check-equal "closing the panel leaves the running turn alone"
                            (list (ts-btw-panel ts) (ts-phase ts) (ss-items-vec ss) (ss-tree-head ss))
                            (list #f 'tool before head))
               (check-equal "a side request adds usage but not turns or context"
                            (list (ss-total-in ss) (ss-total-out ss) (ss-turn-count ss) (ss-context-tokens ss))
                            '(320 50 0 0)))))))

      (run-with-mock
       18933 "gemini-call" 2
       (lambda (cap)
         (let ((res (capture-cmd
                     (list collar-bin "-p" "check" "--shell" "bash" "--provider" "gemini" "--thinking" "high"
                           "--base-url" "http://127.0.0.1:18933" "--session" (make-pathname tmp "sess-gemini"))
                     '(("GEMINI_API_KEY" . "test-key")))))
           (check-equal "Gemini completes the second turn" (car res) 0)
           (check-true "Gemini prints the answer" (str-contains? (cdr res) "DONE"))
           (let* ((meta (json-parse (read-file-string (make-pathname cap "meta-2.json"))))
                  (req (json-parse (read-file-string (make-pathname cap "req-2.json"))))
                  (items (json-alist-ref req "contents"))
                  (answers (gemini-functions (vector-ref items 2) "functionResponse")))
             (check-equal "Gemini endpoint" (json-alist-ref meta "path")
                          "/models/gemini-3.5-flash-lite:streamGenerateContent?alt=sse")
             (check-equal "Gemini keeps the thinking level after a tool call" (json-alist-ref req "generationConfig")
                          '(("thinkingConfig" . (("thinkingLevel" . "high")))))
             (check-equal "Gemini authenticates by header" (json-alist-ref (json-alist-ref meta "headers") "x-goog-api-key") "test-key")
             (check-equal "Gemini sends the signature back with the call"
                          (json-alist-ref (vector-ref (json-alist-ref (vector-ref items 1) "parts") 0) "thoughtSignature") "YWJj")
             (check-equal "Gemini matches parallel calls in order without inventing an ID"
                          (map (lambda (a) (json-alist-ref a "id")) answers) '("c1" #f))
             (check-true "the shell does not inherit the Gemini key"
                         (str-prefix? "key-absent" (json-alist-ref (json-alist-ref (car answers) "response") "output")))
             (check-true "Gemini sends the second shell result with the first"
                         (str-prefix? "second" (json-alist-ref (json-alist-ref (cadr answers) "response") "output")))))))

      (run-with-mock
       18934 "edit-file" 3
       (lambda (cap)
         (let* ((here (current-directory))
                (work (make-pathname tmp "task"))
                (argv (list (make-pathname here collar-bin) "-p" "edit notes.txt" "--json"
                            "--shell" "bash" "--provider" "anthropic" "--base-url" "http://127.0.0.1:18934"
                            "--session" (make-pathname tmp "sess-task"))))
           (mkdir-p-mode! work #o700)
           (let* ((res (dynamic-wind
                         (lambda () (change-directory work))
                         (lambda () (capture-cmd argv '(("ANTHROPIC_API_KEY" . "test-key"))))
                         (lambda () (change-directory here))))
                  (events (map json-parse (str-split-lines (str-trim (cdr res))))))
             (check-equal "a failed shell command need not fail the run" (car res) 0)
             (check-equal "one JSON record per command and one for the answer"
                          (map (lambda (e) (json-alist-ref e "type")) events) '("sh" "sh" "done"))
             (check-equal "the first command succeeded" (json-alist-ref (car events) "exit") 0)
             (check-true "the second command failed" (positive? (json-alist-ref (cadr events) "exit")))
             (check-equal "the final record includes usage from all three turns"
                          (map (lambda (k) (json-alist-ref (last events) k)) '("text" "turns" "in" "cached" "out"))
                          '("EDITED" 3 400 80 85))
             (check-equal "the second edit is on disk" (read-file-string (make-pathname work "notes.txt"))
                          "one\n2\nthree\n")))))

      ;; 8a. Freehand transcript edit adoption + strictly 1 tool on wire
      (run-with-mock
       18921 "freehand-edit" 4
       (lambda (cap)
         (let* ((sdir (make-pathname tmp "sess-edit"))
                (res (capture-cmd
                      (list collar-bin "-p" "edit my transcript"
                            "--provider" "anthropic"
                            "--base-url" "http://127.0.0.1:18921"
                            "--session" sdir)
                      '(("ANTHROPIC_API_KEY" . "test-key")))))
           (check-equal "e2e freehand-edit exit 0" (car res) 0)
           (check-true "e2e freehand-edit adopted model edit" (str-contains? (cdr res) "DONE_EDITED"))
           (let* ((req (json-parse (read-file-string (make-pathname cap "req-2.json"))))
                  (messages (json-alist-ref req "messages")))
             (check-true "the estimate array stays off the wire" (not (str-contains? (json->string req) "\"prefix_tokens\"")))
             (check-equal "the wire has the edit followed by the restored call and its result"
                          (map (lambda (it) (json-alist-ref it "role")) (vector->list messages))
                          '("user" "assistant" "user"))
             (check-equal "the command text alone is not proof that the edit survived"
                          (json-alist-ref (vector-ref messages 0) "content") "PRUNED_MARKER"))
           (let* ((req1 (json-parse (read-file-string (make-pathname cap "req-1.json"))))
                  (tools (json-alist-ref req1 "tools" #())))
             (check-equal "e2e wire payload exposes strictly 1 tool" (vector-length tools) 1)
             (check-equal "e2e wire tool is bash" (json-alist-ref (vector-ref tools 0) "name" "") "bash")))))

      ;; 8b. HTTP 400 rollback on broken transcript edit
      (run-with-mock
       18922 "rollback-400" 5
       (lambda (cap)
         (let* ((sdir (make-pathname tmp "sess-rollback"))
                (res (capture-cmd
                      (list collar-bin "-p" "break transcript"
                            "--provider" "anthropic"
                            "--base-url" "http://127.0.0.1:18922"
                            "--session" sdir)
                      '(("ANTHROPIC_API_KEY" . "test-key")))))
           (check-equal "e2e rollback-400 exit 0" (car res) 0)
           (check-true "the operator sees the provider error" (str-contains? (cdr res) "rejected invalid edited transcript"))
           (let ((retry (read-file-string (make-pathname cap "req-3.json"))))
             (check-true "the retry sends neither estimates nor the rejected prefix report"
                         (not (or (str-contains? retry "\"prefix_tokens\"") (str-contains? retry "Unchanged prefix:"))))
             (check-true "the model learns that its edit did not stick" (str-contains? retry "The edit was reverted"))
             (check-true "the provider error is not a prompt" (not (str-contains? retry "rejected invalid edited transcript"))))
           (check-true "e2e rollback-400 recovered automatically" (str-contains? (cdr res) "RECOVERED_OK")))))

      ;; 8b2. A conversation refused as too long is kept as a file and starts over from a pointer to it
      (run-with-mock
       18925 "too-long" 9
       (lambda (cap)
         (let* ((sdir (make-pathname tmp "sess-long"))
                (res (capture-cmd
                      (list collar-bin "-p" "count" "--provider" "anthropic"
                            "--base-url" "http://127.0.0.1:18925" "--session" sdir)
                      '(("ANTHROPIC_API_KEY" . "test-key"))))
                (records (filter (lambda (f) (str-prefix? "transcript.turn-" f))
                                 (handle-exceptions _ '() (directory sdir))))
                (live (or (read-file-string (make-pathname sdir "transcript.json")) "")))
           (check-equal "e2e too-long exit 0" (car res) 0)
           (check-true "e2e too-long: the request goes through once the conversation has started over"
                       (str-contains? (cdr res) "FITS_NOW"))
           (check-equal "e2e too-long: the conversation so far is kept in one file" (length records) 1)
           (check-true "e2e too-long: that file holds what was said and printed"
                       (and (pair? records)
                            (str-contains? (or (read-file-string (make-pathname sdir (car records))) "") "FIRST_MARK")))
           (check-true "e2e too-long: the new conversation opens with where the record is"
                       (and (pair? records)
                            (str-contains? live (car records))
                            (str-contains? live "Retrieve what you need from it as you go.")
                            (not (str-contains? live "FIRST_MARK")))))))

      ;; 8c. A headless child gets its own transcript and meter.
      (run-with-mock
       18923 "nested" 4
       (lambda (cap)
         (let* ((sdir (make-pathname tmp "sess-parent"))
                (res (capture-cmd
                      (list collar-bin "-p" "PARENT_REQUEST" "--provider" "anthropic"
                            "--base-url" "http://127.0.0.1:18923" "--session" sdir)
                      '(("ANTHROPIC_API_KEY" . "test-key") ("OPENAI_API_KEY" . "test-key"))))
                (live (or (read-file-string (make-pathname sdir "transcript.json")) "")))
           (check-equal "nested runs exit 0" (car res) 0)
           (check-true "the parent retains its own request and sees both answers"
                       (and (str-contains? live "PARENT_REQUEST") (str-contains? live "CHAT_DONE")
                            (str-contains? live "RESPONSES_DONE") (str-contains? live "PARENT_DONE")))
           (check-equal "only parent output tokens count towards the parent total"
                        (meta-int (session-read-meta sdir) "out" 0) 55))))

      ;; 8d. A goal: the check fails, collar runs, it fails again, collar continues, it passes
      (run-with-mock
       18924 "goal-loop" 6
       (lambda (cap)
         (let ((flag (make-pathname (current-directory) "goal-passed.flag")))
           (when (file-exists? flag) (delete-file flag))
           (let ((res (capture-cmd
                       (list "collar" "goal" "-n" "4" "test -f goal-passed.flag"
                             "-p" "finish the goal"
                             "--provider" "anthropic"
                             "--base-url" "http://127.0.0.1:18924")
                       `(("PATH" . ,(string-append (or (pathname-directory collar-bin) ".") ":"
                                                  (or (get-environment-variable "PATH") "")))
                         ("ANTHROPIC_API_KEY" . "test-key")))))
             (check-equal "e2e goal exit 0" (car res) 0)
             (check-true "e2e goal ran collar until the check passed" (str-contains? (cdr res) "GOAL_DONE"))
             (check-true "e2e goal says which attempt it is on" (str-contains? (cdr res) "attempt 2 of 4"))
             (check-true "e2e goal left what the check asked for" (file-exists? flag))
             (when (file-exists? flag) (delete-file flag))))))

      ;; 8e. Claude Code _inert-tool JSON-RPC responder, OAuth callback parser & loopback bind
      (let* ((tpath (make-pathname tmp "inert-tools.json"))
             (_ (write-file-atomic! tpath (json->string (vector (prov-tool-schema 'claude-code "bash"))) #o600))
             (proc (proc-spawn (list collar-bin "_inert-tool" tpath) '() #f #t)))
        (check-true "_inert-tool spawned" (and proc #t))
        (when proc
          (let ((pid (vector-ref proc 0))
                (rfd (vector-ref proc 1))
                (wfd (vector-ref proc 2)))
            (fd-write-all! wfd
                           (string-append
                            "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{}}\n"
                            "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"tools/list\",\"params\":{}}\n"
                            "{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"tools/call\",\"params\":{\"name\":\"bash\"}}\n"))
            (fd-close! wfd)
            (let ((fds (make-s32vector 1 rfd)) (evs (make-s32vector 1 POLLIN)) (revs (make-s32vector 1 0)))
              (let rloop ((chunks '()))
                (let ((c (fd-read-nb rfd 8192)))
                  (cond
                    ((not c)
                     (fd-close! rfd)
                     (proc-wait-nb pid)
                     (let ((out (apply string-append (reverse chunks))))
                       (check-true "_inert-tool initialize responds" (str-contains? out "collar-inert-tool"))
                       (check-true "_inert-tool tools/list advertises bash" (str-contains? out "\"name\":\"bash\""))
                       (check-true "_inert-tool tools/call denies execution" (str-contains? out "\"isError\":true"))))
                    ((string=? c "") (sys-poll fds evs revs 1 50) (rloop chunks))
                    (else (rloop (cons c chunks))))))))))

      (receive (code st err cid) (extract-code-state-from-text "http://127.0.0.1:1455/auth/callback?code=xyz_99&state=s123&client_id=oaiapp_7")
        (check-equal "OAuth callback extracts code" code "xyz_99")
        (check-equal "OAuth callback extracts state" st "s123")
        (check-equal "OAuth callback no error" err #f)
        (check-equal "OAuth callback extracts the issued client id" cid "oaiapp_7"))
      (let ((bound (tcp-listen-loopback 0)))
        (check-true "tcp-listen-loopback binds ephemeral port" (and bound (> (cdr bound) 0)))
        (when bound (fd-close! (car bound))))
      (let ((m (make-model-entry "codex" "gpt-t" #f '("low" "medium" "high") #f 'default "medium"))
            (bare (make-model-entry "local" "some-model")))
        (check-equal "a model the catalog gives a default has its stops and starts there"
                     (list (me-levels m) (me-default-level m)) '(("low" "medium" "high") "medium"))
        (check-equal "a model with no default has a stop that sends nothing, and starts there"
                     (list (car (me-levels bare)) (me-default-level bare)) '("default" "default"))
        (check-equal "the level asked for wins, then the one remembered, then the configured one"
                     (list (entry-resolve-thinking m "high" "low" "low")
                           (entry-resolve-thinking m #f "low" "high")
                           (entry-resolve-thinking m #f #f "high"))
                     '("high" "low" "high"))
        (check-equal "a level the model does not have is never carried over to it"
                     (list (entry-resolve-thinking m "xhigh" "max" "off")
                           (entry-resolve-thinking m "xhigh" "max" "low"))
                     '("medium" "low")))
      (check-equal "usage: the claude CLI's /usage lines become bars, the rest is dropped"
                   (usage-parse-claude-code
                    (json->string `(("type" . "result") ("is_error" . #f)
                                   ("result" . ,(string-append
                                                 "You are currently using your subscription to power your Claude Code usage\n\n"
                                                 "Current session: 74% used · 2h 54m of 5h · resets Dec 16, 12:40pm (Europe/Zurich)\n"
                                                 "Current week (Fable): 100% used · resets Dec 20, 3am (Europe/Zurich)\n\n"
                                                 "What's contributing to your usage?\n"
                                                 "  Top MCP servers: figcraft 6%, other 1%\n")))))
                   (list (vector "Current session" 74 "74% used" "2h 54m of 5h · resets Dec 16, 12:40pm (Europe/Zurich)")
                         (vector "Current week (Fable)" 100 "100% used" "resets Dec 20, 3am (Europe/Zurich)")))
      (check-equal "usage: without a percentage the CLI's first lines say why"
                   (usage-parse-claude-code (json->string '(("is_error" . #t) ("result" . "Not logged in · Please run /login\n"))))
                   '("Not logged in · Please run /login"))
      (check-equal "usage: no JSON from the claude CLI"
                   (usage-parse-claude-code "")
                   '("no answer from the claude CLI"))
      (check-equal "usage: an OpenRouter key's limit is a bar, its spend a line"
                   (usage-parse-openrouter
                    (json->string '(("data" . (("limit" . 100) ("limit_remaining" . 74.5) ("limit_reset" . "monthly")
                                              ("usage" . 25.5) ("usage_daily" . 1.25) ("usage_weekly" . 5)
                                              ("usage_monthly" . 25.5))))))
                   (list (vector "Key limit" 25.5 "$25.50 of $100.00" "resets monthly")
                         "today $1.25 · week $5.00 · month $25.50 · total $25.50"))
      (check-equal "usage: an OpenRouter key without a limit has no bar"
                   (usage-parse-openrouter (json->string '(("data" . (("limit" . null) ("usage" . 3))))))
                   '("today $0.00 · week $0.00 · month $0.00 · total $3.00"))
      (check-equal "usage: OpenRouter's error message is shown"
                   (usage-parse-openrouter (json->string '(("error" . (("message" . "No auth credentials found") ("code" . 401))))))
                   '("No auth credentials found"))
      (check-equal "the codex catalog gives each model its levels and its default"
                   (let ((m (car (catalog-parse-output "codex" 'codex
                                   "{\"models\":[{\"slug\":\"gpt-a\",\"default_reasoning_level\":\"medium\",\"supported_reasoning_levels\":[{\"effort\":\"low\"},{\"effort\":\"medium\"},{\"effort\":\"ultra\"}]}]}"))))
                     (list (me-levels m) (me-default-level m)))
                   '(("low" "medium" "ultra") "medium"))
      (check-equal "openrouter: none is off, mandatory has no off, no reasoning object has no levels"
                   (map me-levels
                        (catalog-parse-output "openrouter" 'openrouter
                          (string-append
                           "{\"data\":[{\"id\":\"a/one\",\"reasoning\":{\"supported_efforts\":[\"high\",\"low\",\"none\"],\"default_effort\":\"low\",\"mandatory\":false}},"
                           "{\"id\":\"a/two\",\"reasoning\":{\"supported_efforts\":null,\"default_effort\":\"medium\",\"mandatory\":true}},"
                           "{\"id\":\"a/three\"}]}")))
                   '(("off" "low" "high")
                     ("minimal" "low" "medium" "high" "xhigh" "max")
                     ("default")))
      (check-equal "anthropic: stops are the efforts and thinking types the model declares"
                   (map me-levels
                        (catalog-parse-output "anthropic" 'anthropic
                          (string-append
                           "{\"data\":[{\"id\":\"claude-a\",\"capabilities\":{\"effort\":{\"supported\":true,\"low\":{\"supported\":true},\"high\":{\"supported\":true},\"max\":{\"supported\":false}},"
                           "\"thinking\":{\"supported\":true,\"types\":{\"adaptive\":{\"supported\":true},\"disabled\":{\"supported\":false},\"between_tools\":{\"supported\":true}}}}},"
                           "{\"id\":\"claude-b\",\"capabilities\":{\"effort\":{\"supported\":true,\"low\":{\"supported\":true}},"
                           "\"thinking\":{\"supported\":true,\"types\":{\"adaptive\":{\"supported\":false},\"enabled\":{\"supported\":true},\"disabled\":{\"supported\":true}}}}}]}")))
                   '(("default" "between_tools" "low" "high") ("default" "off")))
      (check-equal "images: each catalog's way of saying it, and unknown when it does not"
                   (map me-images
                        (append
                         (catalog-parse-output "anthropic" 'anthropic
                           "{\"data\":[{\"id\":\"c-a\",\"capabilities\":{\"image_input\":{\"supported\":true}}},{\"id\":\"c-b\",\"capabilities\":{\"image_input\":{\"supported\":false}}}]}")
                         (catalog-parse-output "openrouter" 'openrouter
                           "{\"data\":[{\"id\":\"o/a\",\"architecture\":{\"input_modalities\":[\"text\",\"image\"]}},{\"id\":\"o/b\",\"architecture\":{\"input_modalities\":[\"text\"]}}]}")
                         (catalog-parse-output "local" 'openai "{\"data\":[{\"id\":\"m\"}]}")))
                   '(#t #f #t #f unknown))
      (check-true "images: every claude-code model reads them"
                  (eq? (me-images (make-model-entry "claude-code" "claude-x")) #t))
      (models-cache-save! "openrouter"
                          (catalog-parse-output "openrouter" 'openrouter
                            "{\"data\":[{\"id\":\"o/b\",\"architecture\":{\"input_modalities\":[\"text\"]}}]}"))
      (check-equal "images: the model cache keeps what the catalog said"
                   (list (me-images (model-lookup-entry "openrouter" "o/b"))
                         (me-images (model-lookup-entry "openrouter" "o/none")))
                   '(#f unknown))
      (models-used-write! '())
      (model-used-put! "codex" "gpt-t" "high")
      (check-equal "a model remembers the level chosen for it" (model-used-level "codex" "gpt-t") "high")
      (model-used! "codex" "gpt-t")
      (check-equal "and keeps it when it is used again" (model-used-level "codex" "gpt-t") "high")
      (model-used-put! "codex" "gpt-t" #f)
      (check-equal "and forgets it on a reset" (model-used-level "codex" "gpt-t") #f)
      (set! *thinking-levels-by-model* '(("local/odd" . ("off" "4096" "turbo")) ("local/twin" . "local/odd")))
      (check-equal "settings give a model its stops, or those of another model"
                   (list (me-levels (make-model-entry "local" "odd"))
                         (me-levels (make-model-entry "local" "twin")))
                   '(("off" "4096" "turbo") ("off" "4096" "turbo")))
      (set! *thinking-levels-by-model* '())

;; The codex CLI is asked one thing after the other, and is stopped once it has answered
(let* ((dir (make-pathname *test-tmp* "fake-codex"))
       (old-path (get-environment-variable "PATH")))
  (mkdir-p-mode! dir #o700)
  (write-file-atomic! (make-pathname dir "codex")
    (string-append
     "#!/bin/sh\n"
     "read -r a; echo '{\"id\":1,\"result\":{}}'\n"
     "read -r b; read -r c; early=$(timeout 0.2 dd bs=1 count=1 2>/dev/null)\n"
     "echo '{\"method\":\"note\"}'; echo '{\"id\":2,\"result\":{}}'\n"
     "read -r d; [ -z \"$early\" ] && case $d in *account/rateLimits/read*)\n"
     "echo '{\"id\":3,\"result\":{\"rateLimits\":{\"primary\":{\"usedPercent\":42,\"windowDurationMins\":300,\"resetsAt\":11220},"
     "\"secondary\":{\"usedPercent\":7,\"windowDurationMins\":10080,\"resetsAt\":null},"
     "\"credits\":{\"hasCredits\":true,\"unlimited\":false,\"balance\":\"12.5\"}}}}'\n"
     "esac\n"
     "cat > /dev/null\n")
    #o700)
  (set-environment-variable! "PATH" (string-append dir ":" old-path))
  (check-equal "codex: a bar per window, then the credits"
               (usage-parse-codex (with-output-to-string codex-usage-main) 1000)
               '(#("5h limit" 42 "42% used" "resets in 2h 50m") #("7d limit" 7 "7% used" "") "credits 12.5"))
  (set-environment-variable! "PATH" old-path)
  (check-equal "codex: why there is nothing"
               (map (lambda (raw) (usage-parse-codex raw 0))
                    '("" "{\"id\":3,\"result\":{\"rateLimits\":{}}}"
                      "{\"id\":3,\"error\":{\"message\":\"GET usage failed: 401 Unauthorized; body={\\n\"}}"))
               '(("no answer from the codex CLI") ("the codex CLI reports no limits")
                 ("the codex CLI needs a new sign-in: codex login"))))

      ;; 8f. Claude Code connector: transcript sanitization, prompt-cache relay,
      ;; stream reducer, catalog discovery, auth cache, and full E2E
      ;; 1) claude-prepare-history (transcript.ts parity)
      (let* ((items (vector
                     `(("role" . "system") ("content" . "ignored"))
                     `(("role" . "user") ("content" . "first"))
                     `(("role" . "assistant")
                       ("content" . ,(vector
                                      `(("type" . "thinking") ("thinking" . "plan") ("signature" . "sig_1"))
                                      `(("type" . "thinking") ("thinking" . "unsigned"))
                                      `(("type" . "redacted_thinking") ("data" . "opaque_1"))
                                      `(("type" . "text") ("text" . ""))
                                      `(("type" . "tool_use") ("id" . "a") ("name" . "bash") ("input" . (("command" . "a"))))
                                      `(("type" . "tool_use") ("id" . "b") ("name" . "bash") ("input" . (("command" . "b"))))
                                      `(("type" . "tool_use") ("id" . "id with spaces") ("name" . "bash") ("input" . (("command" . "c")))))))
                     `(("role" . "user")
                       ("content" . ,(vector
                                      `(("type" . "tool_result") ("tool_use_id" . "a") ("is_error" . #f) ("content" . "ok"))
                                      `(("type" . "tool_result") ("tool_use_id" . "id with spaces") ("is_error" . #f)
                                        ("content" . ,(vector `(("type" . "text") ("text" . "  ")))))
                                      `(("type" . "tool_result") ("tool_use_id" . "orphan") ("content" . "drop me")))))
                     `(("role" . "user")
                       ("content" . ,(vector
                                      `(("type" . "text") ("text" . "second"))
                                      `(("type" . "text") ("text" . "   "))
                                      `(("type" . "image") ("source" . (("type" . "base64") ("media_type" . "image/png") ("data" . "AAAA")))))))
                     `(("role" . "assistant")
                       ("content" . ,(vector `(("type" . "text") ("text" . "done")))))))
             (prepared (claude-prepare-history items))
             (hashed (sha256-hex "id with spaces")))
        (check-equal "claude-prepare-history produces 5 alternating messages ending on user"
                     (vector-length prepared) 5)
        (check-equal "claude-prepare-history ignores system and starts with user"
                     (json-alist-ref (vector-ref prepared 0) "role" "") "user")
        (let ((ac (json-alist-ref (vector-ref prepared 1) "content" #())))
          (check-equal "claude-prepare-history keeps signed thinking, redacted, and 3 prefixed tool_uses"
                       (vector-length ac) 5)
          (check-equal "claude-prepare-history keeps signed thinking first"
                       (json-alist-ref (vector-ref ac 0) "signature" "") "sig_1")
          (check-equal "claude-prepare-history keeps redacted_thinking"
                       (json-alist-ref (vector-ref ac 1) "data" "") "opaque_1")
          (check-equal "claude-prepare-history prefixes tool_use name"
                       (json-alist-ref (vector-ref ac 2) "name" "") "mcp__collar__bash")
          (check-equal "claude-prepare-history hashes invalid tool_use id"
                       (json-alist-ref (vector-ref ac 4) "id" "") hashed))
        (let ((uc (json-alist-ref (vector-ref prepared 2) "content" #())))
          ;; Merged user message: tool_result(a), tool_result(hashed), synthetic tool_result(b), text("second"), image
          (check-equal "claude-prepare-history merges tool results, synthetic answer, text and image"
                       (vector-length uc) 5)
          (check-equal "claude-prepare-history hashes tool_result id"
                       (json-alist-ref (vector-ref uc 1) "tool_use_id" "") hashed)
          (check-equal "claude-prepare-history strips empty text inside tool_result array"
                       (vector-length (json-alist-ref (vector-ref uc 1) "content" #(1))) 0)
          (check-equal "claude-prepare-history answers interrupted tool_use b"
                       (json-alist-ref (vector-ref uc 2) "tool_use_id" "") "b")
          (check-equal "claude-prepare-history marks interrupted tool_use is_error"
                       (json-alist-ref (vector-ref uc 2) "is_error" #f) #t)
          (check-equal "claude-prepare-history keeps user text after tool results"
                       (json-alist-ref (vector-ref uc 3) "text" "") "second")
          (check-equal "claude-prepare-history keeps image block"
                       (json-alist-ref (vector-ref uc 4) "type" "") "image"))
        (check-equal "claude-prepare-history appends trailing Continue. user turn"
                     (json-alist-ref (vector-ref (json-alist-ref (vector-ref prepared 4) "content" #()) 0) "text" "")
                     "Continue.")
        (let ((stripped (strip-thinking items)))
          (check-equal "strip-thinking drops thinking blocks"
                       (length (filter (lambda (b)
                                         (member (json-alist-ref b "type" "") '("thinking" "redacted_thinking")))
                                       (vector->list (json-alist-ref (vector-ref stripped 2) "content" #()))))
                       0)))

      ;; 2) claude-with-history (relay.ts prompt-cache parity)
      (let* ((history (vector
                       `(("role" . "user") ("content" . ,(vector `(("type" . "text") ("text" . "first")))))
                       `(("role" . "assistant") ("content" . ,(vector `(("type" . "text") ("text" . "answer")))))
                       `(("role" . "user") ("content" . ,(vector `(("type" . "text") ("text" . "second"))
                                                                 `(("type" . "text") ("text" . "third")))))))
             (cc1h `(("type" . "ephemeral") ("ttl" . "1h")))
             (native `(("model" . "m")
                       ("system" . ,(vector `(("type" . "text") ("text" . "billing"))
                                            `(("type" . "text") ("text" . "identity") ("cache_control" . ,cc1h))
                                            `(("type" . "text") ("text" . "prompt") ("cache_control" . ,cc1h))))
                       ("messages" . ,(vector
                                       `(("role" . "user")
                                         ("content" . ,(vector
                                                        `(("type" . "text") ("text" . "<system-reminder>env</system-reminder>"))
                                                        `(("type" . "text") ("text" . "first") ("cache_control" . ,cc1h)))))))))
             (sent (claude-with-history native history))
             (smsgs (json-alist-ref sent "messages" #()))
             (m0c (json-alist-ref (vector-ref smsgs 0) "content" #()))
             (m2c (json-alist-ref (vector-ref smsgs 2) "content" #())))
        (check-equal "claude-with-history keeps Claude Code context on opening user message"
                     (json-alist-ref (vector-ref m0c 0) "text" "") "<system-reminder>env</system-reminder>")
        (check-equal "claude-with-history marks opening user message with native cache_control"
                     (json-alist-ref (vector-ref m0c 1) "cache_control" #f) cc1h)
        (check-equal "claude-with-history marks last user message with native cache_control"
                     (json-alist-ref (vector-ref m2c 1) "cache_control" #f) cc1h)
        (check-equal "claude-with-history does not mutate original history"
                     (assoc "cache_control" (vector-ref (json-alist-ref (vector-ref history 2) "content" #()) 1)) #f)
        ;; 3 existing breakpoints -> only 1 spare -> only last user message marked
        (let* ((crowded (cons (cons "tools" (vector `(("name" . "bash") ("cache_control" . (("type" . "ephemeral"))))))
                              native))
               (cmsgs (json-alist-ref (claude-with-history crowded history) "messages" #())))
          (check-equal "claude-with-history respects 4-breakpoint cap (opening unmarked)"
                       (assoc "cache_control" (vector-ref (json-alist-ref (vector-ref cmsgs 0) "content" #()) 1)) #f)
          (check-equal "claude-with-history respects 4-breakpoint cap (last marked)"
                       (json-alist-ref (vector-ref (json-alist-ref (vector-ref cmsgs 2) "content" #()) 1) "cache_control" #f) cc1h))
        ;; Plain string native opening -> keep history's opening & default ephemeral
        (let* ((plain `(("messages" . ,(vector `(("role" . "user") ("content" . "plain"))))))
               (pmsgs (json-alist-ref (claude-with-history plain history) "messages" #())))
          (check-equal "claude-with-history keeps history opening when native content is plain"
                       (json-alist-ref (vector-ref (json-alist-ref (vector-ref pmsgs 0) "content" #()) 0) "cache_control" #f)
                       '(("type" . "ephemeral")))))

      ;; 3) session-uuid UUIDv4 derivation
      (let ((u1 (session-uuid "s-123-456"))
            (u2 (session-uuid "s-123-456"))
            (u3 (session-uuid "s-999-888")))
        (check-equal "session-uuid is deterministic" u1 u2)
        (check-true "session-uuid differs for different sessions" (not (string=? u1 u3)))
        (check-equal "session-uuid has UUIDv4 length and version nibble 4"
                     (list (string-length u1) (string-ref u1 8) (string-ref u1 14))
                     (list 36 #\- #\4))
        (check-true "session-uuid has RFC 4122 variant nibble"
                    (and (memv (string-ref u1 19) '(#\8 #\9 #\a #\b)) #t)))

      ;; 4) Catalog parsing, cache persistence & thinking param resolution
      (let* ((init-json
              (json->string
               `(("response" .
                  (("request_id" . "initialize")
                   ("subtype" . "success")
                   ("response" .
                    (("account" . "not-for-storage")
                     ("models" .
                      ,(vector
                        `(("value" . "default") ("displayName" . "Default (recommended)") ("resolvedModel" . "claude-opus-5-5")
                          ("supportedEffortLevels" . #("low" "medium" "high" "xhigh" "max")) ("supportsThinkingOff" . #f))
                        `(("value" . "haiku"))
                        `(("value" . "opus") ("displayName" . "Opus") ("resolvedModel" . "claude-opus-5-5")
                          ("supportedEffortLevels" . #("low" "medium" "high" "xhigh" "max")) ("supportsThinkingOff" . #f))
                        `(("value" . "claude-fable-5-2[1m]") ("displayName" . "Fable") ("resolvedModel" . "claude-fable-5-2")
                          ("supportedEffortLevels" . #("low" "high" "xhigh" "max")) ("supportsThinkingOff" . #f))
                        `(("value" . "claude-opus-4-6") ("displayName" . "Opus 4.6")
                          ("supportedEffortLevels" . #("low" "medium" "high" "max")) ("supportsThinkingOff" . #t))
                        `(("value" . "claude-opus-4-6[1m]") ("resolvedModel" . "claude-opus-4-6")
                          ("supportedEffortLevels" . #("low" "medium" "high" "max")) ("supportsThinkingOff" . #t))
                        `(("value" . "claude-sonnet-4-5") ("displayName" . "Sonnet 4.5")
                          ("supportedEffortLevels" . #()) ("supportsThinkingOff" . #t)))))))))))
             (parsed (catalog-parse-output "claude-code" 'claude-code (string-append init-json "\n")))
             (find-m (lambda (id) (find (lambda (m) (string=? (me-id m) id)) parsed))))
        (check-equal "the codex catalog leaves out the rows its own picker leaves out"
                     (map me-id (catalog-parse-output "codex" 'codex
                                  "{\"models\":[{\"slug\":\"gpt-a\",\"visibility\":\"list\"},{\"slug\":\"gpt-b\",\"visibility\":\"hide\"},{\"slug\":\"gpt-c\"}]}"))
                     '("gpt-a" "gpt-c"))
        (check-equal "claude catalog deduplicates default and skips bare aliases"
                     (map me-id parsed)
                     '("claude-opus-5-5" "claude-fable-5-2[1m]" "claude-opus-4-6" "claude-opus-4-6[1m]" "claude-sonnet-4-5"))
        (check-equal "claude catalog uses concrete displayName over Default (recommended)"
                     (me-name (find-m "claude-opus-5-5")) "Opus")
        (check-equal "claude catalog omits off when supportsThinkingOff is false and keeps xhigh"
                     (me-levels (find-m "claude-opus-5-5")) '("default" "low" "medium" "high" "xhigh" "max"))
        (check-equal "claude catalog keeps [1m] context 1M on fable and opus 4.6[1m]"
                     (list (me-ctx (find-m "claude-fable-5-2[1m]"))
                           (me-ctx (find-m "claude-opus-4-6"))
                           (me-ctx (find-m "claude-opus-4-6[1m]")))
                     '(1000000 200000 1000000))
        (check-equal "a claude model with no effort levels has off and its own default, no invented budgets"
                     (list (me-thinking-mode (find-m "claude-sonnet-4-5"))
                           (me-levels (find-m "claude-sonnet-4-5")))
                     '(budget ("default" "off")))
        (models-cache-save! "claude-code" parsed)
        (check-equal "cached claude model preserves levels and mode"
                     (list (me-levels (model-lookup-entry "claude-code" "claude-fable-5-2[1m]"))
                           (me-thinking-mode (model-lookup-entry "claude-code" "claude-sonnet-4-5")))
                     '(("default" "low" "high" "xhigh" "max") budget))
        (receive (use-eff? eff mtt) (claude-resolve-thinking-params "claude-opus-5-5" "default")
          (check-equal "claude default passes neither --effort nor MAX_THINKING_TOKENS"
                       (list use-eff? eff mtt) '(#f #f #f)))
        (receive (use-eff? eff mtt) (claude-resolve-thinking-params "claude-opus-5-5" "xhigh")
          (check-equal "claude-opus-5-5 preserves xhigh effort"
                       (list use-eff? eff mtt) '(#t "xhigh" #f)))
        (receive (use-eff? eff mtt) (claude-resolve-thinking-params "claude-opus-4-6" "off")
          (check-equal "claude-opus-4-6 off passes low effort + MAX_THINKING_TOKENS=0"
                       (list use-eff? eff mtt) '(#t "low" "0")))
        (receive (use-eff? eff mtt) (claude-resolve-thinking-params "claude-sonnet-4-5" "8192")
          (check-equal "a level that is a number is MAX_THINKING_TOKENS, without --effort"
                       (list use-eff? eff mtt) '(#f #f "8192"))))

      ;; 5) Stream event reduction & error classification (events.ts parity)
      (let ((mk-cc (lambda (#!optional (tools (vector (prov-tool-schema 'claude-code "bash"))))
                     (make-prov-stream 'claude-code -1 -1 #f #f -1 '() "" '() '() '() '() 0 #f 0 0 0 #f #f #f
                                       -1 '() (make-claude-state tools #f)))))
        ;; Happy path: init + thinking + signature + redacted_thinking + text + tool_use + message_stop
        (let ((ps (mk-cc)))
          (for-each
           (lambda (pkt) (ps-process-sse-line! ps (json->string pkt)))
           (list
            `(("type" . "system") ("subtype" . "init") ("tools" . #("mcp__collar__bash")))
            `(("type" . "rate_limit_event") ("rate_limit_info" . (("status" . "allowed"))))
            `(("type" . "stream_event") ("event" . (("type" . "message_start")
               ("message" . (("id" . "msg_1") ("model" . "claude-opus-5-5")
                             ("usage" . (("input_tokens" . 100) ("cache_read_input_tokens" . 200) ("cache_creation_input_tokens" . 50))))))))
            `(("type" . "stream_event") ("event" . (("type" . "content_block_start") ("index" . 0) ("content_block" . (("type" . "thinking"))))))
            `(("type" . "stream_event") ("event" . (("type" . "content_block_delta") ("index" . 0) ("delta" . (("type" . "thinking_delta") ("thinking" . "plan"))))))
            `(("type" . "stream_event") ("event" . (("type" . "content_block_delta") ("index" . 0) ("delta" . (("type" . "signature_delta") ("signature" . "sig_42"))))))
            `(("type" . "stream_event") ("event" . (("type" . "content_block_start") ("index" . 1) ("content_block" . (("type" . "redacted_thinking") ("data" . "red_1"))))))
            `(("type" . "stream_event") ("event" . (("type" . "content_block_start") ("index" . 2) ("content_block" . (("type" . "text"))))))
            `(("type" . "stream_event") ("event" . (("type" . "content_block_delta") ("index" . 2) ("delta" . (("type" . "text_delta") ("text" . "Checking."))))))
            `(("type" . "stream_event") ("event" . (("type" . "content_block_start") ("index" . 3) ("content_block" . (("type" . "tool_use") ("id" . "toolu_1") ("name" . "mcp__collar__bash"))))))
            `(("type" . "stream_event") ("event" . (("type" . "content_block_delta") ("index" . 3) ("delta" . (("type" . "input_json_delta") ("partial_json" . "{\"command\":\"pwd\"}"))))))
            `(("type" . "stream_event") ("event" . (("type" . "message_delta") ("delta" . (("stop_reason" . "tool_use"))) ("usage" . (("output_tokens" . 40))))))
            `(("type" . "stream_event") ("event" . (("type" . "message_stop"))))))
          (let ((res (prov-stream-result ps)))
            (check-equal "claude stream reducer ok?" (cdr (assoc 'ok? res)) #t)
            (check-equal "claude stream reducer text" (cdr (assoc 'text res)) "Checking.")
            (check-equal "claude stream reducer thinking" (cdr (assoc 'thinking res)) "plan")
            (check-equal "claude stream reducer preserves signed + redacted thinking blocks"
                         (length (cdr (assoc 'thinking-blocks res))) 2)
            (check-equal "claude stream reducer strips mcp__collar__ prefix"
                         (vector-ref (car (cdr (assoc 'tool-calls res))) 1) "bash")
            (check-equal "claude stream reducer usage totals"
                         (cdr (assoc 'usage res)) #(350 200 40 #f))))

        (let ((ps (mk-cc #())))
          (ps-process-sse-line! ps (json->string '(("type" . "system") ("subtype" . "init") ("tools" . #()))))
          (check-equal "Claude Code accepts no tools for /btw" (ps-done? ps) #f)
          (ps-handle-anthropic-json! ps '(("type" . "content_block_start")
                                         ("content_block" . (("type" . "tool_use") ("name" . "mcp__collar__bash")))))
          (check-true "a shell call in /btw fails" (and (ps-done? ps) (null? (ps-tool-blocks ps)))))

        ;; Inventory mismatch & unexpected tool & unknown stop_reason & premature result
        (let ((ps (mk-cc)))
          (ps-process-sse-line! ps (json->string `(("type" . "system") ("subtype" . "init") ("tools" . #("mcp__collar__bash" "Bash")))))
          (let ((res (prov-stream-result ps)))
            (check-true "claude init rejects built-in tool leak"
                        (and (not (cdr (assoc 'ok? res))) (str-contains? (cdr (assoc 'error res)) "collar tool inventory")))))
        (let ((ps (mk-cc)))
          (ps-process-sse-line! ps (json->string `(("type" . "stream_event") ("event" . (("type" . "content_block_start") ("index" . 0) ("content_block" . (("type" . "tool_use") ("id" . "1") ("name" . "mcp__collar__edit"))))))))
          (let ((res (prov-stream-result ps)))
            (check-true "claude stream rejects unexpected tool_use"
                        (and (not (cdr (assoc 'ok? res))) (str-contains? (cdr (assoc 'error res)) "Unexpected Claude Code content")))))
        (let ((ps (mk-cc)))
          (ps-process-sse-line! ps (json->string `(("type" . "stream_event") ("event" . (("type" . "message_delta") ("delta" . (("stop_reason" . "pause_turn"))))))))
          (let ((res (prov-stream-result ps)))
            (check-true "claude stream rejects unknown stop_reason"
                        (and (not (cdr (assoc 'ok? res))) (str-contains? (cdr (assoc 'error res)) "pause_turn")))))
        (let ((ps (mk-cc)))
          (ps-process-sse-line! ps (json->string `(("type" . "result") ("is_error" . #f) ("num_turns" . 0))))
          (let ((res (prov-stream-result ps)))
            (check-true "claude premature result fails instead of HTTP 200"
                        (and (not (cdr (assoc 'ok? res))) (str-contains? (cdr (assoc 'error res)) "ended before completing")))))
        (for-each
         (lambda (kind)
           (let ((ps (mk-cc)))
             (ps-process-sse-line! ps (json->string `(("type" . ,kind) ("error" . "unknown") ("api_error_status" . 400))))
             (check-equal (string-append "claude " kind " preserves HTTP 400 for rollback")
                          (cdr (assoc 'status (prov-stream-result ps))) 400)))
         '("assistant" "result"))
        ;; model_context_window_exceeded maps to output limit
        (let ((ps (mk-cc)))
          (ps-process-sse-line! ps (json->string `(("type" . "stream_event") ("event" . (("type" . "message_delta") ("delta" . (("stop_reason" . "model_context_window_exceeded"))))))))
          (ps-process-sse-line! ps (json->string `(("type" . "stream_event") ("event" . (("type" . "message_stop"))))))
          (let ((res (prov-stream-result ps)))
            (check-true "claude model_context_window_exceeded fails as output limit"
                        (and (not (cdr (assoc 'ok? res))) (str-contains? (cdr (assoc 'error res)) "output limit")))))
        ;; rate_limit_event rejected + assistant error -> quota exceeded
        (let ((ps (mk-cc)))
          (ps-process-sse-line! ps (json->string `(("type" . "rate_limit_event") ("rate_limit_info" . (("status" . "rejected") ("rateLimitType" . "five_hour"))))))
          (ps-process-sse-line! ps (json->string `(("type" . "assistant") ("error" . "rate_limit")
                                                   ("message" . (("content" . ,(vector `(("type" . "text") ("text" . "You've hit your session limit")))))))))
          (let ((res (prov-stream-result ps)))
            (check-true "claude rejected rate_limit formats quota exceeded"
                        (and (not (cdr (assoc 'ok? res)))
                             (str-contains? (cdr (assoc 'error res)) "quota exceeded")
                             (str-contains? (cdr (assoc 'error res)) "session limit")))))
        ;; Non-JSON stdout diagnostic surfaces cleanly on early exit
        (let ((ps (mk-cc)))
          (ps-process-sse-line! ps "CLI crashed with detail")
          (let ((res (prov-stream-result ps)))
            (check-equal "claude early exit reports diagnostic without HTTP 0 prefix"
                         (cdr (assoc 'error res)) "CLI crashed with detail"))))

      ;; 6) verify-claude-subscription-auth! TTL cache, failure non-caching, invalidation
      (let* ((auth-dir (make-pathname tmp "cc-auth-bin"))
             (log-path (make-pathname auth-dir "calls.log"))
             (mode-path (make-pathname auth-dir "mode"))
             (mock-claude (make-pathname auth-dir "claude"))
             (old-path (or (get-environment-variable "PATH") ""))
             (old-cdir (get-environment-variable "CLAUDE_CONFIG_DIR"))
             (clock 1000000))
        (mkdir-p-mode! auth-dir #o700)
        (write-file-atomic! mode-path "logged-out" #o600)
        (write-file-atomic!
         mock-claude
         (string-append "#!" (or (find-in-path "bash") (sys-default-bash)) "\n"
                        "printf '1' >> '" log-path "'\n"
                        "m=$(cat '" mode-path "')\n"
                        "case \"$m\" in\n"
                        "  ok) printf '{\"loggedIn\":true,\"authMethod\":\"claude.ai\",\"apiProvider\":\"firstParty\"}\\n' ;;\n"
                        "  apikey) printf '{\"loggedIn\":true,\"authMethod\":\"apiKey\",\"apiProvider\":\"firstParty\"}\\n' ;;\n"
                        "  *) printf '{\"loggedIn\":false,\"authMethod\":\"none\",\"apiProvider\":\"firstParty\"}\\n'; exit 1 ;;\n"
                        "esac\n")
         #o700)
        (set! *claude-auth-cache* '())
        (set-environment-variable! "PATH" (string-append auth-dir ":" old-path))
        (let ((expect-fail (lambda (label)
                             (check-true label
                                         (handle-exceptions exn (str-contains? (condition->message exn) "claude auth login")
                                           (verify-claude-subscription-auth! (lambda () clock)) #f)))))
          (expect-fail "verify auth rejects logged-out state")
          (expect-fail "verify auth does not cache failure")
          (check-equal "failed auth checks ran twice" (string-length (read-file-string log-path)) 2)
          (write-file-atomic! mode-path "apikey" #o600)
          (expect-fail "verify auth rejects non-claude.ai authMethod")
          (write-file-atomic! mode-path "ok" #o600)
          (check-true "verify auth succeeds for claude.ai firstParty"
                      (verify-claude-subscription-auth! (lambda () clock)))
          (check-true "verify auth reuses cached check"
                      (verify-claude-subscription-auth! (lambda () clock)))
          (check-equal "cached auth check did not respawn claude" (string-length (read-file-string log-path)) 4)
          (set-environment-variable! "CLAUDE_CONFIG_DIR" (make-pathname tmp "other-cc"))
          (check-true "different CLAUDE_CONFIG_DIR gets separate cache entry"
                      (verify-claude-subscription-auth! (lambda () clock)))
          (check-equal "other CLAUDE_CONFIG_DIR spawned claude" (string-length (read-file-string log-path)) 5)
          (invalidate-claude-subscription-auth!)
          (check-true "invalidation forces recheck"
                      (verify-claude-subscription-auth! (lambda () clock)))
          (check-equal "invalidation spawned claude" (string-length (read-file-string log-path)) 6)
          (set! clock (+ clock 299000))
          (verify-claude-subscription-auth! (lambda () clock))
          (check-equal "auth cache still valid at 299s" (string-length (read-file-string log-path)) 6)
          (set! clock (+ clock 1000))
          (verify-claude-subscription-auth! (lambda () clock))
          (check-equal "auth cache expires at 300s" (string-length (read-file-string log-path)) 7))
        (set-environment-variable! "PATH" old-path)
        (if old-cdir
            (set-environment-variable! "CLAUDE_CONFIG_DIR" old-cdir)
            (unset-environment-variable! "CLAUDE_CONFIG_DIR"))
        (set! *claude-auth-cache* '()))

      (let ((token (make-string 32 #\a)))
        (check-equal "relay accepts the largest port" (relay-parse-url (string-append "65535/" token))
                     (string-append "http://127.0.0.1:65535/" token))
        (for-each (lambda (prefix)
                    (check-true "relay rejects an invalid port" (not (relay-parse-url (string-append prefix token)))))
                  '("/" "0/" "01/" "-1/" "1e2/" "65536/"))
        (check-true "relay rejects a short token" (not (relay-parse-url "443/ab")))
        (check-true "relay rejects a non-hex token" (not (relay-parse-url (string-append "443/" (make-string 32 #\g))))))

      ;; 7) Live _claude-relay tests against mock-server (chunked SSE, cache breakpoints, 404/409, overage)
      (run-with-mock
       18927 "claude-relay" 6
       (lambda (cap)
         (let* ((hpath (make-pathname tmp "relay-hist.json"))
                (ovpath (make-pathname tmp "relay-ov.flag"))
                (hist (vector `(("role" . "user") ("content" . ,(vector `(("type" . "text") ("text" . "first")))))
                              `(("role" . "assistant") ("content" . ,(vector `(("type" . "text") ("text" . "answer")))))
                              `(("role" . "user") ("content" . ,(vector `(("type" . "text") ("text" . "from Collar")))))))
                (_ (write-file-atomic! hpath (json->string hist) #o600))
                (rproc (proc-spawn (list collar-bin "_claude-relay" hpath ovpath "http://127.0.0.1:18927")
                                   '() #f #t)))
           (check-true "_claude-relay spawned" (and rproc #t))
           (when rproc
             (let* ((rpid (vector-ref rproc 0))
                    (rfd (vector-ref rproc 1))
                    (rwfd (vector-ref rproc 2))
                    (rurl (relay-read-url rfd))
                    (curl (or (get-environment-variable "COLLAR_CURL") (sys-default-curl))))
               (fd-close! rfd)
               (check-true "_claude-relay returned its private URL" (string? rurl))
               ;; Wrong path -> 404
               (let ((bad (capture-cmd (list curl "-sS" "-o" "/dev/null" "-w" "%{http_code}"
                                             "-X" "POST" (string-append (substring rurl 0 (str-last-index-of rurl "/")) "/v1/messages")) '())))
                 (check-equal "_claude-relay rejects wrong token path with 404" (str-trim (cdr bad)) "404"))
               ;; First generation POST /v1/messages?beta=true -> chunked SSE forwarded cleanly + history rewritten
               (let* ((native-body (json->string
                                    `(("model" . "m")
                                      ("system" . ,(vector `(("type" . "text") ("text" . "prompt"))))
                                      ("messages" . ,(vector `(("role" . "user")
                                                               ("content" . ,(vector `(("type" . "text") ("text" . "ctx"))
                                                                                     `(("type" . "text") ("text" . "first"))))))))))
                      (res (capture-cmd (list curl "-sS" "-i" "-X" "POST"
                                              "-H" "Authorization: Bearer test-tok"
                                              "-H" "anthropic-beta: oauth"
                                              "-H" "Content-Type: application/json"
                                              "--data" native-body
                                              "-K" (relay-config (string-append rurl "/v1/messages?beta=true"))) '())))
                 (check-equal "_claude-relay chunked SSE curl exit 0" (car res) 0)
                 (check-true "_claude-relay forwards headers and decoded chunked SSE body"
                             (and (str-contains? (cdr res) "request-id: req_relay_1")
                                  (str-contains? (cdr res) "event: one\n\nevent: two\n\n")))
                 (let* ((cap-req (json-parse (read-file-string (make-pathname cap "req-1.json"))))
                        (cap-meta (json-parse (read-file-string (make-pathname cap "meta-1.json"))))
                        (cmsgs (json-alist-ref cap-req "messages" #())))
                   (check-equal "_claude-relay preserves query string" (json-alist-ref cap-meta "path" "") "/v1/messages?beta=true")
                   (check-equal "_claude-relay forwards Authorization header"
                                (json-alist-ref (json-alist-ref cap-meta "headers" '()) "authorization" "") "Bearer test-tok")
                   (check-equal "_claude-relay rewrites history with opening context + 3 messages"
                                (vector-length cmsgs) 3)
                   (check-equal "_claude-relay keeps opening context block"
                                (json-alist-ref (vector-ref (json-alist-ref (vector-ref cmsgs 0) "content" #()) 0) "text" "") "ctx")
                   (check-equal "_claude-relay marks last user message with cache_control"
                                (json-alist-ref (vector-ref (json-alist-ref (vector-ref cmsgs 2) "content" #()) 0) "cache_control" #f)
                                '(("type" . "ephemeral")))))
               ;; Second generation -> 409 Conflict
               (let ((dup (capture-cmd (list curl "-sS" "-o" "/dev/null" "-w" "%{http_code}"
                                             "-X" "POST" "--data" "{\"messages\":[]}"
                                             "-K" (relay-config (string-append rurl "/v1/messages"))) '())))
                 (check-equal "_claude-relay refuses second generation with 409" (str-trim (cdr dup)) "409"))
               ;; Non-generation passthrough
               (let ((ct (capture-cmd (list curl "-sS" "-o" "/dev/null" "-w" "%{http_code}"
                                            "-X" "POST" "--data" "{\"messages\":[]}"
                                            "-K" (relay-config (string-append rurl "/v1/messages/count_tokens"))) '())))
                 (check-equal "_claude-relay passes count_tokens through" (str-trim (cdr ct)) "200")
                 (check-equal "_claude-relay leaves count_tokens body untouched"
                              (read-file-string (make-pathname cap "req-2.json")) "{\"messages\":[]}"))
               (let ((miss (capture-cmd (list curl "-sS" "-o" "/dev/null" "-w" "%{http_code}"
                                              "-K" (relay-config (string-append rurl "/missing"))) '())))
                 (check-equal "_claude-relay passes upstream 404 through" (str-trim (cdr miss)) "404"))
               (check-true "_claude-relay did not create overage flag on normal response" (not (file-exists? ovpath)))
               ;; Closing relay stdin cleanly terminates relay
               (fd-close! rwfd)
               (let wait ((n 0))
                 (cond ((proc-wait-nb rpid) (check-true "_claude-relay exits when stdin pipe closes" #t))
                       ((< n 60) (sleep-ms 25) (wait (+ n 1)))
                       (else (proc-kill-group! rpid SIGKILL) (proc-wait-nb rpid)
                             (check-true "_claude-relay exits when stdin pipe closes" #f)))))))))

      ;; 8) Live _claude-relay overage abort test
      (run-with-mock
       18928 "claude-overage" 3
       (lambda (cap)
         (let* ((hpath (make-pathname tmp "relay-ov-hist.json"))
                (ovpath (make-pathname tmp "relay-ov-triggered.flag"))
                (_ (write-file-atomic! hpath (json->string (vector `(("role" . "user") ("content" . ,(vector `(("type" . "text") ("text" . "hi"))))))) #o600))
                (_ (when (file-exists? ovpath) (delete-file ovpath)))
                (rproc (proc-spawn (list collar-bin "_claude-relay" hpath ovpath "http://127.0.0.1:18928")
                                   '() #f #t)))
           (when rproc
             (let* ((rpid (vector-ref rproc 0))
                    (rfd (vector-ref rproc 1))
                    (rwfd (vector-ref rproc 2))
                    (rurl (relay-read-url rfd))
                    (curl (or (get-environment-variable "COLLAR_CURL") (sys-default-curl)))
                    (res (capture-cmd (list curl "-sS" "-X" "POST"
                                            "-H" "Content-Type: application/json"
                                            "--data" "{\"model\":\"m\",\"messages\":[]}"
                                            "-K" (relay-config (string-append rurl "/v1/messages"))) '())))
               (fd-close! rfd)
               (check-true "_claude-relay aborts connection on overage response" (not (= (car res) 0)))
               (check-true "_claude-relay writes overage flag file" (file-exists? ovpath))
               (fd-close! rwfd)
               (let wait ((n 0))
                 (unless (or (proc-wait-nb rpid) (>= n 40)) (sleep-ms 25) (wait (+ n 1)))))))))

      ;; 9) Full End-to-End `collar -p --provider claude-code` (2-turn tool loop + overage + login error)
      (run-with-mock
       18929 "claude-relay" 6
       (lambda (cap)
         (let* ((e2e-dir (make-pathname tmp "cc-e2e"))
                (sdir (make-pathname e2e-dir "session"))
                (bin-dir (make-pathname e2e-dir "bin"))
                (sids-log (make-pathname e2e-dir "session-ids.log"))
                (turns-log (make-pathname e2e-dir "turns.log"))
                (flags-log (make-pathname e2e-dir "flags.log"))
                (mock-claude (make-pathname bin-dir "claude"))
                (curl (or (get-environment-variable "COLLAR_CURL") (sys-default-curl)))
                (old-path (or (get-environment-variable "PATH") "")))
           (mkdir-p-mode! bin-dir #o700)
           (write-file-atomic!
            mock-claude
            (string-append
             "#!" (or (find-in-path "bash") (sys-default-bash)) "\n"
             "set -e\n"
             "if [ -n \"${ANTHROPIC_API_KEY:-}\" ]; then echo 'ANTHROPIC_API_KEY leaked' >&2; exit 9; fi\n"
             "for a in \"$@\"; do\n"
             "  if [ \"$a\" = \"auth\" ]; then\n"
             "    if [ \"${CC_TEST_MODE:-ok}\" = \"login\" ]; then\n"
             "      printf '{\"loggedIn\":false,\"authMethod\":\"none\",\"apiProvider\":\"firstParty\"}\\n'; exit 1\n"
             "    fi\n"
             "    printf '{\"loggedIn\":true,\"authMethod\":\"claude.ai\",\"apiProvider\":\"firstParty\"}\\n'\n"
             "    exit 0\n"
             "  fi\n"
             "done\n"
             "sid=''; eff=''; tools='unset'; perm=''; maxt=''\n"
             "while [ $# -gt 0 ]; do\n"
             "  case \"$1\" in\n"
             "    --session-id) sid=\"$2\"; shift 2 ;;\n"
             "    --effort) eff=\"$2\"; shift 2 ;;\n"
             "    --tools) tools=\"$2\"; shift 2 ;;\n"
             "    --permission-mode) perm=\"$2\"; shift 2 ;;\n"
             "    --max-turns) maxt=\"$2\"; shift 2 ;;\n"
             "    *) shift ;;\n"
             "  esac\n"
             "done\n"
             "printf '%s\\n' \"$sid\" >> '" sids-log "'\n"
             "printf '%s|%s|%s|%s\\n' \"$eff\" \"$tools\" \"$perm\" \"$maxt\" >> '" flags-log "'\n"
             "read -r _stdin_line\n"
             ;; Hit the real loopback relay (verifies relay + chunked SSE / overage)
             "if [ \"${CC_TEST_MODE:-ok}\" = \"overage\" ]; then\n"
             "  printf 'url = \"%s\"\\n' \"$ANTHROPIC_BASE_URL/v1/messages\" | '" curl "' -K - -sS -X POST -H 'Content-Type: application/json' --data '{\"model\":\"m\",\"messages\":[{\"role\":\"user\",\"content\":[{\"type\":\"text\",\"text\":\"hi\"}]}]}' >/dev/null || exit 1\n"
             "fi\n"
             "printf 'url = \"%s\"\\n' \"$ANTHROPIC_BASE_URL/v1/messages\" | '" curl "' -K - -sS -X POST -H 'Content-Type: application/json' --data '{\"model\":\"m\",\"messages\":[{\"role\":\"user\",\"content\":[{\"type\":\"text\",\"text\":\"<system-reminder>cli</system-reminder>\"},{\"type\":\"text\",\"text\":\"run it\"}]}]}' >/dev/null\n"
             "printf '{\"type\":\"system\",\"subtype\":\"init\",\"tools\":[\"mcp__collar__bash\"]}\\n'\n"
             "printf '{\"type\":\"stream_event\",\"event\":{\"type\":\"message_start\",\"message\":{\"id\":\"msg_e2e\",\"model\":\"claude-opus-5-5\",\"usage\":{\"input_tokens\":10,\"cache_read_input_tokens\":20,\"cache_creation_input_tokens\":5}}}}\\n'\n"
             "if [ ! -f '" turns-log "' ]; then\n"
             "  printf '1' > '" turns-log "'\n"
             "  printf '{\"type\":\"stream_event\",\"event\":{\"type\":\"content_block_start\",\"index\":0,\"content_block\":{\"type\":\"thinking\"}}}\\n'\n"
             "  printf '{\"type\":\"stream_event\",\"event\":{\"type\":\"content_block_delta\",\"index\":0,\"delta\":{\"type\":\"thinking_delta\",\"thinking\":\"running shell\"}}}\\n'\n"
             "  printf '{\"type\":\"stream_event\",\"event\":{\"type\":\"content_block_delta\",\"index\":0,\"delta\":{\"type\":\"signature_delta\",\"signature\":\"sig_turn1\"}}}\\n'\n"
             "  printf '{\"type\":\"stream_event\",\"event\":{\"type\":\"content_block_start\",\"index\":1,\"content_block\":{\"type\":\"tool_use\",\"id\":\"toolu_cc1\",\"name\":\"mcp__collar__bash\"}}}\\n'\n"
             "  printf '{\"type\":\"stream_event\",\"event\":{\"type\":\"content_block_delta\",\"index\":1,\"delta\":{\"type\":\"input_json_delta\",\"partial_json\":\"{\\\\\"command\\\\\":\\\\\"echo CC_SHELL_RAN\\\\\"}\"}}}\\n'\n"
             "  printf '{\"type\":\"stream_event\",\"event\":{\"type\":\"message_delta\",\"delta\":{\"stop_reason\":\"tool_use\"},\"usage\":{\"output_tokens\":15}}}\\n'\n"
             "  printf '{\"type\":\"stream_event\",\"event\":{\"type\":\"message_stop\"}}\\n'\n"
             "else\n"
             "  printf '{\"type\":\"stream_event\",\"event\":{\"type\":\"content_block_start\",\"index\":0,\"content_block\":{\"type\":\"text\"}}}\\n'\n"
             "  printf '{\"type\":\"stream_event\",\"event\":{\"type\":\"content_block_delta\",\"index\":0,\"delta\":{\"type\":\"text_delta\",\"text\":\"CLAUDE_E2E_OK\"}}}\\n'\n"
             "  printf '{\"type\":\"stream_event\",\"event\":{\"type\":\"message_delta\",\"delta\":{\"stop_reason\":\"end_turn\"},\"usage\":{\"output_tokens\":8}}}\\n'\n"
             "  printf '{\"type\":\"stream_event\",\"event\":{\"type\":\"message_stop\"}}\\n'\n"
             "fi\n")
            #o700)
           (let ((res (capture-cmd
                       (list collar-bin "-p" "run it"
                             "--provider" "claude-code"
                             "--model" "claude-opus-5-5"
                             "--thinking" "xhigh"
                             "--base-url" "http://127.0.0.1:18929"
                             "--session" sdir)
                       `(("PATH" . ,(string-append bin-dir ":" old-path))
                         ("ANTHROPIC_API_KEY" . "must-not-reach-claude")))))
             (check-equal "e2e claude-code 2-turn tool loop exits 0" (car res) 0)
             (check-true "e2e claude-code returns final answer" (str-contains? (cdr res) "CLAUDE_E2E_OK"))
             (let ((sids (str-split-lines (str-trim (or (read-file-string sids-log) ""))))
                   (flags (str-split-lines (str-trim (or (read-file-string flags-log) ""))))
                   (tjson (or (read-file-string (make-pathname sdir "transcript.json")) ""))
                   (req2 (or (read-file-string (make-pathname cap "req-2.json")) "")))
               (check-equal "e2e claude-code ran 2 turns with one session ID" (length sids) 2)
               (check-equal "e2e claude-code keeps same --session-id across turns" (car sids) (cadr sids))
               (check-equal "e2e claude-code passes xhigh, empty --tools, dontAsk, max-turns 1"
                            (car flags) "xhigh||dontAsk|1")
               (check-true "e2e claude-code persists signed thinking and bash result in transcript"
                           (and (str-contains? tjson "sig_turn1") (str-contains? tjson "CC_SHELL_RAN")))
               (check-true "e2e claude-code turn 2 relay forwards signed thinking, prefixed tool_use and shell output"
                           (and (str-contains? req2 "sig_turn1")
                                (str-contains? req2 "mcp__collar__bash")
                                (str-contains? req2 "CC_SHELL_RAN")
                                (str-contains? req2 "<system-reminder>cli</system-reminder>")))))
           ;; Login failure E2E
           (let ((lres (capture-cmd
                        (list collar-bin "-p" "hi" "--provider" "claude-code"
                              "--model" "claude-opus-5-5"
                              "--session" (make-pathname e2e-dir "sess-login"))
                        `(("PATH" . ,(string-append bin-dir ":" old-path))
                          ("CC_TEST_MODE" . "login")))))
             (check-equal "e2e claude-code login failure exits 1" (car lres) 1)
             (check-true "e2e claude-code login failure tells user to run claude auth login"
                         (str-contains? (cdr lres) "claude auth login")))
           ;; Overage abort E2E
           (run-with-mock
            18930 "claude-overage" 2
            (lambda (_cap2)
              (let ((ores (capture-cmd
                           (list collar-bin "-p" "hi" "--provider" "claude-code"
                                 "--model" "claude-opus-5-5"
                                 "--base-url" "http://127.0.0.1:18930"
                                 "--session" (make-pathname e2e-dir "sess-overage"))
                           `(("PATH" . ,(string-append bin-dir ":" old-path))
                             ("CC_TEST_MODE" . "overage")))))
                (check-equal "e2e claude-code overage abort exits 1" (car ores) 1)
                (check-true "e2e claude-code overage abort reports usage credits"
                            (str-contains? (cdr ores) "usage credits")))))))))))

  ;;; 9. TUI Dock Spacing & Cursor Offset
  (let* ((cfg (load-config '()))
         (ts (tui-state-new cfg 80 24 #f)))
    ;; Idle empty editor: 1 blank line above prompt, prompt row, 1 blank line below prompt
    (receive (dock cur-r cur-c) (tui-render-dock ts 80 24 0)
      (check-equal "tui dock idle has 3 rows (blank + prompt + blank)" (length dock) 3)
      (check-equal "tui dock idle starts with blank line above prompt" (car dock) "")
      (check-true "tui dock idle prompt row has rail"
                  (str-contains? (strip-terminal-sequences (cadr dock)) "┃"))
      (check-equal "tui dock idle ends with blank line before footer" (caddr dock) "")
      (check-equal "tui dock idle cursor row offset accounts for leading blank line" cur-r 1)
      (check-equal "tui dock idle cursor col" cur-c 3))
    ;; Streaming with queued steering: blank above queue, queue, blank, prompt, blank
    (ts-phase-set! ts 'streaming)
    (ts-steer-queue-set! ts '(#("check tests" ("local" "m" "low") #f)))
    (receive (dock cur-r _cur-c) (tui-render-dock ts 80 24 0)
      (check-equal "tui dock queued starts with blank line above queued rail" (car dock) "")
      (check-true "tui dock queued shows steer row on line 1"
                  (str-contains? (strip-terminal-sequences (list-ref dock 1)) "check tests"))
      (check-equal "tui dock queued separates queued rail and prompt" (list-ref dock 2) "")
      (check-true "tui dock queued shows prompt on line 3"
                  (str-contains? (strip-terminal-sequences (list-ref dock 3)) "enter steers"))
      (check-equal "tui dock queued ends with blank line" (list-ref dock 4) "")
      (check-equal "tui dock queued cursor row offset points to prompt" cur-r 3)))

  ;;; 10. What the screen says: numbers, command output, the prompt as a shell, completion
  (check-equal "fmt-tokens below a thousand" (fmt-tokens 623) "623")
  (check-equal "fmt-tokens has one decimal" (fmt-tokens 14200) "14.2K")
  (check-equal "fmt-tokens drops a zero decimal" (fmt-tokens 29000) "29K")
  (check-equal "fmt-tokens millions" (fmt-tokens 1500000) "1.5M")
  (check-equal "fmt-duration seconds" (fmt-duration 6) "6s")
  (check-equal "fmt-duration minutes" (fmt-duration 75) "1m 15s")
  (check-equal "fmt-duration leaves out a zero unit" (fmt-duration 3600) "1h")
  (check-equal "fmt-duration of nothing is 0s" (fmt-duration 0) "0s")
  (let ((ts (tui-state-new (load-config '()) 80 24 #f)))
    (tui-run-begin! ts)
    (let ((run (ts-run ts)))
      (vector-set! run 3 1000)
      (tui-run-call-end! ts #(29100 0 48 #f))
      (check-equal "throughput is live only" (tui-run-live-text ts (+ (vector-ref run 0) 6000))
                   "6s · ↑29.1K ↓48 · 48 tok/s"))
    (tui-run-end! ts #f)
    (check-equal "a completed run leaves no telemetry" (ts-items ts) '())
    (tui-run-begin! ts)
    (tui-run-end! ts #t)
    (check-equal "an interrupted run says so" (ts-items ts) '(#(notice "Interrupted" #f))))
  (check-equal "no speed from less than a quarter second" (tok-per-second 100 100) #f)
  (let ((esc (string (integer->char 27))) (bel (string (integer->char 7))) (bs (string (integer->char 8))))
    (check-equal "command output keeps its colour"
                 (display-safe-text (string-append esc "[31mred" esc "[0m"))
                 (string-append esc "[31mred" esc "[0m"))
    (check-equal "command output loses every other sequence"
                 (display-safe-text (string-append "a" esc "[2Kb" esc "]0;title" bel "c"))
                 "abc")
    (check-equal "a carriage return starts the line over"
                 (display-safe-text "10%\r50%\r100%\nok\r\n")
                 "100%\nok\n")
    (check-equal "command output loses control bytes" (display-safe-text (string-append "a" bs "b" bel "c")) "abc"))
  (let ((failed (make-tool-item "c1" "bash" "make test" 120 'error "one\nboom\n" #t #f)))
    (vector-set! failed 9 14000)
    (vector-set! failed 10 2)
    (let ((rows (map strip-terminal-sequences (tool-rows failed 'compact))))
      (check-equal "compact command shows 1 row with zero output" (length rows) 2)
      (check-true "a failed command says how it ended and shows $ prefix"
                  (and (str-contains? (cadr rows) "$ make test")
                       (str-contains? (cadr rows) "exit 2 · 14s"))))
    (let ((rows (map strip-terminal-sequences (tool-rows failed 'open))))
      (check-equal "expanded command shows its output in the text column" (cddr rows) '("   one" "   boom")))
    ;; Long truncated command wraps directly from row 0 when expanded without duplicating `$ cmd`
    (let* ((long-cmd "wc -l src/*.scm src/*.h 2>/dev/null | sort -n | tail -20; echo ---; ls tests/ 2>/dev/null | head -30")
           (long-it (make-tool-item "c-long" "bash" long-cmd 120 'success "89 src/goal.scm\n" #f #f))
           (c-rows (map strip-terminal-sequences (cdr (tool-rows long-it 'compact))))
           (o-rows (map strip-terminal-sequences (cdr (tool-rows long-it 'open)))))
      (check-equal "long compact command is 1 truncated row" (length c-rows) 1)
      (check-true "long compact command ends with ellipsis" (str-suffix? "…" (car c-rows)))
      (check-equal "expanded long command wraps from row 0 with only one `$ ` prefix (no duplicate)"
                   (length (filter (lambda (r) (str-contains? r "$ ")) o-rows)) 1)
      (check-true "expanded long command keeps tail of command and output"
                  (and (any (lambda (r) (str-contains? r "head -30")) o-rows)
                       (any (lambda (r) (str-contains? r "89 src/goal.scm")) o-rows) #t)))
    (receive (head cut?) (tool-head-row failed 20 0)
      (check-true "the exit code survives a narrow terminal" (str-contains? (strip-terminal-sequences head) "exit 2"))))
  (let* ((mine (make-tool-item "user" "!" "ls" 120 'success "a\nb\n\n" #f #f))
         (rows (map strip-terminal-sequences (tool-rows mine 'compact))))
    (check-equal "a command of your own always shows what it printed, without the blank end" (length rows) 4)
    (check-true "its mark is the one you typed" (str-prefix? " ! ls" (cadr rows)))
    (check-equal "its output starts in the text column" (caddr rows) "   a"))
  (let* ((cfg (load-config '()))
         (ts (tui-state-new cfg 80 24 #f))
         (ed (ts-editor ts)))
    (for-each (lambda (k) (tui-handle-key! ts k)) '("!" " " "l" "s"))
    (check-equal "! at the start of the prompt is a mode" (ts-shell-mode ts) 'shared)
    (check-equal "the mark and the blank after it are not text" (ed-text ed) "ls")
    (receive (dock _r _c) (tui-render-dock ts 80 24 0)
      (check-true "the prompt shows the mark" (str-prefix? " ! ls" (strip-terminal-sequences (cadr dock)))))
    (tui-handle-key! ts 'home)
    (tui-handle-key! ts "!")
    (check-equal "a second ! keeps it from the model" (ts-shell-mode ts) 'private)
    (tui-handle-key! ts 'backspace)
    (tui-handle-key! ts 'backspace)
    (check-equal "backspace at the start takes the marks back" (ts-shell-mode ts) #f)
    (check-equal "and leaves the text" (ed-text ed) "ls")
    (ed-text-set! ed "")
    (ed-cursor-set! ed 0)
    (for-each (lambda (k) (tui-handle-key! ts k)) '("/" "l" "o"))
    (check-equal "/lo could become two commands" (map car (tui-completions ts)) '("/login" "/logout"))
    (check-equal "an empty session shows the mark, the leash and the name" (vector-length (tui-build-transcript-lines ts 80)) 12)
    (check-equal "a narrow terminal gets the collar alone" (length (render-startup-header "collar" 40)) 10)
    (check-equal "and a terminal narrower than the collar gets nothing" (render-startup-header "collar" 12) '())
    (check-true "the name is in the wide mark"
                (str-contains? (strip-terminal-sequences (list-ref (render-startup-header "collar" 80) 4)) "▄▀▀ ▄▀▄ █ █ ▄▀█ █▀"))
    (check-true "its line is one run of one colour"
                (str-contains? (list-ref (render-startup-header "collar" 80) 8) "let your agent off the leash."))
    (tui-append-item! ts (vector 'notice "x" #f))
    (check-equal "and gives the rows back with the first thing said" (vector-length (tui-build-transcript-lines ts 80)) 2)
    (check-true "the answer starts where commands do"
                (str-prefix? "   answer" (strip-terminal-sequences (car (render-markdown "answer" 60 (gutter-width))))))
    (receive (rows mark) (thought-rows "a thought\nand more" #t 60)
      (check-equal "a thought in full stands under the ~ mark"
                   (map strip-terminal-sequences rows) '(" ~ a thought" "   and more"))
      (check-equal "rendering resumes at the start of the last line" mark '#(10 1 #f)))
    (receive (rows mark) (thought-rows "a thought\nand more" #f 60)
      (check-equal "manually folding a visible thought leaves no line count"
                   (map strip-terminal-sequences rows) '(" + thought"))
      (check-equal "a folded thought has no resume mark" mark #f))
    (check-equal "a folded thought has the label that stood beside the spinner, or its own title"
                 (map (lambda (it)
                        (receive (rows _) (thought-rows (vector-ref it 2) #f 60 #f (thought-label it))
                          (strip-terminal-sequences (car rows))))
                      (list (vector 'assistant "" "hm" "Touching grass...")
                            (vector 'assistant "" "**Reading the goal loop**\n\nThe check runs first." "Touching grass...")
                            (vector 'assistant "" "**Note** that it runs first." "Rubber ducking...")))
                 '(" + Touched grass" " + Read the goal loop" " + Rubber ducked"))
    (receive (rows mark) (thought-rows "  \n" #t 60)
      (check-equal "a blank thought has no rows" rows '())
      (check-equal "a blank thought has no resume mark" mark #f))
    (receive (dock cur-r _c) (tui-render-dock ts 80 24 0)
      (check-equal "the commands are listed above the prompt" (length dock) 5)
      (check-true "each with what it does" (str-contains? (strip-terminal-sequences (list-ref dock 1)) "sign in"))
      (check-equal "the cursor stays on the prompt" cur-r 3))
    (tui-handle-key! ts 'down)
    (tui-handle-key! ts 'tab)
    (check-equal "tab completes to the command the list points at" (ed-text ed) "/logout ")
    (check-equal "a completed command is no longer listed" (tui-completions ts) '()))
  ;; A command of your own runs beside the model. While the model works, Enter steers its
  ;; output into the run and Alt+Enter queues it after the run, and neither is shown as a
  ;; queued message; when the model is idle the output goes into the transcript. Esc stops
  ;; the model first, then your command.
  (let* ((cfg (load-config '()))
         (ts (tui-state-new cfg 80 24 #f))
         (ed (ts-editor ts))
         (run! (lambda (cmd key) (for-each (lambda (k) (tui-handle-key! ts k)) (list "!" cmd key))))
         (finish! (lambda ()
                    (let ((sj (vector-ref (ts-user-job ts) 0)))
                      (let wait ((n 0)) (unless (or (shell-job-pump! sj) (> n 400)) (sleep-ms 5) (wait (+ n 1))))
                      (tui-finish-user-job! ts)))))
    (cfg-shell-set! cfg "sh")
    (ts-phase-set! ts 'streaming)
    (run! "printf steered" 'enter)
    (check-true "while the model works, ! runs at once" (and (ts-user-job ts) #t))
    (run! "printf second" 'enter)
    (check-equal "one command of yours at a time: the second stays in the prompt" (ed-text ed) "printf second")
    (ed-text-set! ed "") (ed-cursor-set! ed 0) (ts-shell-mode-set! ts #f)
    (finish!)
    (check-true "Enter: its output steers the run"
                (and (= (length (ts-steer-queue ts)) 1) (str-contains? (cdar (ts-steer-queue ts)) "steered")))
    (receive (dock _r _c) (tui-render-dock ts 80 24 0)
      (check-true "and is not shown as a queued message"
                  (not (any (lambda (l) (str-contains? l "ran this myself")) dock))))
    (tui-handle-key! ts 'alt-up)
    (check-true "and is not taken back into the prompt"
                (and (= (length (ts-steer-queue ts)) 1) (string=? (ed-text ed) "") (not (tui-has-queued? ts))))
    (run! "printf queued" 'alt-enter)
    (finish!)
    (check-true "Alt+Enter: its output follows the run"
                (and (= (length (ts-followup-queue ts)) 1) (str-contains? (cdar (ts-followup-queue ts)) "queued")))
    (run! "!printf private" 'enter)
    (finish!)
    (check-equal "!! runs at once too, and the model gets none of it"
                 (list (length (ts-steer-queue ts)) (length (ts-followup-queue ts))) '(1 1))
    (run! "sleep 5" 'enter)
    (tui-handle-key! ts 'esc)
    (check-true "esc stops the model and leaves your command running"
                (and (eq? (ts-phase ts) 'idle) (ts-user-job ts) #t))
    (check-true "which keeps the spinner turning" (and (tui-working? ts) #t))
    (let ((tr (json->string (ss-items-vec (ts-session ts)))))
      (check-true "the output of the commands before goes into the transcript, unseen"
                  (and (str-contains? tr "printf steered") (str-contains? tr "printf queued")
                       (null? (ts-steer-queue ts)) (null? (ts-followup-queue ts)) (string=? (ed-text ed) "")
                       (not (any (lambda (it) (eq? (vector-ref it 0) 'user)) (ts-items ts))))))
    (let ((it (vector-ref (ts-user-job ts) 1)))
      (tui-handle-key! ts 'esc)
      (check-equal "esc again stops your command" (list (ts-user-job ts) (vector-ref it 10)) '(#f cancelled)))
    (run! "printf idle" 'enter)
    (finish!)
    (let* ((v (ss-items-vec (ts-session ts)))
           (last (vector-ref v (- (vector-length v) 1))))
      (check-true "with the model idle, its output goes into the transcript and starts no turn"
                  (and (str-contains? (json->string last) "printf idle")
                       (null? (ts-steer-queue ts)) (null? (ts-followup-queue ts))
                       (eq? (ts-phase ts) 'idle)))))
  ;; Stop at the budget check, after delivery but before any network request.
  (let* ((cfg (load-config '())) (ts (tui-state-new cfg 80 24 #f)))
    (cfg-shell-set! cfg "sh")
    (let* ((ss (tui-ensure-session! ts)) (prov (ss-provider ss))
           (cmd "printf 'finished %s' 'test-password'")
           (call (vector "live" "sh" `(("command" . ,cmd)) "{}"))
           (later (vector "later" "sh" `(("command" . ,cmd)) "{}")))
      (ss-budget-set! ss 0.01)
      (ss-total-cost-set! ss 1.0)
      (session-append-user! ss "start")
      (session-append-assistant! ss "" "" (list call later))
      (ts-pending-tcs-set! ts (list call later))
      (tui-start-next-tool! ts)
      (ts-ephemeral-secrets-set! ts '(("password" . "test-password")))
      (let ((sj (car (ts-tool-job ts))))
        (ts-in-buf-set! ts "send now\x18\x13")
        (tui-drain-input! ts)
        (check-true "force-send transfers the same shell, without stopping it"
                    (and (not (ts-tool-job ts)) (ts-user-job ts) (eq? sj (vector-ref (ts-user-job ts) 0))))
        (let ((text (json->string (ss-items-vec ss))))
          (check-true "force-send skips remaining commands"
                      (and (null? (ts-pending-tcs ts)) (str-contains? text skipped-result)))
          (check-true "the running call has a result before the new prompt"
                      (< (str-index-of text "Still running") (str-index-of text "send now"))))
        (ts-phase-set! ts 'streaming)
        (let wait ((n 0)) (unless (or (shell-job-pump! sj) (> n 400)) (sleep-ms 5) (wait (+ n 1))))
        (tui-finish-user-job! ts)
        (check-true "background output follows once, without the password"
                    (and (= 1 (length (ts-followup-queue ts)))
                         (str-contains? (cdar (ts-followup-queue ts)) "finished")
                         (not (str-contains? (cdar (ts-followup-queue ts)) "test-password")))))
      (tui-apply-model! ts prov "queue-a" "high" #f)
      (tui-handle-key! ts "first") (tui-handle-key! ts 'enter)
      (tui-apply-model! ts prov "queue-b" #f #f)
      (tui-handle-slash! ts "/thinking low")
      (tui-handle-key! ts "second") (tui-handle-key! ts 'enter)
      (let ((active (tui-active-settings ts)))
        (ts-retry-set! ts (cons (make-retries 0 0 0 0) 0))
        (tui-tick-async! ts)
        (check-equal "retry keeps the original settings" (tui-active-settings ts) active)
        (check-equal "retry leaves the selection pending" (tui-selected-settings ts) (list prov "queue-b" "low")))
      (tui-deliver-steering! ts)
      (check-equal "first prompt keeps its model and thinking" (tui-active-settings ts) (list prov "queue-a" "high"))
      (check-equal "different settings split the request" (length (ts-steer-queue ts)) 1)
      (tui-deliver-steering! ts)
      (check-equal "thinking applies to the selected model" (tui-active-settings ts) (list prov "queue-b" "low"))))
  ;; /export
  (let ((tool (make-tool-item "c1" "sh" "cat x" 10 'error "```\nin\n```" #t)))
    (vector-set! tool 10 1)
    (check-equal "the conversation as markdown: no thoughts, no notices, a fence that holds"
                 (items->markdown "a\nname" (list (vector 'user "hi " #f)
                                                  (vector 'assistant "" "hm" "Pondering...")
                                                  tool
                                                  (vector 'notice "x" #f)
                                                  (vector 'assistant "Done." "" "")))
                 "# a name\n\n## User\n\nhi\n\n````\n$ cat x\n```\nin\n```\n````\n\nexit: 1\n\n## Model\n\nDone.\n"))
  (let* ((dir (create-temporary-directory)) (path (make-pathname dir "out.md"))
         (ts (tui-state-new (load-config '()) 80 24 #f))
         (notice (lambda () (vector-ref (last (ts-items ts)) 1))))
    (tui-ensure-session! ts)
    (ts-items-set! ts (list (vector 'user "hi" #f)))
    (tui-handle-slash! ts (string-append "/export " path))
    (check-equal "/export writes the file for you alone"
                 (list (notice) (bitwise-and (file-permissions path) #o777))
                 (list (string-append "Exported to `" path "`") #o600))
    (tui-handle-slash! ts (string-append "/export " path))
    (check-true "and does not replace one" (str-contains? (notice) "exists"))
    (delete-directory dir #t))

  ;; Vi keys. A case is a prompt, the keys after Esc, and the prompt then, with | at the cursor.
  (let* ((ts (tui-state-new (load-config '()) 80 24 #f)) (ed (ts-editor ts))
         (key (lambda (k) (tui-handle-key! ts (if (string=? k "\x1b") 'esc k))))
         (keys (lambda (s)
                 (let loop ((i 0))
                   (when (< i (string-length s))
                     (receive (_ next) (utf8-decode-at s i) (key (substring s i next)) (loop next))))))
         (shown (lambda () (string-append (substring (ed-text ed) 0 (ed-cursor ed)) "|" (substring (ed-text ed) (ed-cursor ed)))))
         (run (lambda (text ks)
                (set! *vim-pending* #f)
                (set! *vim-change* #f)
                (ed-text-set! ed text)
                (ed-cursor-set! ed (string-length text))
                (tui-handle-key! ts 'esc)
                (keys ks)
                (shown))))
    (set! *vim-keys?* #t)
    (for-each
     (lambda (c) (check-equal (string-append "vi " (car c) " " (cadr c)) (run (car c) (cadr c)) (caddr c)))
     '(("one two" "" "one tw|o") ("one two" "0" "|one two") ("one two" "bb" "|one two")
       ("one two" "0w" "one |two") ("one two" "0e" "on|e two") ("one two" "0ee" "one tw|o")
       ("a.b  c" "0w" "a|.b  c") ("one two" "0dw" "|two") ("one two" "dw" "one t|w")
       ("one two" "bdw" "one| ") ("one two" "0cwx" "x| two") ("one two" "ciwx" "one x|")
       ("one two" "0lD" "|o") ("one two" "0x" "|ne two") ("one two" "xp" "one tw|o")
       ("one two" "Ax" "one twox|") ("one two" "Ix" "x|one two") ("  a" "^" "  |a")
       ("a\nb\nc" "kdd" "a\n|c") ("a\nb\nc" "dd" "a\n|b") ("a" "dd" "|") ("a\nb" "yyggp" "a\n|b\nb")
       ("a\nb" "ggddp" "b\n|a") ("a\nb" "Ox" "a\nx|\nb") ("a\nb" "ggox" "a\nx|\nb") ("a\nb" "Gccx" "a\nx|")
       ("one two" "0dwu" "|one two") ("one two" "dq" "one tw|o") ("hé" "x" "|h") ("éa" "0x" "|a")
       ;; counts
       ("one two three" "02w" "one two |three") ("one two three" "0d2w" "|three") ("one two three" "02dw" "|three")
       ("one two three" "0c2wx" "x| three") ("abcdef" "03x" "|def") ("a\nb\nc" "gg2dd" "|c") ("a\nb\nc" "gg9dd" "|")
       ("b" "3aa\x1b" "baa|a") ("a" "2ob\x1b" "a\nb\n|b") ("abc" "0xxx3u" "|abc") ("a\nb\nc" "2G" "a\n|b\nc")
       ("a\nb\nc" "ggdj" "|c") ("a" "dj" "|a") ("ab" "0yl3p" "aaa|ab")
       ;; f F t T ; ,
       ("a,b,c" "0f," "a|,b,c") ("a,b,c" "0f,;" "a,b|,c") ("a,b,c" "02f," "a,b|,c") ("a,b,c" "0fz" "|a,b,c")
       ("a,b,c" "0t,;" "a,|b,c") ("a,b,c" "F," "a,b|,c") ("a,b,c" "T,;" "a,|b,c") ("a,b,c" "F,;," "a,b|,c")
       ("a,b,c" "0dt," "|,b,c") ("a,b,c" "0df," "|b,c") ("hé é" "0fé" "h|é é") ("a\nb,c" "ggf," "|a\nb,c")
       ;; r and the dot
       ("abc" "0rx" "|xbc") ("abc" "02rx" "x|xc") ("abc" "04rx" "|abc") ("hé" "rx" "h|x") ("a b c" "0rxw." "x |x c")
       ("one two three" "0dw." "|three") ("one two" "0cwx\x1bw." "x |x") ("aaaa" "0x2." "|a") ("a" "Ab\x1b.." "abb|b")
       ("one two" "0cwx y\x1bu" "|one two") ("one" "." "on|e")
       ;; W B E
       ("a.b c.d" "0W" "a.b |c.d") ("a.b c.d" "B" "a.b |c.d") ("a.b c.d" "0E" "a.|b c.d") ("a.b c.d" "0dW" "|c.d")
       ;; text objects
       ("say \"hi you\" now" "0ci\"x" "say \"x|\" now") ("say \"hi\" now" "0da\"" "say |now") ("\"\"" "0ci\"x" "\"x|\"")
       ("f(a, (b))" "0fadi(" "f(|)") ("f(a)" "da(" "|f") ("a{b}c" "0fbci{x" "a{x|}c") ("a)" "0di(" "|a)")
       ("one two three" "0wdaw" "one |three") ("one two" "daw" "on|e") ("a.b c" "0diW" "| c")
       ;; visual mode
       ("one two" "0vd" "|ne two") ("one two" "0ved" "| two") ("one two" "0vlly$p" "one twoon|e")
       ("a\nb\nc" "ggVjd" "|c") ("a\nb\nc" "ggVjcx" "x|\nc") ("a\nb\nc\nd" "ggVjd." "|") ("one two" "0wviwcx" "one x|")
       ("one two" "0vrx" "|xne two") ("abc" "0vly2lvp" "ab|ab") ("a b c" "0vd." "|b c") ("one two" "0v\x1bx" "|ne two")
       ("one two" "0wvbod" "|wo") ("a\nb" "ggvjrx" "|x\nx")))
    (check-true "the mode is shown at the left"
                (receive (rows _ _c) (editor-render ed 40 #f #f) (str-prefix? "N" (strip-terminal-sequences (car rows)))))
    (run "one two" "0vll")
    (check-equal "visual mode shows what is selected"
                 (receive (rows _ _c) (editor-render ed 40 #f #f)
                   (list (str-prefix? "V" (strip-terminal-sequences (car rows)))
                         (length (string-split (string-append " " (str-replace-all (car rows) "\x1b[7m" "\x01") " ") "\x01"))))
                 '(#t 4))
    (tui-take-paste! ts "x")
    (keys "d")
    (check-equal "a selection ends when the text changes" (ed-text ed) "onxe two")
    (tui-handle-key! ts 'ctrl-c)
    (keys "i")
    (check-equal "an emptied prompt is in insert mode" (shown) "i|")
    (tui-handle-key! ts 'ctrl-c)
    (ts-content-vec-set! ts (make-vector 100 "row"))
    (ts-scroll-top-set! ts 50)
    (tui-handle-key! ts 'esc)
    (let ((at (lambda (s) (keys s) (ts-scroll-top ts))))
      (check-equal "in an empty prompt k, j, gg and G scroll"
                   (let* ((a (at "3k")) (b (at "j")) (c (at "gg")) (d (at "G"))) (list a b c d))
                   (list 47 48 0 (- 100 (tui-viewport-height ts)))))
    (check-true "and it says what the keys do"
                (receive (rows _ _c) (editor-render ed 80 #t #f) (str-contains? (car rows) "ctrl+c cancels")))
    (keys "/ro")
    (check-equal "/ finds" (and *find* (vector-ref *find* 0)) "ro")
    (tui-handle-key! ts 'esc)
    (check-equal "and leaves the prompt as it was" (list *find* *vim-pending* (ed-text ed)) '(#f "" ""))
    (keys "i")
    (tui-ensure-session! ts)
    (ts-phase-set! ts 'streaming)
    (tui-handle-key! ts 'esc)
    (tui-handle-key! ts 'esc)
    (check-equal "Esc does not stop a run" (list (ts-phase ts) *vim-pending*) '(streaming ""))
    (tui-handle-key! ts 'ctrl-c)
    (check-equal "Ctrl+C does" (ts-phase ts) 'idle)
    (keys "ii")
    (set! *vim-keys?* #f)
    (tui-handle-key! ts 'esc)
    (keys "x")
    (check-equal "without the setting the keys are text" (shown) "ix|"))

  ;; Ctrl+F
  (check-equal "a match is found by its columns, in any case, across colours and wide characters"
               (find-spans (string-append "\x1b[31m日 Err\x1b[0mor, error") "ERR") '((3 . 6) (10 . 13)))
  (let* ((ts (tui-state-new (load-config '()) 60 12 #f))
         (upto (lambda (n) (let loop ((i (- n 1)) (l '())) (if (< i 0) l (loop (- i 1) (cons i l))))))
         (type (lambda (s) (for-each (lambda (c) (tui-handle-key! ts (string c))) (string->list s))))
         (frame (lambda ()
                  (ts-content-vec-set! ts (tui-build-transcript-lines ts 59))
                  (receive (dock _ _r) (tui-render-dock ts 60 12 0) (strip-terminal-sequences (cadr dock)))))
         (at (lambda ()
               (let ((m (vector-ref *find* 2)))
                 (list (list-ref (string-split (strip-terminal-sequences (vector-ref (ts-content-vec ts) (car m))) " ") 1)
                       (cadr m)))))
         (keys (lambda ks (for-each (lambda (k) (tui-handle-key! ts k)) ks) (at)))
         (vi? *vim-keys?*))
    (set! *vim-keys?* #f)
    ;; Needle in rows 0, 10, 20 and 30, two times in row 20
    (ts-items-set! ts (map (lambda (i)
                             (vector 'user (string-append "r" (number->string i)
                                                          (cond ((= i 20) " Needle needle") ((= (modulo i 10) 0) " Needle") (else " hay")))
                                     #f))
                           (upto 40)))
    (frame)
    (tui-scroll-by! ts 1000)
    (tui-handle-key! ts 'ctrl-f)
    (type "nee")
    (check-equal "typing goes to the nearest match above" (at) '("r30" 7))
    (check-true "and says which of how many it is" (str-contains? (frame) "find nee  5 of 5 · ↑↓ move · esc close"))
    (check-true "its row is on the screen"
                (let ((row (car (vector-ref *find* 2))) (top (ts-scroll-top ts)))
                  (and (>= row top) (< row (+ top (tui-viewport-height ts))))))
    (check-equal "enter goes to the match before, also in the same row"
                 (list (keys 'enter) (keys 'enter) (keys 'enter)) '(("r20" 14) ("r20" 7) ("r10" 7)))
    (check-equal "down to the one after" (list (keys 'down) (keys 'down)) '(("r20" 7) ("r20" 14)))
    ;; R stands for a cell in reverse, U for one that is underlined
    (let ((screen (vector (vector-ref (ts-content-vec ts) (car (vector-ref *find* 2))) "nee \x1b[4mx\x1b[24m \x1b[31mnee nee\x1b[0m nee"))
          (cells (lambda (line)
                   (let loop ((i 0) (on '()) (acc '()))
                     (let ((end (and (< i (string-length line)) (ansi-seq-end line i))))
                       (cond ((= i (string-length line)) (list->string (reverse acc)))
                             (end (let ((seq (substring line i end)))
                                    (loop end
                                          (cond ((member seq '("\x1b[7m" "\x1b[4m")) (cons seq on))
                                                ((string=? seq "\x1b[27m") (filter (lambda (s) (not (string=? s "\x1b[7m"))) on))
                                                ((string=? seq "\x1b[24m") (filter (lambda (s) (not (string=? s "\x1b[4m"))) on))
                                                ((string=? seq "\x1b[0m") '())
                                                (else on))
                                          acc)))
                             (else (loop (+ i 1) on
                                         (cons (cond ((member "\x1b[7m" on) #\R) ((member "\x1b[4m" on) #\U) (else (string-ref line i))) acc)))))))))
      (find-mark! screen (car (vector-ref *find* 2)) 2)
      (check-true "the match it is at is in reverse, the other in its row underlined"
                  (str-contains? (strip-terminal-sequences (cells (vector-ref screen 0))) "r20 UUUdle RRRdle"))
      (check-equal "every other match is underlined, also after one that is" (cells (vector-ref screen 1)) "UUU U UUU UUU UUU"))
    (check-equal "down goes round at the last, up at the first"
                 (list (keys 'down) (keys 'down) (keys 'up)) '(("r30" 7) ("r0" 6) ("r30" 7)))
    (type "d")
    (check-equal "typing on stays at a match that still fits" (at) '("r30" 7))
    (set! *vim-keys?* #t)
    (keys 'up)
    (check-true "with vi keys, n and N are named once they move" (str-contains? (frame) "find need  4 of 5 · n N move · esc close"))
    (check-equal "n goes to the match before, N to the one after" (list (keys "n") (keys "N") (keys "N")) '(("r20" 7) ("r20" 14) ("r30" 7)))
    (type "ln")
    (check-equal "after more text n is a letter again" (vector-ref *find* 0) "needln")
    (set! *vim-keys?* #f)
    (for-each (lambda (k) (tui-handle-key! ts k)) '(backspace backspace enter "n"))
    (check-equal "without vi keys it always is" (vector-ref *find* 0) "needn")
    (tui-handle-key! ts 'backspace)
    (set! *vim-keys?* vi?)
    (type "x")
    (check-true "no match says so" (str-contains? (frame) "no match · esc close"))
    (tui-handle-key! ts 'backspace)
    (check-true "backspace finds again" (vector-ref *find* 2))
    (tui-take-paste! ts "\n")
    (check-equal "a paste goes to the search, not to the prompt" (ed-text (ts-editor ts)) "")
    (let ((top (ts-scroll-top ts)))
      (tui-handle-key! ts 'esc)
      (check-equal "esc closes the search and keeps the view" (list *find* (ts-scroll-top ts)) (list #f top))))

  ;; The window title says what needs you; a notification says what happened, in plain words
  (let* ((ts (tui-state-new (load-config '()) 80 24 #f))
         (plain (string-append (tui-project-name) ": collar"))
         (mark (lambda ()
                 (let ((t (tui-title ts)))
                   (substring t 0 (- (string-length t) (string-length plain)))))))
    (check-equal "the title: the directory by its last name, then the session" (tui-title ts) plain)
    (ts-phase-set! ts 'tool)
    (ts-secret-set! ts (vector "TOKEN" "why" "/nonexistent" "" 0))
    (let ((wait-mark (mark)))
      (ts-secret-set! ts #f)
      (ts-phase-set! ts 'streaming)
      (check-equal "a mark while collar waits for you, or works"
                   (list wait-mark (mark))
                   '("? " "◦ ")))
    (ts-phase-set! ts 'idle)
    (tui-run-begin! ts)
    (tui-run-end! ts #f)
    (check-equal "a run that is done leaves ✓" (mark) "✓ ")
    (tui-handle-key! ts 'focus-out)
    (check-equal "which stays while you are away" (mark) "✓ ")
    (tui-handle-key! ts 'focus-in)
    (check-equal "and goes when you come back" (mark) "")
    (tui-run-begin! ts)
    (tui-run-end! ts #f #t)
    (check-equal "a run that failed leaves ×" (mark) "× ")
    (tui-handle-key! ts "x")
    (check-equal "which a key takes away" (mark) "")
    (ts-phase-set! ts 'streaming)
    (tui-run-begin! ts)
    (tui-handle-key! ts 'esc)
    (check-equal "a run you stop with esc leaves ▪" (mark) "▪ ")
    (tui-take-paste! ts "next")
    (check-equal "which a paste also takes away" (mark) "")
    (ts-items-set! ts (list (vector 'assistant "old answer" "" "")
                            (vector 'assistant "\n  **Both** fixed in `tui.scm`.\nAnd more." "" "")))
    (check-equal "a notification has the first line of the answer, without markdown marks"
                 (tui-last-line ts 'assistant) "Both fixed in tui.scm."))

  ;; What a command asks you for is wrapped in full, and scrolls on a short screen while input stays put
  (let* ((ts (tui-state-new (load-config '()) 80 10 #f))
         (p1 "To push the release tag to github.com/74k1/collar I need a token with repo scope.")
         (p2 "It is kept for this session only, and the model never sees what you type. Final marker ZZZ.")
         (why (string-append p1 "\n" p2))
         (cmd "$ sudo nixos-rebuild switch --flake /etc/nixos#hostname --option eval-cache false --show-trace --verbose")
         (joined (lambda (rows) (str-join (map (lambda (r) (str-trim (strip-terminal-sequences r))) rows) " "))))
    (ts-secret-set! ts (vector "GITHUB_TOKEN" why "/nonexistent" "" 0))
    (let ((rs (credential-render ts 60 30)))
      (check-true "a secret's reason is shown in full, wrapped across paragraphs"
                  (and (str-contains? (joined rs) p1)
                       (str-contains? (joined rs) p2)
                       (not (any (lambda (r) (str-suffix? "…" (strip-terminal-sequences r))) rs)))))
    (let ((top-rs (map strip-terminal-sequences (credential-render ts 60 10))))
      (check-true "on a short screen the input row stays and the scroll hint appears"
                  (and (any (lambda (r) (str-contains? r "┃")) top-rs)
                       (any (lambda (r) (str-contains? r "↑↓ scroll (")) top-rs)
                       (not (str-contains? (joined top-rs) "Final marker ZZZ.")))))
    (tui-handle-key! ts "s")
    (tui-handle-key! ts "e")
    (tui-handle-key! ts 'page-down)
    (tui-handle-key! ts 'page-down)
    (let ((bot-rs (map strip-terminal-sequences (credential-render ts 60 10))))
      (check-true "scrolling reaches the end of the reason without losing masked input"
                  (and (str-contains? (joined bot-rs) "Final marker ZZZ.")
                       (any (lambda (r) (str-contains? r "••")) bot-rs))))
    (tui-handle-key! ts 'page-up)
    (tui-handle-key! ts 'page-up)
    (check-equal "scrolling back up returns to the top" (vector-ref (ts-secret ts) 4) 0)
    (ts-secret-set! ts #f)
    (ts-askpass-set! ts (vector "[sudo] password for rastim:" "/nonexistent" "/nonexistent" "" #f cmd #f))
    (check-true "the command that asks for a password is wrapped, not cut"
                (str-contains? (joined (credential-render ts 60 30)) cmd))
    ;; A long command is shut at the row that asks; the password prompt is always there
    (let* ((numbered (lambda (from n)
                        (let loop ((i (+ from n -1)) (acc '()))
                          (if (< i from) acc (loop (- i 1) (cons (string-append "echo line" (number->string i)) acc))))))
           (long (str-join (append (numbered 100 40) '("sudo -A bash apply.sh") (numbered 200 8)) "\n"))
           (shown (lambda () (map (lambda (r) (str-trim (strip-terminal-sequences r))) (credential-render ts 80 40))))
           (shut '("+ Password prompt · ^O show the whole command"
                   "sudo -A bash apply.sh" "echo line200" "echo line201" "echo line202" "echo line203"
                   "[sudo] password for tim:"))
           (shut? (lambda () (let ((rs (member (car shut) (shown)))) (and rs (equal? (take rs 7) shut))))))
      (ts-askpass-set! ts (vector "[sudo] password for tim:" "/nonexistent" "/nonexistent" "" #f long #f))
      (check-true "a long command is shut at the row that asks, above the password prompt" (shut?))
      (tui-handle-key! ts 'up)
      (check-true "it scrolls while shut" (and (member "echo line139" (shown)) (not (member "echo line203" (shown)))))
      (tui-handle-key! ts "p")
      (tui-handle-key! ts 'ctrl-o)
      (check-true "ctrl+o opens it and keeps what was typed"
                  (let ((rs (shown)))
                    (and (member "- Password prompt · ^O show less" rs) (member "echo line120" rs)
                         (member "echo line207" rs) (member "[sudo] password for tim:" rs)
                         (string=? (vector-ref (ts-askpass ts) 3) "p"))))
      (ts-rows-set! ts 40)
      (tui-handle-mouse! ts 0 5 (tui-viewport-height ts) #f)
      (tui-handle-mouse! ts 0 5 (tui-viewport-height ts) #t)
      (check-true "a click on it shuts it again, at the row that asks" (shut?))
      (vector-set! (ts-askpass ts) 5 (str-join (numbered 100 40) "\n"))
      (vector-set! (ts-askpass ts) 4 #f)
      (check-true "a command that names neither sudo nor ssh shows its end" (and (member "echo line139" (shown)) #t)))
    ;; Request files from children must be bounded regular files, never symlinks
    (let* ((req-dir (make-pathname *test-tmp* "req-bounds"))
           (ok-file (make-pathname req-dir "ok"))
           (big-file (make-pathname req-dir "big"))
           (sym-file (make-pathname req-dir "sym")))
      (mkdir-p-mode! req-dir #o700)
      (write-file-atomic! ok-file "hello" #o600)
      (write-file-atomic! big-file "hello!" #o600)
      (create-symbolic-link ok-file sym-file)
      (check-equal "read-request-file accepts a regular file at the limit" (read-request-file ok-file 5) "hello")
      (check-equal "read-request-file rejects a file past the limit" (read-request-file big-file 5) #f)
      (check-equal "read-request-file refuses symlinks" (read-request-file sym-file 5) #f)))

  ;; collar name: the model names the session, taken before its next request; your /name stays
  (let* ((cfg (load-config '()))
         (ts (tui-state-new cfg 80 24 #f)))
    (cfg-session-dir-set! cfg (make-pathname *test-tmp* "named-by-model"))
    (let ((ss (tui-ensure-session! ts)))
      (session-append-user! ss "oki can we also get one more thing")
      (check-equal "collar name outside a session is misuse" (name-main '("x")) 2)
      (set-environment-variable! "COLLAR_SESSION" (ss-dir ss))
      (check-equal "collar name without words is misuse" (name-main '()) 2)
      (check-equal "collar name leaves the name" (name-main '("fix" "the" "TERM" "check")) 0)
      (session-ingest-name! ss)
      (check-equal "which replaces the first prompt's name before the next request"
                   (list (ss-name ss) (ss-named? ss)) '("fix the TERM check" #f))
      (check-equal "collar name accepts -- before words starting with -" (name-main '("--" "--leash" "fails" "open")) 0)
      (session-ingest-name! ss)
      (check-equal "which becomes the session name" (ss-name ss) "--leash fails open")
      (check-equal "collar name strips escapes and keeps only the first line"
                   (name-main '("clean\x1b]2;bad\x07title\nsecond line")) 0)
      (session-ingest-name! ss)
      (check-equal "sanitized single-line name is kept" (ss-name ss) "cleantitle")
      (tui-handle-slash! ts "/name mine")
      (check-equal "a session you named refuses another name" (name-main '("other")) 1)
      (write-file-atomic! (make-pathname (ss-dir ss) "name.req") "other" #o600)
      (session-ingest-name! ss)
      (check-equal "and keeps yours while removing the pending request"
                   (list (ss-name ss) (file-exists? (make-pathname (ss-dir ss) "name.req")))
                   '("mine" #f))
      (unset-environment-variable! "COLLAR_SESSION")))

  ;; Paths: Tab completes the word before the cursor, the prompt draws the ones that exist
  (let* ((d (make-pathname *test-tmp* "pc"))
         (ts (tui-state-new (load-config '()) 80 24 #f))
         (ed (ts-editor ts))
         (type! (lambda (s) (ed-text-set! ed s) (ed-cursor-set! ed (string-length s))))
         (listed? (lambda (name)
                    (receive (dock _r _c) (tui-render-dock ts 80 24 0)
                      (any (lambda (r) (str-prefix? name (str-trim (strip-terminal-sequences r)))) dock)))))
    (mkdir-p-mode! (make-pathname d "alpha") #o700)
    (write-file-atomic! (make-pathname d "alps.txt") "" #o600)
    (write-file-atomic! (make-pathname d ".hidden") "" #o600)
    (check-equal "the paths a word could become: a directory with its /, dotfiles only when asked for"
                 (list (path-completions (string-append d "/al")) (path-completions (string-append d "/.h")))
                 (list (list (string-append d "/alpha/") (string-append d "/alps.txt"))
                       (list (string-append d "/.hidden"))))
    (check-equal "what several paths share ends before a split character"
                 (list (common-prefix '("src/text.scm" "src/tui.scm")) (common-prefix '("é1" "è2")))
                 '("src/t" ""))
    (type! (string-append "see " d "/al"))
    (tui-handle-key! ts 'tab)
    (check-equal "tab completes what the paths share" (ed-text ed) (string-append "see " d "/alp"))
    (tui-handle-key! ts 'tab)
    (check-equal "then steps through them" (ed-text ed) (string-append "see " d "/alpha/"))
    (check-true "which are listed above the prompt by name" (listed? "alps.txt"))
    (tui-handle-key! ts 'tab)
    (tui-handle-key! ts 'shift-tab)
    (check-equal "shift+tab steps back" (ed-text ed) (string-append "see " d "/alpha/"))
    (tui-handle-key! ts 'esc)
    (check-true "esc ends the steps" (not (listed? "alps.txt")))
    (type! (string-append "see " d "/alpha, not " d "/nope"))
    (check-equal "the prompt marks a word that names a directory, without its comma"
                 (prompt-path-spans (ed-text ed))
                 (list (cons 4 (+ 4 (string-length d) 6))))
    (receive (dock _r _c) (tui-render-dock ts 80 24 0)
      (check-true "paths use the accent" (any (lambda (r) (str-contains? r (theme-fg 'accent "a"))) dock)))
    (check-equal "a / alone is a path only in quotes"
                 (prompt-path-spans "a / b, \"/\" and '/', not \"/ either")
                 '((8 . 9) (16 . 17)))
    (let ((here (current-directory)))
      (change-directory d)
      (check-equal "a name in the working directory is a path only when written as one"
                   (prompt-path-spans "alpha ./alpha alps.txt ../pc/alps.txt")
                   '((6 . 13) (23 . 37)))
      (change-directory here))
    (check-equal "a first word with a second / or naming what exists is a path, not a command"
                 (map slash-command-text? (list "/settings" "/setings x" (string-append d "/alpha is it") "/dev why" "hi"))
                 '(#t #t #f #f #f)))


  ;;; 11. Background jobs
  (let ((id (job-start! (list "sh" "-c" "echo out; echo err >&2; exit 3") "echo out" "/sess/a")))
    (check-true "a job gets a number" (and id (> id 0)))
    (when id
      (let wait ((n 0))
        (when (and (< n 100) (eq? (job-state (job-read id)) 'running))
          (sleep-ms 50)
          (wait (+ n 1))))
      (let ((j (job-read id)))
        (check-equal "a finished job has exited" (job-state j) 'exited)
        (check-equal "its exit status is recorded" (job-rc j) 3)
        (check-equal "it knows its session" (job-session j) "/sess/a")
        (check-equal "its log holds stdout and stderr" (read-file-string (job-path id "log")) "out\nerr\n"))
      (check-equal "the meter names a job that ended"
                   (jobs-meter-note "/sess/a")
                   (string-append " | jobs: #" (number->string id) " exit 3"))
      (check-equal "and names it once" (jobs-meter-note "/sess/a") "")
      (check-equal "another session does not see it" (jobs-list "/sess/b") '())))
  (let ((id (job-start! (list "sleep" "30") "sleep 30" "/sess/a")))
    (check-true "a second job gets a number" (and id #t))
    (when id
      (check-equal "a job that has not ended is running" (job-state (job-read id)) 'running)
      (check-equal "the meter counts it" (jobs-meter-note "/sess/a") " | jobs: 1 running")
      (check-equal "wait gives up when its time is over" (wait-main (list "-t" "0.2" (number->string id))) 124)
      (check-equal "kill signals the job" (kill-main (list (number->string id))) 0)
      (check-equal "wait returns how it ended" (wait-main (list (number->string id))) 143)
      (check-equal "a job that ended cannot be signalled" (kill-main (list (number->string id))) 1)))

  (let* ((ts (tui-state-new (load-config '()) 80 24 #f))
         (other (job-start! '("sleep" "30") "other" "/sess/other")))
    (tui-handle-key! ts 'ctrl-d)
    (check-true "without a session, quit ignores all jobs" (ts-quit? ts))
    (ts-quit?-set! ts #f)
    (let* ((dir (ss-dir (tui-ensure-session! ts)))
           (id (job-start! '("sleep" "30") "own" dir)))
      (tui-handle-slash! ts "/quit")
      (check-true "quit counts only this session's running jobs"
                  (and (not (ts-quit? ts)) (ts-choice-prompt ts)
                       (str-contains? (str-join (choice-prompt-render ts 80) "\n") "1 background job")))
      (tui-handle-key! ts 'down)
      (tui-handle-key! ts 'esc)
      (check-equal "Esc cancels quitting without stopping the job"
                   (list (ts-choice-prompt ts) (ts-quit? ts) (job-state (job-read id))) '(#f #f running))
      (tui-handle-key! ts 'ctrl-c)
      (tui-handle-key! ts 'ctrl-c)
      (check-true "double Ctrl+C asks before quitting" (and (ts-choice-prompt ts) #t))
      (check-equal "quit prompt replaces the Ctrl+C hint" (ts-flash-msg ts) #f)
      (tui-handle-key! ts 'enter)
      (check-equal "Enter leaves the job running by default"
                   (list (ts-quit? ts) (job-state (job-read id))) '(#t running))
      (ts-quit?-set! ts #f)
      (tui-handle-key! ts 'ctrl-d)
      (tui-handle-key! ts 'down)
      (tui-handle-key! ts 'enter)
      (check-equal "Stop and quit sends TERM to the session job"
                   (list (ts-quit? ts) (wait-main (list "-t" "2" (number->string id)))) '(#t 143))
      (ts-quit?-set! ts #f)
      (tui-handle-slash! ts "/quit")
      (check-true "finished and foreign jobs do not delay quit" (ts-quit? ts))
      (check-equal "the other session's job still runs" (kill-main (list (number->string other))) 0)))

  ;;; 12. The shell collar runs, and what a command changed
  (check-true "the tool is a shell known by name" (and (member (current-shell) *shell-names*) #t))
  (let ((found *shell-path*))
    (set! *shell-path* "/opt/x/bin/zsh")
    (check-equal "the shell collar was started from runs from where it was found, and not as a login shell"
                 (shell-command-argv "zsh" "ls") '("/opt/x/bin/zsh" "-c" "ls"))
    (check-equal "another shell is looked up on PATH" (shell-command-argv "fish" "ls") '("fish" "-c" "ls"))
    (check-equal "Nushell hides table borders and row numbers before the command"
                 (shell-command-argv "nu" "ls")
                 '("nu" "--no-config-file" "-c" "$env.config.table.mode = \"none\"; $env.config.table.index_mode = \"never\";\nls"))
    (set! *shell-path* found))
  (check-true "a snapshot id is hex" (vcs-id? "a0fdca92b653d79dc183763280733af4a181b615"))
  (check-true "nothing else is one" (not (vcs-id? "a0fdca92b653d79dc183763280733af4a181b61; x")))
  (let ((repo (make-pathname tmp "repo"))
        (jjonly (make-pathname tmp "jjonly")))
    (mkdir-p-mode! (make-pathname repo ".git") #o700)
    (mkdir-p-mode! (make-pathname (list repo "a") "b") #o700)
    (let ((d (vcs-detect (make-pathname (list repo "a") "b"))))
      (check-true "git is found from a directory below" (and (vector? d) (string=? (vcs-root d) repo))))
    (mkdir-p-mode! (make-pathname jjonly ".jj/repo/store/git/objects") #o700)
    (let ((d (vcs-detect jjonly)))
      (check-true "non-colocated jj finds backing git store directly without invoking jj"
                  (and (vector? d) (string=? (vcs-root d) jjonly)
                       (str-suffix? "/.jj/repo/store/git" (vcs-git-dir d)))))
    (check-equal "no version control, nothing to ask" (vcs-detect "/") #f))
  (when (find-in-path "git")
    (let* ((repo (make-pathname tmp "gitrepo"))
           (sdir (make-pathname tmp "gitrepo-snap"))
           (run (lambda (cmd)
                  (let ((sj (shell-job-start! "t" "sh" (string-append "cd '" repo "' && " cmd) 20 '())))
                    (let loop ((n 0))
                      (if (or (shell-job-pump! sj) (> n 800))
                          (str-trim (shell-job-output-string sj))
                          (begin (sleep-ms 25) (loop (+ n 1)))))))))
      (mkdir-p-mode! repo #o700)
      (run "git init -q . && printf 'one\\ntwo\\n' > a.txt")
      (let* ((vcs (vcs-detect repo))
             (a (run (vcs-snapshot-command vcs sdir))))
        (run "printf 'one\\n2\\nthree\\n' > a.txt && printf 'x\\n' > b.txt")
        (let ((b (run (vcs-snapshot-command vcs sdir))))
          (check-true "read-only overlay snapshot is an id" (vcs-id? a))
          (check-true "a changed working copy is another" (and (vcs-id? b) (not (equal? a b))))
          (check-equal "the real index is left untouched" (run "git status --porcelain") "?? a.txt\n?? b.txt"))))

    (let* ((repo (create-temporary-directory))
           (run (lambda (cmd) (vcs-run-cmd (string-append "cd " (shell-word repo) " && " cmd))))
           (diff (lambda ()
                   (let ((r (vcs-run-cmd (string-append "PAGER=cat; export PAGER; set -- " (shell-word repo) "; " *diff-script*))))
                     (cons (car r) (strip-terminal-sequences (cdr r)))))))
      (run "git init -q . && echo one > a && git add a && git -c user.name=t -c user.email=t@t commit -q --no-gpg-sign -m a")
      (check-equal "/diff has nothing to show in a clean repository" (diff) '(#f . ""))
      (run "echo two > a && echo new > 'b c'")
      (let ((d (diff)))
        (check-equal "/diff shows a changed file and a new one"
                     (cons (car d) (map (lambda (s) (str-contains? (cdr d) s)) '("-one" "+two" "b/b c" "+new")))
                     '(#t #t #t #t #t)))
      (delete-directory repo #t)))
  ;; Verify vcs-detect works in both Git and JJ working copies without touching .git/.jj
  (for-each
   (lambda (kind)
     (when (and (find-in-path "git") (or (eq? kind 'git) (find-in-path "jj")))
       (let* ((cwd (current-directory))
              (repo (make-pathname tmp (string-append "overlay-" (symbol->string kind)))))
         (mkdir-p-mode! repo #o700)
         (change-directory repo)
         (let ((init (shell-job-start! "init" "sh" (if (eq? kind 'jj) "JJ_EDITOR=false jj git init ." "git init -q .") 10 '())))
           (let loop () (unless (shell-job-pump! init) (sleep-ms 10) (loop)))
           (check-equal "initialize an isolated working copy" (sj-exit-code init) 0))
         (check-true "vcs-detect finds overlay target" (vector? (vcs-detect repo)))
         (change-directory cwd))))
   '(git jj))

  ;; /settings Providers: add, edit, rename, delete, through the keys
  (let* ((ts (tui-state-new (load-config '()) 80 24 #f))
         (cfg (ts-cfg ts))
         (type! (lambda (s) (tui-handle-settings-key! ts s)))
         (press! (lambda (k) (tui-handle-settings-key! ts k)))
         (rows (lambda () (map (lambda (r) (vector-ref r 0)) (settings-tab-rows 4 cfg))))
         (go! (lambda (name) (ts-settings-set! ts (cons 4 (- (length (rows)) (length (member name (rows)))))))))
    (tui-handle-slash! ts "/login")
    (check-equal "/login opens the Providers tab" (ts-settings ts) '(4 . 0))
    (go! "+ add")
    (press! 'enter)
    (check-true "enter on + add opens the provider form" (and *provider-form* #t))
    (type! "openai")
    (press! 'enter)
    (check-true "a built-in provider's name is refused" (and (vector-ref *provider-form* 6) (= (vector-ref *provider-form* 0) 0)))
    (press! 'ctrl-u)
    (type! "local")
    (press! 'enter)
    (press! 'right)
    (check-equal "Right chooses the next API" (vector-ref *provider-form* 2) "openai-responses")
    (press! 'enter)
    (type! "ftp://x")
    (press! 'enter)
    (check-true "a base URL that is not http(s) is refused" (and (vector-ref *provider-form* 6) #t))
    (press! 'ctrl-u)
    (type! "http://127.0.0.1:8080/v1")
    (press! 'enter)
    (ts-in-buf-set! ts "\x1b[200~sk-local\n\x1b[201~")
    (tui-drain-input! ts)
    (check-equal "a key pasted into the form lands in it, without the newline" (vector-ref *provider-form* 4) "sk-local")
    (press! 'enter)
    (check-true "the last enter saves and closes the form" (not *provider-form*))
    (check-equal "the provider is in config.sexp" (assoc "local" (user-providers))
                 '("local" ("api" . "openai-responses") ("baseUrl" . "http://127.0.0.1:8080/v1")))
    (check-equal "its key is in auth.sexp" (sexp-ref (auth-get "local") 'key #f) "sk-local")
    (check-true "the key is not in config.sexp" (not (str-contains? (read-file-string (collar-user-config-path)) "sk-local")))
    (check-true "the running config has it" (and (assoc "local" (cfg-providers cfg)) #t))
    (receive (proto burl mod key pname hdrs) (begin (cfg-provider-set! cfg "local") (cfg-resolve-endpoint cfg))
      (check-equal "requests to it use the stored key" key "sk-local"))
    (cfg-provider-set! cfg #f)
    ;; rename, keeping the key
    (go! "local")
    (press! 'enter)
    (check-equal "enter on a saved provider fills the form" (vector-ref *provider-form* 3) "http://127.0.0.1:8080/v1")
    (press! 'ctrl-u)
    (type! "box")
    (for-each press! '(enter enter enter enter))
    (check-true "a rename moves the entry" (and (assoc "box" (user-providers)) (not (assoc "local" (user-providers)))))
    (check-equal "a rename moves the key" (sexp-ref (auth-get "box") 'key #f) "sk-local")
    (check-true "a rename leaves no key under the old name" (not (auth-get "local")))
    ;; editing a provider that had apiKeyFile/apiKeyEnv replaces them when a new key is saved,
    ;; and refreshes an active session immediately
    (let ((kf (make-pathname *test-tmp* "old-box.key")))
      (write-file-atomic! kf "sk-old-file\n" #o600)
      (set-environment-variable! "TEST_BOX_ENV_KEY" "sk-old-env")
      (save-user-providers!
       (list `("box" ("api" . "openai-chat") ("baseUrl" . "http://127.0.0.1:8080/v1")
               ("apiKeyFile" . ,kf) ("apiKeyEnv" . "TEST_BOX_ENV_KEY") ("models" "m1"))))
      (cfg-providers-set! cfg (layered-providers))
      (cfg-provider-set! cfg "box")
      (let ((ss (tui-ensure-session! ts)))
        (session-refresh-endpoint! ss cfg)
        (check-equal "before edit, active session uses apiKeyFile" (ss-api-key ss) "sk-old-file")
        (go! "box")
        (press! 'enter)
        (for-each press! '(enter enter enter))
        (type! "sk-new-auth")
        (press! 'enter)
        (let ((saved-box (cdr (assoc "box" (user-providers)))))
          (check-equal "saving a new key drops apiKeyFile and apiKeyEnv while keeping models"
                       (list (sexp-ref saved-box "apiKeyFile" #f)
                             (sexp-ref saved-box "apiKeyEnv" #f)
                             (sexp-ref saved-box "models" #f))
                       '(#f #f ("m1"))))
        (check-equal "active session refreshes to the new auth.sexp key immediately"
                     (ss-api-key ss) "sk-new-auth"))
      (ts-session-set! ts #f)
      (cfg-provider-set! cfg #f)
      (unset-environment-variable! "TEST_BOX_ENV_KEY")
      (delete-file kf))
    ;; delete takes two presses of Delete
    (go! "box")
    (press! 'delete)
    (check-true "one Delete only asks" (and (assoc "box" (user-providers)) #t))
    (press! 'delete)
    (check-true "a second Delete deletes the provider" (not (assoc "box" (user-providers))))
    (check-true "and its key" (not (auth-get "box")))
    (check-true "and the running config forgets it" (not (assoc "box" (cfg-providers cfg))))
    ;; typing filters the rows of every tab
    (tui-open-settings! ts 4)
    (type! "theme")
    (check-equal "a query finds a row of another tab, label matches first"
                 (car (map (lambda (tr) (vector-ref (cdr tr) 0)) (settings-shown-rows 4 cfg))) "theme")
    (press! 'backspace)
    (check-equal "backspace shortens the query" *settings-query* "them")
    (type! "zzz")
    (check-equal "a query that matches nothing shows no row" (settings-shown-rows 4 cfg) '())
    (press! 'esc)
    (check-true "Esc clears the query and keeps the panel open"
                (and (string=? *settings-query* "") (ts-settings ts) #t))
    (press! 'esc)
    (check-true "a second Esc closes it" (not (ts-settings ts)))
    (ts-settings-set! ts #f))

  ;;; 13. Long pastes, the end of a file, the jobs panel
  (let* ((cfg (load-config '()))
         (ts (tui-state-new cfg 80 24 #f))
         (long (str-join (make-list 12 "line") "\n")))
    (check-equal "a short paste is itself" (tui-fold-paste! ts "one\ntwo") "one\ntwo")
    (check-equal "a paste's last newline is not a line" (tui-pill-label ts (tui-fold-paste! ts (string-append long "\n"))) "[pasted #1 · 12 lines]")
    (let* ((pill (tui-fold-paste! ts long))
           (img (string-append (create-temporary-directory) "/shot.png"))
           (_ (write-file-atomic! img "\x89PNG pixels" #o600))
           (ipill (tui-pill-add! ts 'image img "image/png" "shot.png · 12 B"))
           (ed (ts-editor ts))
           (msg (string-append "see " pill " and " ipill)))
      (check-equal "a long paste is one character" (string-length pill) 4)
      (check-equal "which the prompt draws as its label" (tui-pill-label ts pill) "[pasted #2 · 12 lines]")
      (check-equal "the model gets the text and the image's label"
                   (tui-pills-expand ts msg 'model) (string-append "see " long " and [Image #1]"))
      (check-equal "typing a label is not a pill"
                   (tui-pills-expand ts "see [pasted #1 · 12 lines]" 'model) "see [pasted #1 · 12 lines]")
      (check-equal "an editor gets the text and the image's file"
                   (tui-pills-expand ts msg 'editor) (string-append "see " long " and [Image #1](" img ")"))
      (check-equal "and what comes back from it is pills again"
                   (tui-pills-fold ts (tui-pills-expand ts msg 'editor)) msg)
      (check-equal "the transcript shows the paste in a code block and the image on its own line"
                   (tui-pills-expand ts msg 'display)
                   (string-append "see \n```\n" long "\n```\n and \n![Image #1](<" img ">)\n"))
      (check-true "a fence is longer than any run of backticks in the paste"
                  (str-prefix? "\n````\n" (paste-code-block "a\n```\nb")))
      (check-equal "an image goes with a message that has its pill"
                   (map car (tui-take-images! ts #f msg)) '("image/png"))
      (check-equal "and not with one that only names it"
                   (tui-take-images! ts #f "see [Image #1]") '())
      (editor-insert! ed msg)
      (receive (rows r c) (editor-render ed 80 #f #t #f #f (lambda (ch) (tui-pill-label ts ch)))
        (check-true "the prompt draws the pills as labels"
                    (str-contains? (strip-terminal-sequences (car rows)) "see [pasted #2 · 12 lines] and [Image #1]")))
      (editor-backspace! ed)
      (check-equal "one backspace takes a pill away" (ed-text ed) (string-append "see " pill " and ")))
    (ts-jobs-panel-set! ts (vector 0 #f))
    (let ((rows (map strip-terminal-sequences (jp-render ts 80 30))))
      (check-true "the jobs panel lists the jobs" (and (any (lambda (r) (str-contains? r "exit 3")) rows) #t))
      (check-true "and shows the end of the picked job's log" (and (any (lambda (r) (str-contains? r "│ err")) rows) #t)))
    (let ((cmd "printf '%s\\n' one two three four five six seven eight nine ten eleven twelve")
          (panel (lambda (k h)
                   (ts-jobs-panel-set! ts (vector k #f))
                   (str-join (map (lambda (r) (str-trim (strip-terminal-sequences r))) (jp-render ts 40 h)) " "))))
      (job-start! (list "true") cmd "/sess/c")
      (let ((k (- (length (tui-jobs-list ts)) 1)))
        (check-true "the picked job's command is there in full, wrapped" (str-contains? (panel k 30) cmd))
        (check-true "but not on more rows than the screen has for it"
                    (let ((s (panel k 8))) (and (str-contains? s "printf") (not (str-contains? s "twelve")))))
        (check-true "a job not picked keeps to one row"
                    (let ((s (panel (- k 1) 30))) (and (str-contains? s "printf") (not (str-contains? s "twelve")))))
        (ts-jobs-panel-set! ts (vector k #f))
        (check-true "the commands of all jobs start in one column"
                    (let ((at (filter-map (lambda (r)
                                            (let ((i (or (str-index-of r "echo out") (str-index-of r "sleep 30")
                                                         (str-index-of r "printf"))))
                                              (and i (visible-width (substring r 0 i)))))
                                          (map strip-terminal-sequences (jp-render ts 80 30)))))
                      (and (>= (length at) 2) (apply = at))))))
    (tui-handle-key! ts 'esc)
    (check-equal "esc closes the panel" (ts-jobs-panel ts) #f))
  (let ((f (make-pathname tmp "tail.txt")))
    (write-file-atomic! f "0123456789" #o600)
    (check-equal "the end of a file" (file-tail f 4) "6789")
    (check-equal "all of a short file" (file-tail f 64) "0123456789")
    (check-equal "no file, no end" (file-tail (make-pathname tmp "none") 4) #f))

  ;;; 14. Images
  (check-equal "a png is an image" (image-media-type "/x/Shot.PNG") "image/png")
  (check-equal "a text file is not" (image-media-type "/x/notes.txt") #f)
  (let* ((png (make-pathname tmp "shot one.png"))
         (b (lambda xs (list->string (map integer->char xs))))
         (bytes (string-append (b #x89 80 78 71 13 10 26 10 0 0 0 13 73 72 68 82 0 0 5 0 0 0 2 208) "rest")))
    (write-file-atomic! png bytes #o600)
    (check-equal "the size of a png is in its header" (image-dimensions bytes) '(1280 . 720))
    (check-equal "a gif's too" (image-dimensions (string-append "GIF89a" (b 64 1 200 0))) '(320 . 200))
    (check-equal "a jpeg's is in its frame header"
                 (image-dimensions (b #xff #xd8 #xff #xe0 0 4 0 0 #xff #xc0 0 11 8 1 224 2 128 3 1 2 3))
                 '(640 . 480))
    (check-equal "a dropped file arrives as its path" (pasted-image-path png) png)
    (check-equal "perhaps in quotes" (pasted-image-path (string-append "'" png "'")) png)
    (check-equal "perhaps with its blanks escaped" (pasted-image-path (str-replace-all png " " "\\ ")) png)
    (check-equal "perhaps as a url" (pasted-image-path (string-append "file://" (str-replace-all png " " "%20"))) png)
    (check-equal "text that names no file is text" (pasted-image-path "look at shot.png") #f)
    (let* ((cfg (load-config '()))
           (ts (tui-state-new cfg 80 24 #f)))
      (tui-attach-image! ts png)
      (check-equal "an attached image stands in the prompt as a pill" (tui-pills-expand ts (ed-text (ts-editor ts)) 'label) "[Image #1]")
      (check-true "and a row above the prompt says what it is"
                  (str-contains? (strip-terminal-sequences (car (render-image-rows ts 80)))
                                 "[Image #1] shot one.png · 28 B · 1280×720"))
      (ed-text-set! (ts-editor ts) "")
      (check-equal "an image whose pill was deleted is not shown" (render-image-rows ts 80) '())))
  (let ((c (user-content-with-images 'anthropic "see" '(("image/png" . "QUJD")))))
    (check-equal "anthropic gets an image block before the text" (json-alist-ref (vector-ref c 0) "type" #f) "image")
    (check-equal "with its media type"
                 (json-alist-ref (json-alist-ref (vector-ref c 0) "source" '()) "media_type" #f)
                 "image/png"))
  (check-equal "chat completions get a data url"
               (json-alist-ref (json-alist-ref (vector-ref (user-content-with-images 'openai-chat "see" '(("image/png" . "QUJD"))) 1)
                                               "image_url" '())
                               "url" #f)
               "data:image/png;base64,QUJD")
  (check-equal "responses get an input_image"
               (json-alist-ref (vector-ref (user-content-with-images 'codex "see" '(("image/png" . "QUJD"))) 1) "type" #f)
               "input_image")

  (let ((pid (process-fork (lambda () (sleep-ms 2000)))))
    (proc-kill-child! pid)
    (receive (child exited? status) (process-wait pid)
      (check-equal "cancel a child before it has a process group"
                   (list child exited? status) (list pid #f SIGKILL))))

  ;;; Tab in shell mode is bash's own
  (check-equal "what bash printed is the line and its matches"
               (parse-bash-completion "rc noise\n\x02git che\ncheckout  cherry  \r\n\r\ngit che\r\x01git che\x01 -v\x01exit\n")
               (vector "git che" " -v" (list "checkout  cherry")))
  (check-equal "an answer cut short is none" (parse-bash-completion "\x02git che\x01git") #f)
  (let* ((ts (tui-state-new (load-config (list "--shell" "bash")) 80 24 #f))
         (ed (ts-editor ts))
         (dir (create-temporary-directory))
         (found *shell-path*)
         (tab! (lambda (before after)
                 (ed-text-set! ed (string-append before after))
                 (ed-cursor-set! ed (string-length before))
                 (tui-handle-key! ts (quote tab))
                 (let wait ()
                   (when *bash-completion*
                     (sleep-ms 5)
                     (tui-bash-completion-pump! ts)
                     (wait))))))
    (create-directory (string-append dir "/a dir"))
    (write-file-atomic! (string-append dir "/one1") "" #o600)
    (write-file-atomic! (string-append dir "/one2") "" #o600)
    (ts-shell-mode-set! ts (quote shared))
    (set! *shell-path* "/nonexistent/bash")
    (tab! (string-append "cat " dir "/a") "")
    (check-equal "without an answer from bash, Tab completes a path" (ed-text ed) (string-append "cat " dir "/a dir/"))
    (set! *shell-path* #f)              ; the default bash has readline, the one of a build has not
    (tab! (string-append "echo hi\ncat " dir "/a") " | wc\necho end")
    (check-equal "bash completes the word at the cursor, quoted, and leaves the rest"
                 (ed-text ed) (string-append "echo hi\ncat " dir "/a\\ dir/ | wc\necho end"))
    (check-equal "and the cursor stands after it" (ed-cursor ed) (string-length (string-append "echo hi\ncat " dir "/a\\ dir/")))
    (tui-handle-key! ts (quote undo))
    (check-equal "Ctrl+/ takes it back" (ed-text ed) (string-append "echo hi\ncat " dir "/a | wc\necho end"))
    (tab! (string-append "touch " dir "/ran; cat " dir "/one") "")
    (check-equal "several matches are listed" (map str-trim (tui-bash-match-rows ts)) (list "one1  one2"))
    (check-true "and nothing in the line ran" (not (file-exists? (string-append dir "/ran"))))
    (tui-handle-key! ts "1")
    (check-equal "the next key closes the list" (tui-bash-match-rows ts) (quote ()))
    (tui-handle-key! ts (quote tab))
    (tui-handle-key! ts "x")
    (tui-bash-completion-pump! ts)
    (check-equal "an answer for a prompt that has changed is dropped" *bash-completion* #f)
    (check-equal "rows there is no room for are counted"
                 (map (lambda (l) (str-trim (strip-terminal-sequences l)))
                      (render-bash-matches (list "a" "b" "c" "d") 80 3))
                 (list "a" "b" "↓ 2 more rows"))
    (set! *shell-path* found))

  ;;; Up walks the messages of this session, along its branch
  (let* ((ts (tui-state-new (load-config (list "--shell" "bash" "--provider" "anthropic" "--model" "m")) 80 24 #f))
         (ed (ts-editor ts))
         (up! (lambda () (tui-handle-key! ts (quote up)) (ed-text ed)))
         (down! (lambda () (tui-handle-key! ts (quote down)) (ed-text ed)))
         (pill (tui-fold-paste! ts (str-join (make-list 12 "line") "\n")))
         (ss #f))
    (ed-history-loaded?-set! ed #t)
    (ed-history-set! ed (list (string-append "see " pill) "/usage" "!! ls -a" "! make" "from another session"))
    (check-equal "Up in a new session has nothing to recall" (up!) "")
    (set! ss (tui-ensure-session! ts))
    (session-append-user! ss "first")
    (session-append-user! ss "I ran this myself:\n```\n$ make\nok\n```" #f)
    (session-append-user! ss "[job #1 exited 0 · 2s] `make`")
    (let ((branch-at (ss-tree-head ss)))
      (session-append-user! ss "second")
      (session-append-user! ss (tui-pills-expand ts (string-append "see " pill) (quote model)))
      (ed-text-set! ed "draft")
      (check-equal "Up recalls the last message, with its pill" (up!) (string-append "see " pill))
      (check-equal "then the ones before it" (list (up!) (up!) (up!)) (list "second" "first" "first"))
      (check-equal "and Down leads back to the draft" (list (down!) (down!) (down!)) (list "second" (string-append "see " pill) "draft"))
      (check-equal "recalling a message moves nothing" (length (session-prompts ss)) 3)
      (up!) (up!)
      (tui-handle-key! ts (quote ctrl-c))
      (check-equal "an emptied prompt starts from the last message again" (up!) (string-append "see " pill))
      (tui-tree-checkout! ts (tree-node-find (ss-tree-nodes ss) (+ branch-at 1)) #f)
      (check-equal "/tree puts the message it rewinds in the prompt" (ed-text ed) "second")
      (check-equal "and Up walks the branch it leads to" (up!) "first"))
    (tui-handle-key! ts (quote ctrl-c))
    (tui-handle-key! ts "!")
    (check-equal "in shell mode Up recalls commands" (list (up!) (ts-shell-mode ts)) (list "ls -a" (quote private)))
    (check-equal "and only those" (list (up!) (ts-shell-mode ts) (up!)) (list "make" (quote shared) "make"))
    (tui-handle-key! ts (quote ctrl-c))
    (tui-handle-key! ts (quote ctrl-u))
    (set! *session-history?* #f)
    (check-equal "with session history off Up recalls all you sent" (list (up!) (up!)) (list (string-append "see " pill) "/usage"))
    (set! *session-history?* #t))

  ;;; 16. Tabbed Settings (Appearance, Transcript, Terminal, Agent & Safety)
  (let* ((cfg (load-config '()))
         (ts (tui-state-new cfg 80 24 #f))
         (was (cfg-copy-on-select cfg)))
    (tui-open-settings! ts)
    (let ((rendered (map strip-terminal-sequences (settings-render ts 80))))
      (check-true "settings tab bar renders all 4 tabs"
                  (and (any (lambda (r) (and (str-contains? r "Appearance") (str-contains? r "Transcript")
                                             (str-contains? r "Terminal") (str-contains? r "Agent & Safety")))
                            rendered) #t))
      (check-true "Appearance tab includes btop-style background toggle"
                  (and (any (lambda (r) (and (str-contains? r "background") (str-contains? r "transparent"))) rendered) #t)))
    ;; Row 0: palette cycling & persistence
    (tui-handle-key! ts 'right)
    (check-equal "first alternative palette uses ANSI terminal colors" *palette-name* "terminal")
    (set-palette! "default")
    (load-config '())
    (check-equal "the palette persists" *palette-name* "terminal")
    (tui-handle-key! ts 'left)
    (check-equal "left returns to default palette" *palette-name* "default")
    ;; Enter lists the palettes with their colours; moving shows each, Esc puts back the one before
    (tui-handle-key! ts 'enter)
    (check-equal "enter on the palette lists them" (pk-title (ts-picker ts)) "theme")
    (check-equal "each with eleven colours" (visible-width (vector-ref (list-ref (pk-shown (ts-picker ts)) 2) 2)) 11)
    (tui-handle-key! ts 'down)
    (check-equal "moving shows the palette under the cursor" *palette-name* "terminal")
    (tui-handle-key! ts 'esc)
    (check-equal "esc puts back the palette before, and settings where it was"
                 (list *palette-name* (ts-picker ts) (ts-settings ts)) (list "default" #f (cons 0 0)))
    (for-each (lambda (k) (tui-handle-key! ts k)) '(enter down down enter))
    (check-equal "enter keeps the palette under the cursor, and goes back to settings"
                 (list *palette-name* (ts-settings ts)) (list (list-ref (available-palette-names) 2) (cons 0 0)))
    (check-equal "snqn dark uses the v1.0.0 definition colour" (palette-rgb 'definition) #(119 119 255))
    (for-each (lambda (k) (tui-handle-key! ts k)) '(down enter down))
    (check-equal "preview accent leaves definitions alone"
                 (list (car *accent*) (palette-rgb 'accent) (palette-rgb 'definition))
                 '("base0E" #(166 125 241) #(119 119 255)))
    (tui-handle-key! ts 'esc)
    (check-equal "cancel restores the previous accent" (car *accent*) "base0D")
    (for-each (lambda (k) (tui-handle-key! ts k)) '(enter down enter))
    (set-accent! "base08")
    (load-config '())
    (check-equal "accent persists" (car *accent*) "base0E")
    (tui-choose-palette! ts "Catppuccin Mocha")
    (check-equal "accent follows the theme" (palette-rgb 'accent) #(203 166 247))
    (tui-handle-key! ts 'left)
    (check-equal "left steps the accent" (car *accent*) "base0D")
    (tui-choose-palette! ts "default")
    ;; Row 2: btop-style transparent vs theme background toggle
    (for-each (lambda (k) (tui-handle-key! ts k)) '(down enter))
    (check-equal "background toggles to theme" *theme-bg?* #t)
    (set! *theme-bg?* #f)
    (load-config '())
    (check-equal "themeBackground persists in config.sexp" *theme-bg?* #t)
    (tui-handle-key! ts 'enter)
    (check-equal "background toggles back to transparent" *theme-bg?* #f)
    ;; Tab to Terminal (tab 2) and toggle copy on select (row 0)
    (for-each (lambda (k) (tui-handle-key! ts k)) '(tab tab enter))
    (check-equal "Terminal tab enter toggles copyOnSelect" (cfg-copy-on-select cfg) (not was))
    (check-equal "and the change is kept in config.sexp" (cfg-copy-on-select (load-config '())) (not was))
    (tui-handle-key! ts 'enter)
    ;; Tab to Agent & Safety (tab 3), row 2 = command timeout
    (for-each (lambda (k) (tui-handle-key! ts k)) '(tab down down right))
    (check-equal "right moves timeout up its steps" (cfg-default-timeout-s cfg) 300)
    (tui-handle-key! ts 'left)
    ;; Row 3 = session budget
    (for-each (lambda (k) (tui-handle-key! ts k)) '(down right))
    (check-equal "budget steps to $0.50 and persists" (cfg-budget (load-config '())) 0.5)
    (tui-handle-key! ts 'left)
    (tui-handle-key! ts 'esc)
    (check-equal "esc closes settings panel" (ts-settings ts) #f)
    (check-true "spinner and label are settings, not slash commands"
                (not (or (assoc "/spinner" *slash-commands*) (assoc "/label" *slash-commands*))))
    (tui-open-settings! ts)
    ;; Row 4 = spinner, Row 5 = thinking label
    (for-each (lambda (k) (tui-handle-key! ts k)) '(down down down down down enter))
    (check-equal "settings opens the label picker" (pk-title (ts-picker ts)) "thinking label")
    (tui-handle-key! ts 'esc)
    (check-equal "esc in the list goes back to settings where it was" (list (ts-picker ts) (ts-settings ts)) (list #f (cons 0 5)))
    (for-each (lambda (k) (tui-handle-key! ts k)) '(up right))
    (check-equal "right steps the spinner like any setting" (cfg-spinner cfg) (car (spinner-all-names)))
    (tui-handle-key! ts 'left)
    (check-equal "and left steps it back" (cfg-spinner cfg) "random")
    (tui-handle-key! ts 'esc))

  (let* ((cfg (load-config '()))
         (ts (tui-state-new cfg 80 24 #f))
         (ed (ts-editor ts))
         (v (make-voice #f 'record 0 0 "off" "" 0 "" 0 0 "Run it" #f #f))
         (quiet! (lambda (frames) (do ((i 0 (+ i 1))) ((= i frames)) (voice-level! v 0)))))
    (ts-phase-set! ts 'streaming)
    (check-equal "voice defaults to peel and a command, not a timer"
                 (list (cfg-recognizer cfg) (cfg-voice-phrase cfg) (cfg-voice-auto-send cfg) (cfg-voice-silence cfg))
                 '("peel" "send tweet" #f 2))
    (check-equal "only whole words at the end issue a voice command"
                 (map (lambda (s) (voice-without-phrase s "send tweet"))
                      '("send tweet" "Run, SEND Tweet!" "Run. Send tweet." "resend tweet" "send tweet later"))
                 '("" "Run" "Run." #f #f))
    (check-equal "empty phrase disables the command" (voice-without-phrase "Run" "") #f)
    (voice-level! v 50)
    (quiet! 65)
    (check-equal "silence alone does not finish by default" (voice-trigger v cfg) #f)
    (vs-partial-set! v "Run. Send tweet!")
    (check-equal "command preview can finish a recording" (voice-trigger v cfg) 'phrase)
    (vs-finish-set! v 'phrase)
    (voice-insert! ts v "Run a test")
    (check-equal "corrected preview does not send" (ed-text ed) "Run a test")
    (voice-insert! ts v "Another. Send tweet!")
    (check-equal "changed draft blocks insertion and submission" (ed-text ed) "Run a test")
    (voice-insert! ts (make-voice #f 'record 0 0 "off" "Run a test" 10 "" 0 0 "" #f 'manual) "Send tweet.")
    (check-equal "spoken command alone sends the draft" (map (lambda (m) (vector-ref m 0)) (ts-steer-queue ts)) '("Run a test"))
    (tui-open-settings! ts 5)
    (for-each (lambda (k) (tui-handle-key! ts k))
              '(down right down down enter ctrl-u "ship it" enter down down left esc alt-r))
    (let ((saved (load-config '())))
      (check-equal "Speech settings and Alt+R persist"
                   (list (cfg-recognizer saved) (cfg-voice-phrase saved) (cfg-voice-auto-send saved) (cfg-voice-silence saved))
                   '("parakeet" "ship it" #t 1)))
    (voice-insert! ts v "Go, ship it.")
    (check-equal "custom command is removed before submission" (map (lambda (m) (vector-ref m 0)) (ts-steer-queue ts)) '("Run a test" "Go"))
    (vs-partial-set! v "Run it")
    (vs-quiet-set! v #f)
    (quiet! 40)
    (check-equal "initial silence never sends" (voice-trigger v cfg) #f)
    (voice-level! v 50)
    (quiet! 31)
    (check-equal "992 ms is short of a second" (voice-trigger v cfg) #f)
    (quiet! 1)
    (check-equal "32 quiet frames finish the recording" (voice-trigger v cfg) 'silence)
    (vs-finish-set! v 'silence)
    (voice-insert! ts v "Run it")
    (check-equal "silence sends final text" (map (lambda (m) (vector-ref m 0)) (ts-steer-queue ts)) '("Run a test" "Go" "Run it"))
    (voice-level! v 40)
    (check-equal "speech resets the delay" (voice-trigger v cfg) #f)
    (voice-insert! ts v "Not done")
    (check-equal "speech during finalization prevents a silence send" (ed-text ed) "Not done")
    (tui-handle-key! ts 'alt-r)
    (check-equal "Alt+R also turns auto-send off" (cfg-voice-auto-send cfg) #f)
    (tui-handle-key! ts 'ctrl-u)
    (voice-insert! ts v "/quit ship it")
    (check-equal "dictation cannot issue a slash command" (ed-text ed) "/quit")
    (let ((path (get-environment-variable "PATH")))
      (set-environment-variable! "PATH" "")
      (voice-start! ts 'record "auto")
      (set-environment-variable! "PATH" path)
      (check-equal "dictation without the helper names the helper"
                   (list *voice* (vector-ref (car (ts-flash-msg ts)) 1))
                   '(#f "Cannot run collar-voice. Check that it is installed"))))

  (check-equal "a label that names no verb in -ing stays, and every other one goes to the past"
               (map (lambda (l) (past-tense l 3))
                    '("Weaving..." "Trying..." "Freeing..." "FizzBuzzing..." "Re-reading my prompt..." "Zeno-ing toward completion..."
                      "Deploying and going offline..." "Based." "The bus is approaching..." "Programming socks on..."))
               '("Wove" "Tried" "Freed" "FizzBuzzed" "Re-read my prompt" "Zeno-ed toward completion"
                 "Deployed and went offline" "Based." "The bus is approaching" "Programming socks on"))
  (check-equal "a title changes only if it starts with the verb"
               (map (lambda (l) (past-tense l 1)) '("String handling" "Code formatting" "Exploring tests and running them"))
               '("String handling" "Code formatting" "Explored tests and ran them"))
  (check-equal "a long label gives way to the counts"
               (strip-terminal-sequences
                (block-row (list (make-tool-item "c" "bash" "x" 9 'error "" #t #f)) 2 (make-string 90 #\x) #f 60))
               (string-append " + " (make-string 14 #\x) "… · 2 thoughts · 1 command · 1 failed   ^O"))

  ;;; 16b. Transcript: compact commands, inline thoughts, and joined collapse
  (let* ((cfg (load-config '()))
         (ts (tui-state-new cfg 80 24 #f))
         (a (vector 'assistant "" "first thought" ""))
         (c1 (make-tool-item "c1" "bash" "make test" 120 'success "1\n2\n3\n4\n5\n" #f #f))
         (c2 (make-tool-item "c2" "bash" "sed -i s/a/b/ x" 120 'error "boom\n" #t #f))
         (b (vector 'assistant "done" "second thought" ""))
         (plain (lambda () (map strip-terminal-sequences (vector->list (tui-build-transcript-lines ts 80))))))
    (vector-set! c2 9 1500)
    (vector-set! c2 10 2)
    (for-each (lambda (it) (tui-append-item! ts it)) (list (vector 'user "go" #f) a c1 c2 b))
    ;; Default stage: compact commands (*detail*=1) + thoughts shown (*show-thoughts?*= #t)
    (set! *detail* 1)
    (set! *show-thoughts?* #t)
    (let ((rows (plain)))
      (check-true "thoughts render dimmed inline with ~" (and (member " ~ first thought" rows) #t))
      (check-true "compact commands render 1-line $ cmd with zero output"
                  (and (member " $ make test" rows)
                       (not (member "   1" rows)))))
    ;; Click compact command -> expands output rail
    (let ((c1-row (row-with (plain) "make test")))
      (tui-click-row! ts c1-row)
      (let ((rows (plain)))
        (check-true "clicking compact command reveals output" (and (member "   1" rows) #t)))
      (tui-click-row! ts c1-row))
    ;; Joined collapse: *detail*=0 AND *show-thoughts?*=#f joins thoughts + commands into 1 row + blank padding before answer
    (tui-set-detail! ts 0)
    (tui-set-show-thoughts! ts #f)
    (let* ((rows (plain))
           (blk-r (row-with rows "2 thoughts"))
           (ans-r (row-with rows "done")))
      (check-true "joined collapse merges thought count and command count"
                  (and (>= blk-r 0)
                       (str-contains? (list-ref rows blk-r) "2 thoughts · 2 commands · 1 failed · 1.5s")))
      (check-true "a collapsed row is one row, and ends in ^O when a command in it failed"
                  (and (not (any (lambda (r) (str-contains? r "$ sed -i s/a/b/ x")) rows))
                       (str-contains? (list-ref rows blk-r) "^O")))
      (check-equal "guaranteed blank padding row exists directly before final answer"
                   (list-ref rows (- ans-r 1)) "")
      ;; Click joined collapse row via mouse -> unfolds commands
      (ts-content-vec-set! ts (tui-build-transcript-lines ts 80))
      (tui-handle-mouse! ts 0 6 blk-r #f)
      (tui-handle-mouse! ts 0 6 blk-r #t)
      (check-true "clicking joined collapse unfolds commands" (flipped? (ts-flips ts) 'block c1))
      (check-true "and selects nothing" (not (ts-sel-anchor ts))))
    (vector-set! b 3 "Touching grass...")
    (tui-set-detail! ts 1)
    (plain)                                 ; the rows kept from before have no label
    (tui-set-detail! ts 0)
    (check-true "the joined row starts with what the last thought was"
                (>= (row-with (plain) "+ Touched grass · 2 thoughts · 2 commands · 1 failed · 1.5s") 0))
    (vector-set! b 3 "")
    (tui-set-detail! ts 1)
    (let* ((rows (plain))
           (th-r (row-with rows "2 thoughts")))
      (check-true "compact commands keep the hidden thoughts as a count above them"
                  (and (>= th-r 0)
                       (string=? (str-trim (list-ref rows th-r)) "+ 2 thoughts")
                       (str-contains? (list-ref rows (+ th-r 1)) "$ make test")))
      (tui-click-row! ts th-r)
      (check-true "and a click on the count shows them" (and *show-thoughts?* (member " ~ first thought" (plain)) #t))
      (tui-set-show-thoughts! ts #f))
    (tui-set-detail! ts 2)
    (check-true "ctrl+o expanded shows full command output" (and (member "   5" (plain)) #t))
    (tui-set-detail! ts 0)
    (let ((c3 (make-tool-item "c3" "bash" "sleep 9" 120 'pending "" #f (now-ms))))
      (tui-append-item! ts c3)
      (check-true "a command that just started is counted under collapsed mode"
                  (str-prefix? " + 1 command" (car (reverse (plain)))))
      (vector-set! c3 8 (- (now-ms) 2500))
      (check-true "once it has run for a second it shows $ cmd with timer"
                  (let ((rows (reverse (plain))))
                    (and (str-prefix? " $ sleep 9" (car rows)) (str-suffix? "2s / 2m" (car rows))))))
    (tui-flash! ts "copied" 5000)
    (tui-flash! ts "spinner · dots" 5000)
    (check-equal "notes stack, the newest first"
                 (map (lambda (n) (vector-ref n 1)) (ts-flash-msg ts)) '("spinner · dots" "copied"))
    (check-equal "a note says what it is about, then the rest"
                 (strip-terminal-sequences (render-note "spinner · dots" #f 40)) "spinner dots"))
  (let* ((same (lambda (s) s))
         (left (list (vector 0 "~/dev/74k1/collar (0cc727e)" same)
                     (vector 1 "ctx 11.6K" same) (vector 0 "1 job ↓" same)))
         (right "deepseek/deepseek-v4.1-flash · xhigh"))
    (check-true "the path, context and jobs fit together"
                (str-contains? (format-footer-line left right " · " 90) "(0cc727e) · ctx 11.6K · 1 job ↓"))
    (check-true "the jobs are the last to go"
                (str-contains? (format-footer-line left right " · " 60) "1 job ↓")))
  (let ((ts (tui-state-new (load-config '()) 80 24 #f)))
    (ts-jobs-set! ts (cons (now-ms) 0))
    (tui-jobs-look-now! ts)
    (check-equal "when a command ends, the jobs are looked at now and not a second later" (car (ts-jobs ts)) 0))
  (check-equal "text is as wide as the terminal" (tui-text-width 200) 200)
  (save-user-setting! "detail" "compact")
  (save-user-setting! "showThoughts" #t)
  (save-user-setting! "width" 100)
  (load-config '())
  (check-equal "config.sexp keeps detail, thoughts, and measure" (list *detail* *show-thoughts?* *measure*) '(1 #t 100))
  (check-equal "and a measure narrows the text" (tui-text-width 200) 100)
  (save-user-setting! "detail" "quiet") ;; legacy alias -> 0
  (save-user-setting! "showThoughts" #f)
  (save-user-setting! "width" 0)
  (load-config '())
  (check-equal "legacy detail alias and zero width work" (list *detail* *show-thoughts?* *measure*) '(0 #f #f))
  ;; Restore defaults
  (save-user-setting! "detail" "compact")
  (save-user-setting! "showThoughts" #t)
  (load-config '())
  (check-equal "an argument is shown as a shell would need it" (shell-word "sleep 40 && echo x") "'sleep 40 && echo x'")
  (check-equal "a plain one as it is" (shell-word "--flag=a/b.c") "--flag=a/b.c")
  (check-equal "a quote inside it survives" (shell-word "it's") "'it'\\''s'")
  (let* ((out (with-output-to-string (lambda () (bg-main '("-i" "sh" "-s")))))
         (n (str-trim out)) (id (string->number n)))
    (define (send data) (with-input-from-string data (lambda () (send-main (list n)))))
    (check-true "bg -i starts a shell" (and id #t))
    (when id
      (check-equal "a large send is refused before writing" (send (make-string 65537 #\a)) 2)
      (check-equal "send can set a variable" (send "a=42\n") 0)
      (check-equal "a second send reaches the same shell" (send "echo $a; exit\n") 0)
      (check-equal "the shell exits on command" (wait-main (list "-t" "3" n)) 0)
      (check-equal "wait prints the first matching job"
                   (with-output-to-string (lambda () (wait-main (list "-m" "42" n))))
                   (string-append n "\n"))
      (check-equal "wait reports no match after exit" (wait-main (list "-m" "lost" n)) 1)
      (check-equal "the variable was preserved" (file-tail (job-path id "log") 16) "42\n")
      (check-equal "the supervisor removes the pipe" (file-exists? (job-input id (jobs-session))) #f)
      (check-equal "a finished job refuses input" (send "echo 1\n") 2)
      (kill-main (list n))))
  (let ((jobs '()))
    (define (start)
      (let ((n (str-trim (with-output-to-string (lambda () (bg-main '("-i" "sh" "-s")))))))
        (and (job-number n) (begin (set! jobs (cons n jobs)) n))))
    (define (send n line)
      (check-equal "send a request to a persistent shell"
                   (with-input-from-string line (lambda () (send-main (list n)))) 0))
    (dynamic-wind
      void
      (lambda ()
        (let* ((a (start)) (b (start)))
          (check-true "two persistent shells start" (and a b (not (equal? a b))))
          (when (and a b)
            (send a "x=first; echo ready-a\n")
            (send b "x=second; echo ready-b\n")
            (for-each
             (lambda (mark expected)
               (check-equal "wait finds the shell that printed this marker"
                            (with-output-to-string
                              (lambda () (check-equal "marker arrived" (wait-main (list "-t" "3" "-m" mark a b)) 0)))
                            (string-append expected "\n")))
             '("ready-b" "ready-a") (list b a))
            (check-equal "old output cannot satisfy a new wait" (wait-main (list "-t" "0" "-m" "done" a b)) 124)
            (send b "echo done-$x; exit\n")
            (send a "echo done-$x; exit\n")
            (check-equal "both shells exit" (wait-main (list "-t" "3" a b)) 0)
            (check-equal "the two shells kept separate state"
                         (map (lambda (n) (file-tail (job-path (job-number n) "log") 64)) (list a b))
                         '("ready-a\ndone-first\n" "ready-b\ndone-second\n")))))
      (lambda ()
        (unless (null? jobs)
          (kill-main (append '("-s" "KILL") jobs))
          (wait-main (append '("-t" "3") jobs))))))
  (let* ((out (with-output-to-string (lambda () (bg-main (list "sh" "-c" "echo \"$0|$1\"" "a b" "c")))))
         (id (string->number (str-trim out))))
    (check-true "bg with several words starts a job" (and id #t))
    (when id
      (wait-main (list "-t" "5" (number->string id)))
      (check-equal "several words are a program and its arguments, run as they are"
                   (read-file-string (job-path id "log")) "a b|c\n")
      (check-equal "and are listed as a shell would need them"
                   (job-command (job-read id)) "sh -c 'echo \"$0|$1\"' 'a b' c")))
  (let* ((out (with-output-to-string (lambda () (bg-main (list "echo one && echo two")))))
         (id (string->number (str-trim out))))
    (check-true "bg with one word starts a job" (and id #t))
    (when id
      (wait-main (list "-t" "5" (number->string id)))
      (check-equal "one word is a command line for the shell"
                   (read-file-string (job-path id "log")) "one\ntwo\n")))
  (let ((n (length (jobs-list #f))))
    (check-equal "bg refuses an option it does not know, --help too" (bg-main (list "--help")) 2)
    (check-equal "and starts no job" (length (jobs-list #f)) n))

  ;; A rejected request goes back to an earlier transcript only when an edit is pending
  (let ((cfg (load-config '())))
    (apply-config-sexp!
     cfg
     '(collar-config-v1
        (default-provider . "local")
        (default-model . "m")
        (providers . (("local" . (("baseUrl" . "http://127.0.0.1:9/v1")
                                  ("api" . "openai-chat")
                                  ("apiKey" . "sk-test")
                                  ("models" . ("m"))))))))
    (let* ((ts (tui-state-new cfg 100 24 #f))
           (initial (tui-title ts))
           (dir (make-pathname (sessions-root) "named-test"))
           (auto (make-pathname (sessions-root) "automatic-test")))
      (check-equal "no exit note without a saved session" (tui-exit-note ts) #f)
      (cfg-session-dir-set! cfg dir)
      (session-append-user! (tui-ensure-session! ts) "review config\nsecond line")
      (check-true "the first prompt sets the terminal title" (str-suffix? ": review config" (tui-title ts)))
      (tui-handle-slash! ts "/name review changes")
      (check-true "renaming moves the session to Named" (json-alist-ref (session-read-meta dir) "named" #f))
      (let* ((wide-f (strip-terminal-sequences (tui-render-footer ts 200)))
             (narrow-f (strip-terminal-sequences (tui-render-footer ts 20)))
             (dir-lbl (shorten-home (current-directory))))
        (check-true "the name appears in both title and footer right after the path"
                    (and (str-suffix? ": review changes" (tui-title ts))
                         (str-contains? wide-f "review changes")
                         (let ((i-dir (str-index-of wide-f dir-lbl))
                               (i-nam (str-index-of wide-f "review changes")))
                           (and i-dir i-nam (< i-dir i-nam)))))
        (check-true "the footer session name drops cleanly on narrow terminals"
                    (not (str-contains? narrow-f "review changes"))))
      (tui-handle-slash! ts "/clear")
      (check-equal "clear restores the startup title" (tui-title ts) initial)
      (check-equal "exit after clear points to the saved transcript without its contents" (tui-exit-note ts)
                   (string-append "Transcript: " dir "/transcript.json\nContinue: collar -c named-test\n"))
      (cfg-session-dir-set! cfg auto)
      (session-append-user! (tui-ensure-session! ts) "review tests")
      (check-equal "a first prompt does not count as an explicit name" (json-alist-ref (session-read-meta auto) "named" #t) #f)
      (check-equal "exact session id" (session-find "named-test") dir)
      (check-equal "unique session suffix" (session-find "matic-test") auto)
      (check-equal "ambiguous session suffix" (session-find "test") 'ambiguous)
      (for-each (lambda (selector)
                  (check-equal "invalid explicit session exits before prompt processing"
                               (proc-run-fg (list "build/collar" "-c" selector "-p" "hello") '()) 2))
                '("test" "no-such-session"))
      (tui-handle-slash! ts "/resume")
      (tui-handle-key! ts "review")
      (check-equal "/resume opens on Here tab with both named and unnamed sessions matching"
                   (list (rp-scope (ts-resume-panel ts))
                         (length (rp-shown (ts-resume-panel ts))))
                   '(here 2))
      (tui-handle-key! ts 'ctrl-n)
      (check-equal "Ctrl+N toggles to explicitly named only keeping query"
                   (list (rp-named-mode (ts-resume-panel ts))
                         (rp-query (ts-resume-panel ts))
                         (map car (rp-shown (ts-resume-panel ts))))
                   (list 'named "review" (list dir)))
      (tui-handle-key! ts 'ctrl-n)
      (check-equal "second Ctrl+N toggles to unnamed only keeping query"
                   (list (rp-named-mode (ts-resume-panel ts))
                         (rp-query (ts-resume-panel ts))
                         (map car (rp-shown (ts-resume-panel ts))))
                   (list 'unnamed "review" (list auto)))
      (tui-handle-key! ts 'ctrl-n)
      (check-equal "third Ctrl+N returns to all names" (rp-named-mode (ts-resume-panel ts)) 'all)
      (tui-handle-key! ts 'ctrl-n) ;; named only -> dir
      (tui-handle-key! ts 'enter)
      (check-true "resume restores the title and naming origin" (and (ss-named? (ts-session ts)) (str-suffix? ": review changes" (tui-title ts))))
      (ss-name-set! (ts-session ts) "safe\x07\x1b]2;bad\x07\n\xc2\x9c")
      (check-true "session data cannot send terminal control sequences" (str-suffix? ": safe   " (tui-title ts)))
      (cfg-session-dir-set! cfg #f)
      (tui-handle-slash! ts "/clear")
      (tui-handle-slash! ts "/name empty first")
      (let ((first (ss-dir (ts-session ts))))
        (tui-handle-slash! ts "/clear")
        (tui-handle-slash! ts "/name empty second")
        (check-true "clearing and naming immediately creates a separate session"
                    (not (string=? first (ss-dir (ts-session ts)))))
        (tui-handle-slash! ts "/name empty first")
        (check-equal "duplicate session name" (session-find "empty first") 'ambiguous)
        (tui-handle-slash! ts "/name named-test")
        (check-equal "id wins over name" (session-find "named-test") dir)
        (tui-resume! ts first)
        (check-equal "a session named before its first prompt can be resumed" (ss-name (ts-session ts)) "empty first")
        (check-true "the exit note follows the resumed session" (str-contains? (tui-exit-note ts) first)))
      (let ((custom (make-pathname tmp "session with spaces")))
        (tui-handle-slash! ts "/clear")
        (cfg-session-dir-set! cfg custom)
        (tui-handle-slash! ts "/name custom")
        (check-equal "a custom directory is resumable" (session-find custom) custom)
        (check-true "the continue command quotes custom session directories"
                    (str-suffix? (string-append " -c '" custom "'\n") (tui-exit-note ts)))
        (cfg-session-dir-set! cfg #f)))
    (let ()
      (define (estimate items)
        (if (null? items) 0
            (let ((raw (json->pretty-string `(("items" . ,(list->vector items))))))
              (quotient (+ 3 (- (string-length raw) (string-length "{\n  \"items\": [\n  ]\n}"))) 4))))
      (for-each
       (lambda (edit kept)
         (let* ((ss (session-create! cfg #f)) (path (ss-transcript-path ss)))
           (ss-proto-set! ss 'openai-chat)
           (session-append-user! ss "first\nλ")
           (session-append-assistant! ss "reply" "" '())
           (session-append-user! ss "last")
           (session-append-assistant! ss "" "" (list (vector "a" "sh" '(("command" . "pwd")) "{}")))
           (let* ((before (vector->list (ss-items-vec ss))) (after (edit before)))
             (write-file-atomic! path (json->string `(("items" . ,(list->vector after)) ("prefix_tokens" . #(0)))) #o600)
             (check-equal "replay accepts edited items" (session-check-transcript-edit! ss) 'adopted)
             (check-equal "edit feedback counts the unchanged run from item zero"
                          (ss-edit-report ss)
                          (format "[harness] transcript.json: 4->~A items, ~~~A->~~~A tokens. Unchanged prefix: ~A items (~~~A tokens)."
                                  (length after) (estimate before) (estimate after) kept (estimate (take before kept))))
             (check-equal "a rewrite recalculates each cumulative estimate from encoded bytes"
                          (vector->list (json-alist-ref (json-parse (read-file-string path)) "prefix_tokens"))
                          (map (lambda (n) (estimate (take after n))) (take '(1 2 3 4) (length after))))
             (session-append-tool-results! ss '(("a" . "ok")) #f)
             (check-equal "the running call still has its result"
                          (transcript-check-tools 'openai-chat (ss-items-vec ss) #f) (ss-items-vec ss)))))
       (list identity (lambda (items) (list (car items) (last items)))
             (lambda (items) (cons '(("role" . "user") ("content" . "replacement")) (cdr items))))
       '(4 1 0)))
    (for-each
     (lambda (proto)
       (let* ((ss (session-create! cfg #f)) (path (ss-transcript-path ss))
              (calls (map (lambda (id) (vector id "sh" '(("command" . "pwd")) "{}")) '("a" "b"))))
         (ss-proto-set! ss proto)
         (session-append-user! ss "old")
         (session-append-assistant! ss "" "" calls)
         (let ((before (ss-items-vec ss)))
           (write-file-atomic! path "[{\"role\":\"user\",\"content\":\"short\"}]" #o600)
           (check-equal "an edit can drop the running commands" (session-check-transcript-edit! ss) 'adopted)
           (check-equal "only the pending calls are put back"
                        (cdr (vector->list (ss-items-vec ss))) (cdr (vector->list before)))
           (check-equal "calls already present are not duplicated"
                        (transcript-check-tools proto before (ss-tree-pending ss)) before)
           (let ((saved (transcript-answer-calls
                         proto (vec-append-list before '((("role" . "user") ("content" . "go on")))))))
             (check-equal "a call without a result gets one" (transcript-check-tools proto saved #f) saved)
             (check-equal "its result goes before the next message" (last (vector->list saved))
                          '(("role" . "user") ("content" . "go on")))))
         (session-append-tool-results! ss '(("a" . "first") ("b" . "second")) #f)
         (let ((items (ss-items-vec ss)))
           (check-true "the result reports the estimated unchanged prefix"
                       (str-contains? (read-file-string path) "Unchanged prefix: 0 items (~0 tokens)"))
           (check-equal "one cumulative estimate per item"
                        (vector-length (json-alist-ref (json-parse-safe (read-file-string path)) "prefix_tokens"))
                        (vector-length items))
           (check-equal "the edited tree snapshot contains both pairs"
                        (tree-reconstruct-items (ss-tree-nodes ss) (ss-tree-head ss)) items)
           (check-equal "a completed batch can stay in the next edit" (transcript-check-tools proto items #f) items)
           (check-equal "a complete transcript is not changed" (transcript-answer-calls proto items) items)
           (let* ((calls (filter (lambda (it) (pair? (item-call-ids proto it #f))) (vector->list items)))
                  (again (transcript-answer-calls proto (vec-append-list items calls))))
             (check-equal "an ID that occurs again needs its own result" (transcript-check-tools proto again #f) again))
           (session-append-assistant! ss "" "" (list (vector "c" "sh" '() "{}")))
           (let ((saved (read-file-string path)))
             (write-file-atomic! path (json->string (vector (vector-ref items 1))) #o600)
             (check-true "an older call needs a result"
                         (str-contains? (session-check-transcript-edit! ss) "items[0]: tool call has no matching result"))
             (check-equal "a split pair is reverted on disk before the request" (read-file-string path) saved)
             (write-file-atomic! path (json->string (vector (last (vector->list items)))) #o600)
             (let ((note (session-check-transcript-edit! ss)))
               (check-true "an older result needs its own call" (str-contains? note "items[0]: tool result has no matching call"))
               (session-append-tool-results! ss '(("c" . "third")) note)
               (check-true "the model sees which item it split" (str-contains? (read-file-string path) note))
               (check-equal "local rejection does not arm an HTTP retry" (ss-prev-items-vec ss) #()))))))
     '(openai-responses openai-chat anthropic))
    (let* ((ts (tui-state-new cfg 80 24 #f))
           (ss (tui-ensure-session! ts))
           (calls (map (lambda (id) (vector id "sh" '(("command" . "sleep 30")) "{\"command\":\"sleep 30\"}"))
                       '("running" "queued"))))
      (session-append-user! ss "start work")
      (session-append-assistant! ss "" "" calls)
      (ts-vcs-set! ts #f)
      (ts-pending-tcs-set! ts calls)
      (tui-run-begin! ts)
      (tui-start-next-tool! ts)
      (tui-cancel-active! ts #t)
      (let* ((saved (session-load! cfg (ss-dir ss) #t))
             (items (vector->list (ss-items-vec saved)))
             (tools (filter (lambda (it) (eq? (vector-ref it 0) 'tool))
                            (transcript->display-items (ss-items-vec saved) "sh"))))
        (check-equal "exit pairs each shell call with a result before resume"
                     (map (lambda (it) (json-alist-ref it "tool_call_id" #f)) (cddr items)) '("running" "queued"))
        (check-equal "resuming never shows interrupted commands as running" (map (lambda (it) (vector-ref it 5)) tools)
                     '(error error))))
    (let ((ss (session-create! cfg #f)))
      (session-append-user! ss "start work")
      (session-append-assistant! ss "" "" (list (vector "lost" "sh" '(("command" . "sleep 30")) "{\"command\":\"sleep 30\"}")))
      (session-write-meta! ss)
      (let* ((saved (session-load! cfg (ss-dir ss) #t))
             (items (ss-items-vec saved)))
        (check-equal "a call that a crash left open is answered on resume"
                     (json-alist-ref (last (vector->list items)) "content") interrupted-result)
        (check-equal "the answer is on disk"
                     (json-alist-ref (json-parse-safe (read-file-string (ss-transcript-path ss))) "items") items)
        (check-equal "the answer is in the tree"
                     (tree-reconstruct-items (ss-tree-nodes saved) (ss-tree-head saved)) items)
        (check-equal "the command shows as cancelled"
                     (filter-map (lambda (it) (and (eq? (vector-ref it 0) 'tool) (list (vector-ref it 5) (vector-ref it 10))))
                                 (transcript->display-items items "sh"))
                     '((error cancelled)))))
    (let ((ss (session-create! cfg #t)) (shown #f))
      (session-append-user! ss "start work")
      (session-append-assistant! ss "" "" (list (vector "lost" "sh" '(("command" . "pwd")) "{\"command\":\"pwd\"}")))
      (session-tree-sync! ss)
      (delete-file (ss-transcript-path ss))
      (let ((saved (session-load! cfg (ss-dir ss) #t (lambda (s) (set! shown (ss-items-vec s))))))
        (check-equal "recovery answers the open call before the first frame"
                     (json-alist-ref (last (vector->list shown)) "content") interrupted-result)
        (check-equal "the repaired branch matches the first frame"
                     (tree-reconstruct-items (ss-tree-nodes saved) (ss-tree-head saved)) shown)
        (check-equal "reopening the repair does not add another node"
                     (ss-tree-head (session-load! cfg (ss-dir ss) #f)) (ss-tree-head saved))))
    (let* ((ts (tui-state-new cfg 80 24 #f))
           (ss (tui-ensure-session! ts))
           (calls (list (vector "running" "sh" '(("command" . "sleep 30")) "{\"command\":\"sleep 30\"}"))))
      (session-append-user! ss "start work")
      (session-append-assistant! ss "" "" calls)
      (ts-vcs-set! ts #f)
      (ts-pending-tcs-set! ts calls)
      (tui-run-begin! ts)
      (tui-start-next-tool! ts)
      (tui-resume! ts (ss-dir ss))
      (let ((items (ss-items-vec (ts-session ts))))
        (check-equal "reopening a session stops its command before the file is read"
                     (list (session-check-transcript-edit! (ts-session ts)) (vector-length items)
                           (equal? (json-alist-ref (last (vector->list items)) "content") interrupted-result))
                     '(#f 3 #f))))
    (let ((ss (session-create! cfg #t))
          (context (lambda (ss) (let ((l (session-meter-line ss))) (substring l (str-index-of l "context") (str-index-of l " | total"))))))
      (ss-context-tokens-set! ss 5000)
      (session-record-usage! ss '((ok? . #f) (usage . #(20 0 5 0.01))))
      (session-record-usage! ss '((ok? . #f) (usage . #(0 0 0 0.02))))
      (check-equal "failed requests keep the last context and include cost without tokens"
                   (list (ss-turn-count ss) (ss-context-tokens ss) (fmt-fixed (ss-total-cost ss) 2)) '(0 5000 "0.03"))
      (let ((unknown (context ss)))
        (ss-window-set! ss 8000)
        (let ((known (context ss)))
          (ss-context-tokens-set! ss 9000)
          (check-equal "the meter names a known window until the conversation is larger"
                       (list unknown known (context ss))
                       '("context 5000 tokens" "context 5000 / 8000 tokens" "context 9000 tokens")))))
    (let* ((ss (session-create! cfg #t))
           (dir (ss-dir ss))
           (fresh (load-config '()))
           (ts (tui-state-new fresh 80 24 #f)))
      (cfg-providers-set! fresh (cfg-providers cfg))
      (session-append-user! ss "resume")
      (ss-context-tokens-set! ss 1234)
      (ss-turn-count-set! ss 12)
      (session-write-meta! ss)
      (tui-resume! ts dir
                   (lambda ()
                     (let ((footer (tui-render-footer ts 160)))
                       (check-true "the first frame shows saved turns and context"
                                   (and (str-contains? footer "turn 12") (str-contains? footer "ctx 1.2K"))))
                     (check-true "resume paints before reading credentials" (not (cfg-secrets-loaded? fresh)))))
      (check-equal "resume loads the provider key after painting" (ss-api-key (ts-session ts)) "sk-test"))
    (let* ((ss (session-create! cfg #t))
           (ts (tui-state-new cfg 80 24 #f)))
      (session-append-user! ss "first")
      (session-append-user! ss "second")
      (session-tree-checkout! ss 1)
      (tui-resume! ts (ss-dir ss) void)
      (let ((saved (ts-session ts)))
        (check-equal "-c returns to the editor before reading the tree" (ss-tree-nodes saved) #f)
        (session-append-user! saved "third")
        (check-equal "the first change branches at the saved head" (session-prompts saved) '("third" "first"))
        (check-equal "the other branch is intact" (map tn-text (ss-tree-nodes saved)) '("first" "second" "third"))
        (check-true "the first message still reports the move" (str-contains? (json->string (ss-items-vec saved)) moved-text))))
    (let* ((ss (session-create! cfg #f))
           (prov (cfg-provider cfg)) (model (cfg-model cfg)) (ran (ss-model ss)))
      (session-append-user! ss "hi")
      (session-write-meta! ss)
      (cfg-model-set! cfg "another-model")
      (check-equal "a resumed session runs the model it last ran"
                   (ss-model (session-load! cfg (ss-dir ss) #t)) ran)
      (cfg-model-set! cfg "another-model")
      (cfg-model-named?-set! cfg #t)
      (check-equal "a model named on the command line wins over the stored one"
                   (ss-model (session-load! cfg (ss-dir ss) #t)) "another-model")
      (check-equal "and only for the session that command line opens" (cfg-model-named? cfg) #f)
      (cfg-provider-set! cfg prov)
      (cfg-model-set! cfg model))
    (let ((prov (cfg-provider cfg)) (model (cfg-model cfg)) (url (cfg-base-url cfg)) (th (cfg-thinking cfg)))
      (cfg-base-url-set! cfg "http://127.0.0.1:9/v1")
      (let ((ss (session-create! cfg #f)))
        (session-append-user! ss "hi")
        (cfg-base-url-set! cfg #f)
        (check-equal "a resumed session runs against the base URL it was given"
                     (ss-base-url (session-load! cfg (ss-dir ss) #t)) "http://127.0.0.1:9/v1"))
      (let ((ss (session-create! cfg #f)))
        (session-append-user! ss "hi")
        (check-equal "and only one that was given is kept"
                     (json-alist-ref (session-read-meta (ss-dir ss)) "baseUrl" #f) "http://127.0.0.1:9/v1")
        (cfg-base-url-set! cfg #f)
        (session-refresh-endpoint! ss cfg)
        (session-write-meta! ss)
        (check-equal "a session switched to the provider's own URL keeps none"
                     (json-alist-ref (session-read-meta (ss-dir ss)) "baseUrl" #f) #f))
      (cfg-provider-set! cfg prov)
      (cfg-model-set! cfg model)
      (cfg-base-url-set! cfg url)
      (cfg-thinking-set! cfg th))
    (let ((ss (session-create! cfg #f)))
      (session-append-user! ss "hi")
      (check-equal "with no edit pending there is nothing to go back to" (vector-length (ss-prev-items-vec ss)) 0)
      (let* ((path (ss-transcript-path ss)) (saved (read-file-string path)))
        (check-equal "an unchanged transcript needs no action" (session-check-transcript-edit! ss) #f)
        (write-file-atomic! path "{\"items\":false}" #o600)
        (check-true "a non-array edit is rejected" (string? (session-check-transcript-edit! ss)))
        (check-equal "the previous transcript is restored on disk" (read-file-string path) saved))
      (write-file-atomic! (ss-transcript-path ss) "[{\"role\":\"user\",\"content\":\"short\"}]" #o600)
      (check-equal "the model's edit of its transcript is adopted" (session-check-transcript-edit! ss) 'adopted)
      (check-equal "and the transcript from before it is kept" (vector-length (ss-prev-items-vec ss)) 1)
      (session-append-user! ss "and this")
      (check-equal "complete with what is said meanwhile" (vector-length (ss-prev-items-vec ss)) 2)
      (session-append-assistant! ss "ok" "" '())
      (check-equal "until an answer shows the provider took the edit" (vector-length (ss-prev-items-vec ss)) 0)
      ;; your own edit, made while collar runs
      (let ((ts (tui-state-new cfg 80 24 #f)))
        (write-file-atomic! (ss-transcript-path ss) "[{\"role\":\"user\",\"content\":\"trimmed by hand\"}]" #o600)
        (tui-send-user! ts ss "next")
        (check-equal "an edit of your own is taken up with the next thing you say" (vector-length (ss-items-vec ss)) 2)
        (check-true "and you are told" (and (ts-flash-msg ts) #t)))
      ;; a provider refuses the conversation as too long
      (let* ((before (vector-length (ss-items-vec ss)))
             (record (session-start-over! ss)))
        (check-true "a conversation that no longer fits is kept as a file" (and record (file-exists? record)))
        (check-equal "with every message it had"
                     (vector-length (json-alist-ref (json-parse (read-file-string record)) "items" (vector))) before)
        (check-equal "and starts over with one message" (vector-length (ss-items-vec ss)) 1)
        (check-true "which says where the record is"
                    (str-contains? (json-alist-ref (vector-ref (ss-items-vec ss) 0) "content" "") record))
        (check-equal "what is only that message cannot start over again" (session-start-over! ss) #f))))
  (check-true "a refusal for length is recognised in a provider's own words"
              (and (oversize-refusal? 400 "HTTP 400: {\"error\":{\"message\":\"prompt is too long: 250000 tokens > 200000 maximum\"}}")
                   (oversize-refusal? 400 "This endpoint's maximum context length is 131072 tokens.")
                   (not (oversize-refusal? 400 "messages.0.content: field required"))
                   (not (oversize-refusal? 429 "context length"))))
  (check-true "a refusal for size or over the images is recognised too"
              (and (oversize-refusal? 413 "<html><head><title>413 Request Entity Too Large</title></head></html>")
                   (oversize-refusal? 400 "messages.1.content.0.image.source.base64: image exceeds 5 MB maximum")
                   (not (oversize-refusal? 401 "image"))))

  ;;; 16d. The model picker: favourites, their order, when a model was last used
  (let* ((a (make-model-entry "anthropic" "fable" #f '("off" "high")))
         (b (make-model-entry "openai" "astra" #f '("off" "high")))
         (c (make-model-entry "local" "zeta" #f '("off")))
         (ids (lambda (ms) (map me-id ms)))
         (used (list (list "local/zeta" 500) (list "openai/astra" 100 "high"))))
    (favourites-set! '())
    (check-equal "the list by name" (ids (mp-order (list c a b) 'name used)) '("astra" "fable" "zeta"))
    (check-equal "by when each was last used, the never used last"
                 (ids (mp-order (list a b c) 'recent used)) '("zeta" "astra" "fable"))
    (favourite-toggle! "openai/astra")
    (favourite-toggle! "anthropic/fable")
    (check-equal "in an order of your own: the favourites as you starred them, then the rest"
                 (ids (mp-order (list c a b) 'custom used)) '("astra" "fable" "zeta"))
    (favourite-move! "anthropic/fable" -1)
    (check-equal "a favourite moves up in that order" *favourites* '("anthropic/fable" "openai/astra"))
    (set! *favourites* '())
    (load-config '())
    (check-equal "the favourites and their order are kept in config.sexp" *favourites* '("anthropic/fable" "openai/astra"))
    (favourite-toggle! "anthropic/fable")
    (check-equal "starring a favourite takes its star away" *favourites* '("openai/astra"))
    (check-equal "how long ago, in one unit" (map fmt-ago '(120 7200 432000 1814400)) '("2 m" "2 h" "5 d" "3 w"))
    (model-used! "local" "zeta")
    (check-true "that a model is used is noted with the time"
                (let ((p (assoc "local/zeta" (models-used-read)))) (and p (> (cadr p) 1000000))))
    (let* ((cfg (load-config '()))
           (ts (tui-state-new cfg 100 30 #f))
           (mp (make-model-panel (list a b c) '() 0 "" "anthropic" "fable" #f #f #f "off" #f '() #f 'dim 'custom used))
           (row-with (lambda (text) (pair? (filter (lambda (r) (str-contains? r text))
                                                   (map strip-terminal-sequences (mp-render mp 100 40 0)))))))
      (mp-refilter! mp)
      (ts-model-panel-set! ts mp)
      (check-equal "the picker shows the level a model remembers, and never the level of another"
                   (list (mp-level-for mp b) (mp-level-for mp a) (mp-level-for mp c))
                   '("high" "off" "default"))
      (check-equal "the picker opens in your own order" (ids (mp-shown mp)) '("astra" "zeta" "fable"))
      (tui-handle-model-panel-key! ts 'tab)
      (check-equal "tab sorts by when each was last used" (ids (mp-shown mp)) '("zeta" "astra" "fable"))
      (check-equal "and stays on the model it was on" (me-id (mp-selected-model mp)) "astra")
      (tui-handle-model-panel-key! ts 'tab)
      (check-equal "then by name" (ids (mp-shown mp)) '("astra" "fable" "zeta"))
      (set! *open-providers* '("local"))
      (tui-handle-model-panel-key! ts 'tab)
      (let ((rows (lambda () (map (lambda (r) (if (pair? r) (car r) (me-id r))) (mp-shown mp)))))
        (check-equal "then by provider: a row for each, models only under the open ones"
                     (rows) '("anthropic" "local" "zeta" "openai"))
        (check-equal "a model in a folded provider leaves the list on its provider's row"
                     (mp-selected-row mp) '("openai" . 1))
        (tui-handle-model-panel-key! ts 'right)
        (check-equal "right opens the provider" (rows) '("anthropic" "local" "zeta" "openai" "astra"))
        (check-true "an open provider shows -, a folded one +, as in the transcript"
                    (and (row-with "- openai") (row-with "+ anthropic")))
        (tui-handle-model-panel-key! ts 'enter)
        (check-equal "enter folds it again, and does not choose a model"
                     (list (rows) (eq? (ts-model-panel ts) mp)) '(("anthropic" "local" "zeta" "openai") #t))
        (tui-handle-model-panel-key! ts "ast")
        (check-equal "a search finds models in a folded provider" (rows) '("openai" "astra"))
        (for-each (lambda (_) (tui-handle-model-panel-key! ts 'backspace)) '(1 2 3))
        (mp-index-set! mp (mp-row-index (mp-shown mp) b)))
      (tui-handle-model-panel-key! ts 'tab)
      (tui-handle-model-panel-key! ts 'down)
      (tui-handle-model-panel-key! ts 'ctrl-f)
      (check-equal "ctrl+f stars the model the list is on" *favourites* '("openai/astra" "local/zeta"))
      (check-equal "and the list stays on it" (me-id (mp-selected-model mp)) "zeta")
      (tui-handle-model-panel-key! ts 'alt-up)
      (check-equal "alt+up moves it up among the favourites" *favourites* '("local/zeta" "openai/astra"))
      (check-true "a favourite has a heart and no number" (row-with "♥ zeta"))
      (check-true "models header uses idiomatic tabs and has no 'sort' notice"
                  (and (row-with "Custom") (row-with "Recent") (row-with "Name") (row-with "Provider")
                       (not (row-with "sort"))))
      (check-true "the model in use says so, and the others when they were last used"
                  (and (row-with "in use") (row-with "now")
                       (row-with (fmt-ago (- (now-epoch) 500)))))
      (let ((before (cfg-model cfg)) (digits "\x1b0\x1b1\x1b2\x1b3\x1b4\x1b5\x1b6\x1b7\x1b8\x1b9"))
        (ts-in-buf-set! ts digits)
        (tui-drain-input! ts)
        (check-true "Alt and a digit leave the picker alone" (and (eq? (ts-model-panel ts) mp) (equal? before (cfg-model cfg))))
        (tui-handle-key! ts 'esc)
        (ts-in-buf-set! ts digits)
        (tui-drain-input! ts)
        (check-equal "Alt and a digit do not select a favourite or type text"
                     (list (cfg-model cfg) (ed-text (ts-editor ts)) (ts-flash-msg ts)) (list before "" #f))
        ;; Alt+N cycles favourites cleanly (including OpenRouter ids containing '/')
        (favourites-set! '("openrouter/anthropic/claude-sonnet-4.5" "openai/gpt-5"))
        (tui-handle-key! ts 'alt-n)
        (check-equal "Alt+N cycles to first favourite preserving nested model slash"
                     (list (cfg-provider cfg) (cfg-model cfg)) '("openrouter" "anthropic/claude-sonnet-4.5"))
        (tui-handle-key! ts 'alt-n)
        (check-equal "Alt+N cycles to second favourite"
                     (list (cfg-provider cfg) (cfg-model cfg)) '("openai" "gpt-5"))
        ;; Alt+T is removed and does NOT cycle thinking
        (let ((th-before (cfg-thinking cfg)))
          (ts-in-buf-set! ts "\x1bt")
          (tui-drain-input! ts)
          (check-equal "Alt+T is removed and does not alter thinking level" (cfg-thinking cfg) th-before))))
    (favourites-set! '()))

  ;;; 16e. Base16 palettes, custom Stylix base16, and ANSI-16 terminal mode
  (let* ((ts (tui-state-new (load-config '()) 40 20 #f))
         (bad (make-tool-item "t" "sh" "make test" 60 'error "failed\n" #t #f)))
    (vector-set! bad 10 7)
    (set! *detail* 1)
    (tui-append-item! ts bad)
    (let ((default (tui-build-transcript-lines ts 28)))
      (set-palette! "terminal")
      (let* ((rows (vector->list (tui-build-transcript-lines ts 28)))
             (all (str-join (append rows (render-startup-header "collar" 80)
                                    (render-thinking-slider 40 '("off" "high" "max") "max" "" 500)) "")))
        (check-true "the terminal palette emits zero RGB values and uses clean ANSI-16 defaults"
                    (and (not (str-contains? all "38;2;")) (not (str-contains? all "48;2;"))
                         (not (str-contains? (theme-code 'bg #t) "40m"))
                         (str-contains? (theme-code 'bg #t) "49m")
                         (str-contains? (theme-code 'text #f) "39m")
                         (str-contains? all "\x1b[31m")))
        (check-true "palette changes invalidate cached command rows" (not (string=? (vector-ref default 1) (list-ref rows 1))))
        (check-true "narrow compact failures keep the exit code and fit"
                    (and (str-contains? (strip-terminal-sequences (list-ref rows 1)) "exit 7")
                         (not (any (lambda (line) (> (visible-width line) 28)) rows)))))
      (for-each
       (lambda (name error-code)
         (set-palette! name)
         (check-true "named Base16 palettes color cached failures"
                     (str-contains? (vector-ref (tui-build-transcript-lines ts 28) 1) error-code)))
       '("Nord" "Gruvbox Dark" "Catppuccin Mocha" "Solarized Light" "Velvet & Steel" "Leather & Brass")
       '("38;2;191;97;106m" "38;2;251;73;52m" "38;2;243;139;168m" "38;2;220;50;47m"
         "38;2;254;88;124m" "38;2;224;85;85m"))
      ;; Custom Stylix Base16 mapping + btop-style row background helper
      (apply-base16-alist! '(("base00" . "#102030") ("base08" . "aa1122") ("base0D" . "#336699")))
      (set-palette! "custom")
      (check-equal "custom base16 base00 maps to bg" (palette-rgb 'bg) #(16 32 48))
      (check-equal "custom base16 base08 maps to error" (palette-rgb 'error) #(170 17 34))
      (check-equal "custom base16 base0D maps to accent" (palette-rgb 'accent) #(51 102 153))
      (set! *theme-bg?* #f)
      (check-equal "transparent bg yields empty screen bg code" (theme-screen-bg-code) "")
      (set! *theme-bg?* #t)
      (check-equal "theme bg yields base00 RGB bg code" (theme-screen-bg-code) "\x1b[48;2;16;32;48m")
      (check-true "apply-row-bg restores base00 after SGR resets"
                  (str-contains? (apply-row-bg "a\x1b[0mb" (theme-screen-bg-code)) "\x1b[0m\x1b[48;2;16;32;48m"))
      (set! *theme-bg?* #f)
      (set-palette! "default")))

  ;;; 17. Failures, and rows that are drawn once
  (let ((bad (make-tool-item "c" "bash" "make" 120 'error "boom\n" #t #f)))
    (check-true "a failure is a red $"
                (let ((row (cadr (tool-rows bad 'compact))))
                  (and (str-prefix? (string-append " " (theme-fg 'error "$")) row)
                       (str-prefix? " $ make" (strip-terminal-sequences row))))))
  (let* ((cfg (load-config '()))
         (ts (tui-state-new cfg 80 24 #f)))
    (tui-append-item! ts (vector 'user "one" #f))
    (tui-append-item! ts (vector 'assistant "two" "" ""))
    (let* ((a (tui-build-transcript-lines ts 80))
           (b (tui-build-transcript-lines ts 80)))
      (check-true "rows are drawn once and kept" (eq? (vector-ref a 1) (vector-ref b 1)))
      (check-true "and drawn again for another width"
                  (not (eq? (vector-ref a 1) (vector-ref (tui-build-transcript-lines ts 60) 1))))))

  (let ((item (make-tool-item "c" "bash" "make test" 120 'success "ok 1\nok 2" #f #f)))
    (check-equal "the pager gets the command and all it printed" (pager-text item) "$ make test\n\nok 1\nok 2\n"))

  ;;; 15. Secrets
  (check-true "a secret has a name a shell can hold" (secret-allowed-name? "GITHUB_TOKEN"))
  (check-equal "and not one the harness, the shell or the loader reads"
               (map secret-allowed-name? '("PATH" "LD_PRELOAD" "COLLAR_BIN" "9LIVES" "A-B" ""))
               '(#f #f #f #f #f #f))
  (let ((session (make-pathname tmp "sess-secret")))
    (mkdir-p-mode! session #o700)
    (check-equal "a session starts without secrets" (secrets-read session) '())
    (check-true "a secret is stored" (secret-store! session "TOKEN" "hunter2-hunter2"))
    (check-equal "and read back" (secrets-read session) '(("TOKEN" . "hunter2-hunter2")))
    (check-equal "what a command printed loses the value"
                 (secrets-redact "auth: hunter2-hunter2 ok" (secrets-read session))
                 "auth: [secret TOKEN] ok")
    (check-equal "a value too short to tell from text is left alone" (secrets-redact "abc" '(("X" . "abc"))) "abc")
    (let ((sj (shell-job-start! "t" "sh" "printf 'token=%s\\n' \"$TOKEN\"" 10 (secrets-read session))))
      (let wait () (unless (shell-job-pump! sj) (sleep-ms 20) (wait)))
      (check-equal "a command finds it in its environment, and the model gets the name"
                   (shell-job-format-result sj session 1)
                   "token=[secret TOKEN]\n\n[exit 0]"))
    (let* ((sj (shell-job-start! "call_1" "sh" "echo hunter2-hunter2; exit 3" 10 '())))
      (let wait () (unless (shell-job-pump! sj) (sleep-ms 20) (wait)))
      (shell-job-format-result sj session 2)
      (let* ((lines (filter (lambda (l) (> (string-length l) 0))
                            (str-split-lines (read-file-string (make-pathname session "events.jsonl")))))
             (ev (json-parse (last lines))))
        (check-equal "a finished command adds one line to events.jsonl" (length lines) 2)
        (check-equal "with its call id" (json-alist-ref ev "call_id" #f) "call_1")
        (check-equal "and exit status" (json-alist-ref ev "exit" #f) 3)
        (check-equal "the logged command loses a secret's value"
                     (json-alist-ref ev "command" #f) "echo [secret TOKEN]; exit 3")))
    (let ((sj (shell-job-start! "t" "sh" "echo FIRST; yes | head -n 2500000; echo LAST" 60 '())))
      (let wait () (unless (shell-job-pump! sj) (sleep-ms 5) (wait)))
      (let* ((text (shell-job-format-result sj session 3))
             (log (read-file-string (make-pathname session "logs/cmd-3.log")))
             (ends? (lambda (s end) (and (str-prefix? "FIRST\ny\n" s) (str-suffix? end s)))))
        (check-true "the model gets both ends of a long output" (ends? text "y\nLAST\n\n[exit 0]"))
        (check-true "within the limit" (< 51200 (string-length text) 52000))
        (check-true "of 5 MB, the log has both ends and says what it does not have"
                    (and (ends? log "y\nLAST\n") (str-contains? log " bytes were not kept]\n")
                         (< 1048576 (string-length log) 2200000)))))
    (cond-expand
      (linux
       (let ((sj (shell-job-start! "t" "sh" long-command 10 '())))
         (let wait () (unless (shell-job-pump! sj) (sleep-ms 5) (wait)))
         (check-equal "a command larger than the Linux argument limit runs"
                      (list (str-trim (shell-job-output-string sj)) (sj-exit-code sj)) '("400000" 3))))
      (else))
    (let ((sj (shell-job-start! "t" "/nonexistent/shell" "true" 10 '())))
      (let wait () (unless (shell-job-pump! sj) (sleep-ms 5) (wait)))
      (check-true "a shell that cannot start says why"
                  (str-contains? (shell-job-output-string sj) "/nonexistent/shell: No such file")))
    (let ((sj (shell-job-start! "t" "sh" "(sleep 1 &); exit 3" 10 '())))
      (let wait () (unless (shell-job-pump! sj) (sleep-ms 20) (wait)))
      (check-equal "a command keeps its exit status while something it started holds its output"
                   (sj-exit-code sj) 3))
    (check-equal "a call's timeout is a number or a string of one, held to 1..86400, else the default"
                 (map (lambda (v) (tool-call-timeout `(("command" . "x") ("timeout_s" . ,v)) 77))
                      (list 30 30.2 "45" 0 -5 'null "soon" 1e9))
                 '(30 31 45 77 77 77 77 86400))
    (check-equal "a call without a timeout gets the default" (tool-call-timeout '(("command" . "x")) 77) 77)
    (check-equal "a resumed call's timeout is held the same way"
                 (map (lambda (it) (vector-ref it 4))
                      (filter (lambda (it) (eq? (vector-ref it 0) 'tool))
                              (transcript->display-items
                               (vector `(("type" . "function_call") ("call_id" . "c1")
                                         ("arguments" . "{\"command\":\"sleep 9\",\"timeout_s\":2.5}")))
                               "sh")))
                 '(3))
    (check-equal "a command that is not a string runs nothing"
                 (map tool-call-command (list '(("command" . "ls")) '(("command" . #("ls"))) '()))
                 '("ls" "" ""))
    (let ((sj (shell-job-start! "t" "sh" "sleep 30" 10 '())))
      (sleep-ms 50)
      (shell-job-abort! sj)
      (check-true "a command that is stopped is reaped, not left a zombie"
                  (or (not (directory-exists? "/proc/self"))
                      (not (directory-exists? (string-append "/proc/" (number->string (sj-pid sj))))))))
    (set-environment-variable! "COLLAR_SESSION" session)
    (set-environment-variable! "COLLAR_UI" "0")
    (for-each
     (lambda (flag)
       (check-true "ask help prints usage without a prompt"
                   (str-prefix? "usage: collar ask "
                     (with-output-to-string
                       (lambda () (check-equal "ask help succeeds" (prompt-main "ask" (list flag)) 0)))))
       (check-true "secret help prints usage without a prompt"
                   (str-prefix? "usage: collar secret "
                     (with-output-to-string
                       (lambda () (check-equal "secret help succeeds" (secret-main (list flag)) 0))))))
     '("-h" "--help"))
    (check-equal "a secret that is stored needs no asking" (secret-main '("TOKEN")) 0)
    (check-equal "without the fullscreen interface there is no one to ask" (secret-main '("OTHER")) 1)
    (check-equal "a name that may not be a secret is refused" (secret-main '("PATH")) 2)
    (unset-environment-variable! "COLLAR_SESSION")
    (unset-environment-variable! "COLLAR_UI")
    ;; the command's side against the interface's side, played here
    (when (file-exists? "build/collar")
      (let* ((proc (proc-spawn (list "build/collar" "secret" "-t" "8" "NEWKEY" "for the registry")
                               `(("COLLAR_SESSION" . ,session) ("COLLAR_UI" . "1")) #t #f))
             (pid (vector-ref proc 0)))
        (let wait ((n 0))
          (let ((reqs (if (directory-exists? (asks-dir session))
                          (filter (lambda (f) (str-suffix? ".req" f)) (directory (asks-dir session)))
                          '())))
            (cond
              ((pair? reqs)
               (let ((req (make-pathname (asks-dir session) (car reqs))))
                 (check-equal "the request names the secret and says why" (read-file-string req) "NEWKEY\nfor the registry\n")
                 (secret-store! session "NEWKEY" "s3cr3t-value")
                 (tui-secret-answer! req "ok")))
              ((< n 240) (sleep-ms 25) (wait (+ n 1)))
              (else (check-true "the command left a request" #f)))))
        (let reap ((n 0))
          (let ((code (proc-wait-nb pid)))
            (cond
              (code (check-equal "the command returns once you have answered" code 0))
              ((< n 400) (sleep-ms 25) (reap (+ n 1)))
              (else (check-true "the command returned" #f)))))
        (fd-close! (vector-ref proc 1))))

    ;;; 18. Security isolation, Outbound Egress Gate, askpass FIFO, Budget, --no-tools/--ephemeral, Landlock & VT
    ;; 18a. secret-env stays strictly in memory (never leaks into process env) and child env strips API keys
    (let* ((sfile (make-pathname tmp "isolated-api-key.txt"))
           (_ (write-file-atomic! sfile "sk-ant-isolated-secret-99999999\n" #o600))
           (cfg (load-config '())))
      (unset-environment-variable! "COLLAR_TEST_SECRET_VAR")
      (apply-config-sexp! cfg `(collar-config-v1 (secret-env . (("COLLAR_TEST_SECRET_VAR" . ,sfile)))))
      (cfg-ensure-secrets! cfg)
      (check-equal "secret-env is NOT exported into process environment"
                   (get-environment-variable "COLLAR_TEST_SECRET_VAR") #f)
      (check-equal "cfg-secret-or-env reads in-memory secret cleanly"
                   (cfg-secret-or-env cfg "COLLAR_TEST_SECRET_VAR") "sk-ant-isolated-secret-99999999")
      (let* ((ss (session-create! cfg #t))
             (cenv (session-child-env ss cfg))
             (ss-hl (session-create! cfg #f))
             (cenv-hl (session-child-env ss-hl cfg)))
        (check-equal "session-child-env unsets ANTHROPIC_API_KEY" (assoc "ANTHROPIC_API_KEY" cenv) '("ANTHROPIC_API_KEY" . #f))
        (check-equal "session-child-env unsets custom secret-env var"
                     (assoc "COLLAR_TEST_SECRET_VAR" cenv) '("COLLAR_TEST_SECRET_VAR" . #f))
        (check-equal "COLLAR_WAKE is unset unless asked for" (assoc "COLLAR_WAKE" cenv) '("COLLAR_WAKE" . #f))
        (check-equal "the model's shell in the fullscreen interface gets COLLAR_WAKE=1"
                     (assoc "COLLAR_WAKE" (session-child-env ss cfg #t)) '("COLLAR_WAKE" . "1"))
        (check-true "interactive session wires SUDO_ASKPASS & SSH_ASKPASS"
                    (and (assoc "SUDO_ASKPASS" cenv) (assoc "SSH_ASKPASS" cenv)
                         (equal? (cdr (assoc "SSH_ASKPASS_REQUIRE" cenv)) "force")))
        (for-each
         (lambda (label env)
           (check-equal (string-append label " sets non-interactive editor/pager defaults")
                        (map (lambda (k) (let ((p (assoc k env))) (and p (cdr p))))
                             '("EDITOR" "VISUAL" "GIT_EDITOR" "JJ_EDITOR" "PAGER" "GIT_TERMINAL_PROMPT"))
                        '("false" "false" "false" "false" "cat" "0")))
         '("interactive session" "headless session")
         (list cenv cenv-hl))
        ;; Child shell sees non-interactive defaults even when outer env sets an editor/pager,
        ;; fails closed if $EDITOR or $JJ_EDITOR is invoked, allows per-command override,
        ;; and leaves collar's own parent environment untouched.
        (let ((old-ed (get-environment-variable "EDITOR"))
              (old-jj (get-environment-variable "JJ_EDITOR"))
              (old-pg (get-environment-variable "PAGER")))
          (set-environment-variable! "EDITOR" "vim")
          (set-environment-variable! "JJ_EDITOR" "hx")
          (set-environment-variable! "PAGER" "less")
          (let ((sj (shell-job-start!
                     "nonint" "sh"
                     "printf '%s|%s|%s|%s|%s|%s\\n' \"$EDITOR\" \"$VISUAL\" \"$GIT_EDITOR\" \"$JJ_EDITOR\" \"$PAGER\" \"$GIT_TERMINAL_PROMPT\"; \"$JJ_EDITOR\"; rc=$?; JJ_EDITOR=true; \"$JJ_EDITOR\"; printf 'rc=%d override=%d\\n' \"$rc\" \"$?\""
                     10 cenv-hl)))
            (let wait () (unless (shell-job-pump! sj) (sleep-ms 15) (wait)))
            (check-equal "child shell runs with fail-closed non-interactive env and allows inline override"
                         (shell-job-output-string sj)
                         "false|false|false|false|cat|0\nrc=1 override=0\n"))
          (check-equal "parent EDITOR stays untouched" (get-environment-variable "EDITOR") "vim")
          (check-equal "parent PAGER stays untouched" (get-environment-variable "PAGER") "less")
          (if old-ed (set-environment-variable! "EDITOR" old-ed) (unset-environment-variable! "EDITOR"))
          (if old-jj (set-environment-variable! "JJ_EDITOR" old-jj) (unset-environment-variable! "JJ_EDITOR"))
          (if old-pg (set-environment-variable! "PAGER" old-pg) (unset-environment-variable! "PAGER")))))

    ;; 18b. Outbound Egress Secret Scanner & Redactor
    (check-true "local-url? identifies localhost / 127.0.0.1 / cli://"
                (and (local-url? "http://localhost:8080/v1")
                     (local-url? "http://127.0.0.1:11434")
                     (local-url? "cli://claude")
                     (not (local-url? "https://api.anthropic.com"))
                     (not (local-url? "https://openrouter.ai/api/v1"))))
    (check-equal "local-url? goes by the host, not by how the URL starts"
                 (map local-url? '("http://localhost" "https://[::1]:8443/v1" "http://127.1.2.3/x"
                                   "http://user@127.0.0.1:8080" "http://0.0.0.0:1234"
                                   "http://localhost.example.com/v1" "http://127.0.0.1.example.com"
                                   "http://localhost@example.com/" "http://127.example.com"
                                   "http://localhost-gpu.corp:8000" "ftp://localhost" "localhost"))
                 '(#t #t #t #t #t #f #f #f #f #f #f #f))
    (let* ((sample (string-append
                    "ANTHROPIC_KEY=sk-ant-api03-abcdefghijklmnopqrstuvwxyz123456\n"
                    "AWS=AKIA9X8W7V6U5T4S3R2Q\n"
                    "AWS_DOC=AKIAIOSFODNN7EXAMPLE\n"
                    "GH=ghp_1234567890abcdefghijklmnopqrstuvwxyz\n"
                    "DB_PASSWORD=super_secret_prod_pass_999\n"
                    "SAFE_TOKEN=changeme_example_placeholder\n"
                    "-----BEGIN OPENSSH PRIVATE KEY-----\nAAAAb3NzaC1rZXk=\n-----END OPENSSH PRIVATE KEY-----\n"))
           (findings (egress-scan-patterns sample))
           (labels (map ef-label findings))
           (redacted (egress-redact sample findings)))
      (check-true "egress scanner catches Anthropic, AWS, GitHub, .env, and PEM keys"
                  (and (member "Anthropic API key" labels)
                       (member "AWS access key" labels)
                       (member "GitHub token" labels)
                       (member "env DB_PASSWORD" labels)
                       (member "PEM private key" labels)
                       (not (member "env SAFE_TOKEN" labels))))
      (check-true "egress scanner ignores AWS documentation EXAMPLE placeholder"
                  (str-contains? redacted "AKIAIOSFODNN7EXAMPLE"))
      (check-true "egress-redact replaces secrets with clear labels"
                  (and (str-contains? redacted "[redacted: Anthropic API key]")
                       (str-contains? redacted "[redacted: PEM private key]")
                       (not (str-contains? redacted "AKIA9X8W7V6U5T4S3R2Q"))))
      (let ((allowed (egress-scan-patterns sample '("AKIA9X8W7V6U5T4S3R2Q"))))
        (check-true "session-allowed secret is skipped by egress scanner"
                    (not (member "AWS access key" (map ef-label allowed))))))

    ;; 18c. collar askpass zero-disk 0600 FIFO end-to-end test
    (when (file-exists? "build/collar")
      (let* ((proc (proc-spawn (list "build/collar" "askpass" "-t" "8" "[sudo] password:")
                               `(("COLLAR_SESSION" . ,session) ("COLLAR_UI" . "1")) #t #f))
             (pid (vector-ref proc 0))
             (rfd (vector-ref proc 1)))
        (let wait ((n 0))
          (let ((asks (if (directory-exists? (asks-dir session))
                          (filter (lambda (f) (str-suffix? ".askpass" f)) (directory (asks-dir session)))
                          '())))
            (cond
              ((pair? asks)
               (let* ((req (make-pathname (asks-dir session) (car asks)))
                      (fifo (string-append (substring req 0 (- (string-length req) 8)) ".fifo")))
                 (check-equal "askpass request holds prompt text" (str-trim (read-file-string req)) "[sudo] password:")
                 (check-true "askpass FIFO exists before answering" (file-exists? fifo))
                 (tui-fifo-answer! (vector "[sudo] password:" fifo req "" "sudo -A id") "s3cr3t-pw!")))
              ((< n 200) (sleep-ms 25) (wait (+ n 1)))
              (else (check-true "askpass posted .askpass request" #f)))))
        (let loop ((chunks '()) (n 0))
          (let ((c (fd-read-nb rfd 1024)))
            (cond
              ((not c)
               (fd-close! rfd)
               (let ((code (let w ((k 0)) (or (proc-wait-nb pid) (and (< k 100) (sleep-ms 10) (w (+ k 1)))))))
                 (check-equal "askpass exits 0 when answered" code 0)
                 (check-equal "askpass prints password once on stdout" (apply string-append (reverse chunks)) "s3cr3t-pw!\n")))
              ((string=? c "") (if (< n 200) (begin (sleep-ms 20) (loop chunks (+ n 1))) (fd-close! rfd)))
              (else (loop (cons c chunks) n)))))))

    (check-equal "no choices means a written answer" (question-options '("Where?")) '())
    (check-equal "ambiguous labels are refused" (question-options '("Which?" "A: first" "A: second")) #f)
    (check-equal "a question cannot style the terminal" (question-options '("\x1b[31mred")) #f)
    (when (file-exists? "build/collar")
      (let* ((cfg (load-config '())) (ss (session-create! cfg #t)) (ts (tui-state-new cfg 60 20 #f)))
        (ts-session-set! ts ss)
        (ts-jobs-set! ts (cons (now-ms) 1)) ; no foreground command
        (for-each
         (lambda (key expected)
           (let ((sj (shell-job-start! "q" "sh" "f=build/collar; \"$f\" ask 'Where?' 'Here: Local' 'There: Remote'"
                                       5 (session-child-env ss cfg))))
             (when (equal? key "2") (ts-tool-job-set! ts (cons sj #f)))
             (let wait ()
               (unless (shell-job-pump! sj)
                 (tui-asks-tick! ts (now-ms))
                 (when (ts-question ts)
                   (let ((text (str-join (question-render (ts-question ts) 60 20) "\n")))
                     (check-true "the question shows both descriptions"
                                 (and (str-contains? text "Local") (str-contains? text "Remote"))))
                   (if (eq? key 'paste) (tui-take-paste! ts "Somewhere\nelse") (tui-handle-key! ts key))
                   (when (ts-question ts) (tui-handle-key! ts 'enter)))
                 (sleep-ms 10) (wait)))
             (check-equal "ask returns a label, written answer or cancellation"
                          (list (sj-exit-code sj) (shell-job-output-string sj)) expected)
             (when (equal? key "2")
               (let* ((text (string-append (make-string 2048 #\x) (shell-job-format-result sj (ss-dir ss) 1)))
                      (recent (string-append (make-string 33000 #\y) "\n[exit 0]"))
                      (items (list->vector (tool-result-items 'openai-chat `(("q" . ,text) ("r" . ,recent)) ""))))
                 (check-equal "handoff keeps the answer from a wrapper" (handoff-items (ss-dir ss) items) items))
               (ts-tool-job-set! ts #f))
             (check-equal "ordinary answers are not passwords" (ts-ephemeral-secrets ts) '())
             (check-equal "ask removes the request and FIFO" (directory (asks-dir (ss-dir ss))) '())))
         '("2" paste esc) '((0 "There\n") (0 "Somewhere else\n") (1 "collar: ask: cancelled\n")))))

    (let* ((cfg (load-config '())) (ss (session-create! cfg #t)) (ts (tui-state-new cfg 60 20 #f)))
      (ts-session-set! ts ss)
      (ts-vcs-set! ts #f)
      (check-equal "RPC is off by default" *rpc* #f)
      (check-equal "RPC refuses editor references" (rpc-text? (utf8-encode-cp #x100000)) #f)
      (check-equal "RPC refuses controls" (rpc-text? "a\x1bb") #f)
      (check-true "RPC accepts multiline text" (rpc-text? "one\ntwø"))
      (check-true "RPC refuses unknown providers" (str-prefix? "-" (rpc-dispatch! ts "model bogus/test")))
      (check-equal "RPC accepts the Responses alias" (rpc-dispatch! ts "model openai-responses/test") "+")
      (check-equal "RPC selects Gemini" (rpc-dispatch! ts "model gemini/test") "+")
      (check-equal "RPC sets the session endpoint" (list (ss-proto ss) (ss-model ss)) '(gemini "test"))
      (tui-send-queued! ts ss '(rpc . "!not a command"))
      (check-equal "remote messages stay out of Up" (session-prompts ss) '())
      (check-true "tree prefill cannot enter shell mode" (str-prefix? "rpc · " (tn-label (car (ss-tree-nodes ss)))))
      (ts-phase-set! ts 'streaming)
      (check-equal "RPC queues literal text" (rpc-dispatch! ts "send /new") "+")
      (tui-cancel-active! ts)
      (check-equal "remote steering does not become a draft" (ed-text (ts-editor ts)) ""))

    ;; 18d. Cost budget, child cost roll-up, --no-tools, OSC-8 links & Kitty CSI decoder
    (let* ((cfg (load-config '("--budget" "1.50" "--no-tools" "--ephemeral" "--leash" "vault-shield")))
           (ss (session-create! cfg #f)))
      (check-equal "CLI flags parse budget, no-tools, ephemeral, leash"
                   (list (cfg-budget cfg) (cfg-no-tools? cfg) (cfg-ephemeral? cfg) (cfg-leash cfg))
                   '(1.5 #t #t "vault-shield"))
      (check-equal "not over budget initially" (session-over-budget? ss) #f)
      (ss-total-cost-set! ss 0.75)
      (check-true "meter includes / $budget" (str-contains? (session-meter-line ss) "$0.7500 / $1.50"))
      ;; Simulate child RLM worker writing cost to child-costs.log
      (write-file-atomic! (make-pathname (ss-dir ss) "child-costs.log") "0.800000\n" #o600)
      (session-ingest-child-costs! ss)
      (check-true "child cost roll-up triggers session-over-budget?" (session-over-budget? ss))
      (when (directory-exists? (ss-dir ss)) (delete-directory (ss-dir ss) #t))
      ;; --no-tools omits tools across all protocols
      (for-each (lambda (proto)
                  (let ((req (prov-build-request proto "m" "sys" #() "bash" no-tools?: #t)))
                    (if (eq? proto 'claude-code)
                        (check-equal "no-tools claude-code empty tool vec" (vector-length (cdr (assoc 'tools req))) 0)
                        (check-equal (format "no-tools omits tools for ~A" proto) (assoc "tools" req) #f))))
                '(anthropic openai-chat openai-responses codex claude-code)))

    ;; Sharing the encoded transcript must not change a provider's request.
    (let ((path (make-pathname tmp "request.json"))
          (user '(("role" . "user") ("content" . "one\nline")))
          (reply '(("role" . "assistant") ("content" . "two"))))
      (for-each
       (lambda (proto)
         (for-each
          (lambda (items)
            (let ((req (prov-build-request proto "m" "sys" items "bash" no-tools?: (zero? (vector-length items)))))
              (prov-write-request! path proto req)
              (let ((sent (json-parse (read-file-string path))))
                (check-equal (format "~A request with ~A items" proto (vector-length items))
                             (map (lambda (kv) (assoc (car kv) sent)) req) req))))
          (list #() (vector user) (vector user reply) (vector user))))
       '(anthropic openai-chat openai-responses codex)))

    ;; OSC-8 links + wrap safety + Kitty CSI keyboard decoder
    (let* ((md-link (render-inline-md "read [docs](https://example.com/guide)"))
           (wrapped (wrap-text-with-ansi (osc8-link "https://example.com/a/very/long/path" "clickable-very-long-label-text") 14)))
      (check-true "Markdown links emit OSC-8 hyperlinks" (str-contains? md-link "\x1b]8;;https://example.com/guide\x07"))
      (check-equal "a link labelled with its URL prints once"
                   (render-inline-md "[https://example.org](https://example.org)")
                   (render-inline-md "https://example.org"))
      (check-equal "a different label keeps the address"
                   (visible-width md-link) (string-length "read docs (https://example.com/guide)"))
      (check-true "wrapped OSC-8 link closes on line 1 and reopens on line 2"
                  (and (>= (length wrapped) 2)
                       (str-contains? (car wrapped) "\x1b]8;;\x07")
                       (str-prefix? "\x1b]8;;https://example.com/a/very/long/path\x07" (cadr wrapped)))))
    (check-equal "a bare URL in command output becomes a link, without the full stop"
                 (linkify-bare-urls "see https://example.com/x.")
                 "see \x1b]8;;https://example.com/x\x07https://example.com/x\x1b]8;;\x07.")
    (check-equal "a coloured URL in command output ends at the colour reset"
                 (linkify-bare-urls "\x1b[34mhttps://a.example\x1b[0m")
                 "\x1b[34m\x1b]8;;https://a.example\x07https://a.example\x1b]8;;\x07\x1b[0m")
    (check-equal "a line of command output without a URL is left as it is"
                 (linkify-bare-urls "no links: ftp, http, //") "no links: ftp, http, //")
    (check-equal "the link under a column: none before its label, its URL across it, none after"
                 (map (lambda (c) (osc8-url-at (string-append "漢 " (osc8-link "https://a.example" (theme-fg 'teal "docs")) " x") c))
                      '(2 3 6 7))
                 '(#f "https://a.example" "https://a.example" #f))
    (check-equal "an OSC 8 with an empty URI, such as a clean-copy marker, ends the link"
                 (map (lambda (c) (osc8-url-at (string-append "\x1b]8;;https://a.example\x07ab" CC-MARK "cd") c)) '(1 2))
                 '("https://a.example" #f))
    ;; Images in answers
    (check-equal "an image line" (md-image-line "![plot](out/plot.png)") '("plot" . "out/plot.png"))
    (check-equal "an image line with the path in <>" (md-image-line "![a](<my plot.png>)") '("a" . "my plot.png"))
    (check-equal "an image line with a title" (md-image-line "![a](x.png \"The plot\")") '("a" . "x.png"))
    (check-equal "text around an image is no image line" (md-image-line "see ![a](x.png) here") #f)
    (check-equal "a link is no image line" (md-image-line "[a](x.png)") #f)
    (check-equal "an image fits its own size" (image-box 200 100 10 20 60 16) '(20 . 5))
    (check-equal "a wide image fits the width" (image-box 1920 1080 10 20 100 30) '(100 . 28))
    (check-equal "a tall image fits the height" (image-box 100 2000 10 20 100 10) '(1 . 10))
    (let ((rows (image-placeholder-rows 258 4 3)))
      (check-equal "a box of 3 rows" (length rows) 3)
      (check-true "each row is 4 cells" (not (any (lambda (r) (not (= (visible-width r) 4))) rows)))
      (check-true "the image number is the foreground colour" (str-prefix? "\x1b[38;2;0;1;2m" (car rows)))
      (check-true "the second row is marked as row 1"
                  (str-contains? (cadr rows) (string-append (utf8-encode-cp #x10EEEE) (utf8-encode-cp #x030D)))))
    (let ((seq (kitty-image-transmit 7 (make-string 4000 #\x))))
      (check-true "an image is sent in chunks, the first with the image number"
                  (str-prefix? "\x1b_Ga=t,f=100,t=d,i=7,q=2,m=1;" seq))
      (check-true "the last chunk ends the image" (str-contains? seq "\x1b_Gq=2,m=0;")))
    (let* ((dir (create-temporary-directory))
           (png (string-append dir "/p.png"))
           (seen *terminal-images?*))
      (call-with-output-file png
        (lambda (p) (write-string (string-append "\x89PNG\r\n\x1a\n\x00\x00\x00\x0dIHDR"
                                                 "\x00\x00\x00\xc8\x00\x00\x00\x64" (make-string 40 #\x00))
                                  #f p)))
      (set! *terminal-images?* #f)
      (let ((rows (image-rows "plot" png 60)))
        (check-equal "a terminal without images shows the path only" (length rows) 1)
        (check-true "the path is a file link" (str-contains? (car rows) "\x1b]8;;file://")))
      (check-true "a missing file says so"
                  (str-contains? (strip-terminal-sequences (car (image-rows "" (string-append dir "/no.png") 60)))
                                 "(not found)"))
      (set! *terminal-images?* #t)
      (let ((screen (list->vector (image-rows "plot" png 60))))
        (check-equal "a 200x100 image is 5 rows and the path" (vector-length screen) 6)
        (check-equal "an image off the screen is not sent" (images-to-send (vector "text")) '())
        (check-equal "the image is sent and placed before the frame" (length (images-to-send screen)) 2)
        (check-equal "an image is sent once" (images-to-send screen) '()))
      (check-equal "a narrower answer places it again"
                   (length (images-to-send (list->vector (image-rows "plot" png 10)))) 1)
      (images-forget!)
      (set! *terminal-images?* seen)
      (delete-directory dir #t))
    ;; Formulas and diagrams
    (check-equal "the start of a formula is closed"
                 (map tex-close '("\\frac{a" "\\fr" "x^" "\\left( x" "\\begin{pmatrix} a & b \\" "\\left\\{ a_{i"))
                 '("\\frac{a}{}" "" "x^{}" "\\left( x\\right." "\\begin{pmatrix} a & b \\end{pmatrix}"
                   "\\left\\{ a_{i}\\right."))
    (check-equal "a formula goes to its program on one line, without comments"
                 (drawing-input 'math "a % note\n+ 5\\% b" #f) "{}a  + 5\\% b\n")
    (check-equal "an open diagram ends at its last whole line"
                 (drawing-input 'mermaid "graph LR\nA --> B\nB --" #t) "graph LR\nA --> B\n")
    (check-equal "dollar signs that are no formula"
                 (map (lambda (s) (md-inline-math s 0)) '("$5 and $10" "$HOME and $PATH" "$A/$B" "$ x$"))
                 '(#f #f #f #f))
    (check-equal "formulas within a line"
                 (map (lambda (s) (md-inline-math s 0)) '("$x^2$ is" "\\(a+b\\) c"))
                 '(("x^2" . 5) ("a+b" . 7)))
    (let* ((block (lambda (s) (md-drawing (list->vector (str-split-lines s)) 0))))
      (check-equal "a closed formula" (block "$$\nx\n$$\nafter") (vector 'math "\nx\n" #f 3))
      (check-equal "an open diagram" (block "```mermaid\ngraph LR") (vector 'mermaid "graph LR" #t 2))
      (check-equal "a blank line: not a formula" (block "$$\nx\n\ny") #f))
    (let* ((dir (create-temporary-directory))
           (program (string-append dir "/utftex"))
           (path (get-environment-variable "PATH"))
           (images? *terminal-images?*)
           (plain (lambda (s) (map strip-terminal-sequences (render-markdown s 40 0))))
           (settle (lambda ()
                     (let loop ((left 500))
                       (drawings-pump!)
                       (when (and (drawings-pending?) (> left 0)) (sleep-ms 10) (loop (- left 1)))))))
      ;; It draws what it reads between bars, and fails on "bad".
      (call-with-output-file program
        (lambda (p) (display "#!/bin/sh\nread -r l\ncase $l in *bad*) exit 1;; esac\nprintf '|%s|\\n' \"$l\"\n" p)))
      (set-file-permissions! program #o755)
      (set-environment-variable! "PATH" (string-append dir ":" path))
      (set! *drawing-pipelines-found* #f)
      (set! *terminal-images?* #f)
      (drawings-forget!)
      (check-true "the source is shown until the drawing is ready" (member "x" (plain "$$x$$")))
      (settle)
      (check-equal "then the drawing is" (plain "$$x$$") '("|{}x|"))
      (plain "$$x + \\frac{1")
      (settle)
      (check-equal "an open formula is drawn closed" (plain "$$x + \\frac{1") '("|{}x + \\frac{1}{}|"))
      (check-equal "that drawing stays while the formula grows"
                   (plain "$$x + \\frac{1}{2}") '("|{}x + \\frac{1}{}|"))
      (settle)
      (check-equal "until the next is ready" (plain "$$x + \\frac{1}{2}$$") '("|{}x + \\frac{1}{2}|"))
      (for-each (lambda (s) (plain s) (settle)) '("$$ok" "$$ok bad"))
      (check-equal "the start of a formula that cannot be drawn keeps its last drawing" (plain "$$ok bad") '("|{}ok|"))
      (plain "$$ok bad$$")
      (settle)
      (check-true "the whole of one does not" (member "ok bad" (plain "$$ok bad$$")))
      (plain "$$bad$$")
      (settle)
      (check-true "a formula that cannot be drawn is shown as its source" (member "bad" (plain "$$bad$$")))
      (check-true "and is not tried again" (begin (plain "$$bad$$") (drawings-pump!) (not (drawings-pending?))))
      (plain "so $y$ is")
      (settle)
      (check-equal "a formula within a line" (plain "so $y$ is") '("so |{}y| is"))
      (let* ((copy (lambda (s from to)
                     (let ((rows (list->vector (render-markdown s 40 0))))
                       (extract-clean-selection rows (sel-pt 0 from)
                                                (sel-pt (- (vector-length rows) 1) to))))))
        (check-equal "a line copies with the source of its formula" (copy "so $y$ is" 0 11) "so $y$ is")
        (check-equal "also when the selection ends in the formula" (copy "so $y$ is" 0 5) "so $y$")
        (check-equal "and without it beside the formula" (copy "so $y$ is" 0 2) "so")
        (render-markdown "a\n$$\ny\n$$\nb" 40 0)
        (settle)
        (check-equal "a drawn formula copies as its source" (copy "a\n$$\ny\n$$\nb" 0 1) "a\n$$\ny\n$$\n\nb"))
      ;; Within a line where the terminal shows images: a 200x100 image, whatever is asked for.
      (for-each
       (lambda (name script)
         (let ((file (string-append dir "/" name)))
           (call-with-output-file file (lambda (p) (display (string-append "#!/bin/sh\n" script "\n") p)))
           (set-file-permissions! file #o755)))
       '("render-svg" "resvg")
       (list "cat" (string-append "cat > /dev/null\nprintf '\\211PNG\\r\\n\\032\\n\\0\\0\\0\\015IHDR\\0\\0\\0\\310\\0\\0\\0\\144'"
                                  "\nprintf %040d 0")))
      (set! *drawing-pipelines-found* #f)
      (set! *terminal-images?* #t)
      (render-markdown "so $y$ is" 40 0)
      (settle)
      (let ((row (car (render-markdown "so $y$ is" 40 0))))
        (check-equal "an image within a line is one row high" (visible-width row) 10)
        (check-equal "it is sent with that line" (length (images-to-send (vector row))) 2)
        (check-equal "and copied as its source"
                     (extract-clean-selection (vector row) (sel-pt 0 0) (sel-pt 0 10)) "so $y$ is"))
      (images-forget!)
      (set! *terminal-images?* images?)
      (set-environment-variable! "PATH" path)
      (set! *drawing-pipelines-found* #f)
      (delete-directory dir #t))
    (check-equal "Kitty CSI 27u decodes to instant esc" (parse-kitty-csi "27u") 'esc)
    (check-equal "Kitty CSI 9;2u decodes to shift-tab" (parse-kitty-csi "9;2u") 'shift-tab)
    (check-equal "Kitty CSI 13;3u decodes to alt-enter" (parse-kitty-csi "13;3u") 'alt-enter)
    (check-equal "Kitty CSI 99;5u decodes to ctrl-c" (parse-kitty-csi "99;5u") 'ctrl-c)
    (check-equal "Kitty CSI 110;3u decodes to alt-n" (parse-kitty-csi "110;3u") 'alt-n)
    (check-equal "Kitty CSI 110;5u decodes to ctrl-n" (parse-kitty-csi "110;5u") 'ctrl-n)
    (check-equal "Kitty CSI 116;5u decodes to ctrl-t" (parse-kitty-csi "116;5u") 'ctrl-t)
    (check-equal "Kitty CSI 111;5u decodes to ctrl-o" (parse-kitty-csi "111;5u") 'ctrl-o)
    (check-equal "Kitty CSI 112;5u decodes to ctrl-p" (parse-kitty-csi "112;5u") 'ctrl-p)
    (check-equal "Kitty CSI 116:84;6u decodes shifted ctrl-t" (parse-kitty-csi "116:84;6u") 'ctrl-t)
    (check-equal "Kitty CSI key release (:3) is ignored" (parse-kitty-csi "116;5:3u") #f)
    (check-equal "Kitty CSI Super modifier does not insert text" (parse-kitty-csi "116;9u") #f)
    (check-equal "Kitty CSI decodes Ctrl+Backspace, Ctrl+Y, Ctrl+/ and Ctrl+Z"
                 (map parse-kitty-csi '("127;5u" "127;3u" "127u" "121;5u" "47;5u" "122;5u"))
                 '(word-back word-back backspace ctrl-y undo ctrl-z))
    (check-equal "CSI functional keys ignore Kitty NumLock (128) and CapsLock (64) bits"
                 (map parse-csi-key
                      '("A" "1;129A" "1;65B" "1;193C" "1;129:2D" "1;129:3A"
                        "1;129H" "1;129F" "1;129~" "4;129~" "3;129~" "5;129~" "6;129~"
                        "1;133D" "1;131C" "1;131A" "1;131B" "3;133~" "3;131~" "1;130Z"
                        "27;2;13~" "27;3;13~" "27;5;13~"))
                 '(up up down right left #f
                   home end home end delete page-up page-down
                   word-left word-right alt-up alt-down alt-d alt-d shift-tab
                   newline alt-enter newline))
    (check-equal "CSI functional keys reject Super/Hyper/Meta and malformed sequences"
                 (map parse-csi-key '("1;9A" "1;137A" "1;A" "1;0A" "2;129A" "1;129:1:2A" ";129A" "3;;~"))
                 '(#f #f #f #f #f #f #f #f))
    (check-equal "Kitty keypad keys decode and unknown PUA functional keys do not insert text"
                 (map parse-kitty-csi '("57414;129u" "57414;130u" "57417u" "57418;5u" "57399;129u" "57358u"))
                 '(enter newline left word-right "0" #f))
    (let* ((ts (tui-state-new (load-config '()) 80 24 #f))
           (ed (ts-editor ts))
           (feed! (lambda (s)
                    (ts-in-buf-set! ts (string-append (ts-in-buf ts) s))
                    (tui-drain-input! ts))))
      (feed! "abcd\x1b[1;129D\x1b[1;129DX\x1b[1;129CY")
      (check-equal "NumLock arrow keys move the cursor in the prompt editor"
                   (ed-text ed) "abXcYd")
      (ed-text-set! ed "")
      (ed-cursor-set! ed 0)
      (feed! "/lo\x1b[1;129B\t")
      (check-equal "NumLock arrow keys navigate slash command completions"
                   (ed-text ed) "/logout "))
    (let* ((ts (tui-state-new (load-config '()) 80 24 #f))
           (ed (ts-editor ts))
           (type! (lambda (s) (for-each (lambda (c) (tui-handle-key! ts (string c))) (string->list s)))))
      (type! "cat src/main.scm")
      (tui-handle-key! ts 'word-back)
      (check-equal "Ctrl+Backspace deletes back to the start of a word" (ed-text ed) "cat src/main.")
      (tui-handle-key! ts 'ctrl-w)
      (check-equal "Ctrl+W deletes back to whitespace" (ed-text ed) "cat ")
      (tui-handle-key! ts 'ctrl-y)
      (check-equal "Ctrl+Y puts back what Ctrl+W deleted" (ed-text ed) "cat src/main.")
      (tui-handle-key! ts 'undo)
      (check-equal "Ctrl+/ undoes the Ctrl+Y" (ed-text ed) "cat ")
      (tui-handle-key! ts 'undo)
      (tui-handle-key! ts 'undo)
      (check-equal "Ctrl+/ undoes each deletion in turn" (ed-text ed) "cat src/main.scm")
      (tui-handle-key! ts 'undo)
      (check-equal "a typed word is one undo step" (ed-text ed) "cat src/main.")
      (ed-text-set! ed "abcdef\nxy\nabcdef")
      (ed-cursor-set! ed (string-length "abcdef\nxy\nabcd"))
      (editor-move-line! ed -1)
      (check-equal "Up keeps the column, or stops at the end of a shorter line"
                   (ed-cursor ed) (string-length "abcdef\nxy"))
      (editor-move-line! ed 1)
      (check-equal "Down keeps the column" (ed-cursor ed) (string-length "abcdef\nxy\nab")))
    (let ((ed (editor-new)))
      (editor-history-push! ed "kept across runs" #f)
      (editor-history-push! ed "!! cat .env" #t))
    (let ((ed (editor-new)))
      (editor-history-ensure! ed)
      (editor-history-prev! ed (ed-history ed))
      (check-equal "the prompt history outlives the process, without private commands"
                   (ed-text ed) "kept across runs"))
    (check-equal "malformed Kitty CSI sequences fail closed without crashing"
                 (map parse-kitty-csi '("u" ":u" ";5u" "116;:u" "116;;u"))
                 '(#f #f #f #f #f))
    (check-equal "Ctrl+O and Ctrl+T with unknown vcs and active selection never crash"
                 (let ((ts (tui-state-new (load-config '()) 80 24 #f)))
                   (ts-sel-anchor-set! ts (sel-pt 5 0 #f))
                   (ts-sel-focus-set! ts (sel-pt 10 4 #f))
                   (tui-handle-key! ts 'ctrl-t)
                   (tui-handle-key! ts 'ctrl-o)
                   (list (ts-sel-anchor ts) (eq? (ts-vcs ts) 'unknown)))
                 '(#f #t))
    (check-equal "dynamic heap grows cleanly past 4 MiB startup reservation"
                 (string-length (make-string (* 6 1024 1024) #\a))
                 (* 6 1024 1024))

    ;; 18d-bis. Prompt/dock separators (hairline ─ & dotted ┄), debug view telemetry, and C visible-width parity
    (check-equal "OSC-8 links open http(s) and file URLs only"
                 (map (lambda (u) (str-prefix? "\x1b]8;;" (osc8-link u "x")))
                      '("file:///home/u/a.html" "https://example.com" "javascript:alert(1)"
                        "file:///a\x1b]8;;b" "ftp://example.com/a"))
                 '(#t #t #f #f #f))
    (check-equal "C visible-width handles ASCII, CSI, OSC-8, APC, CJK, and Braille"
                 (list (visible-width "hello")
                       (visible-width "\x1b[38;2;114;133;254mhello\x1b[0m")
                       (visible-width (osc8-link "https://example.com" "docs"))
                       (visible-width (string-append CC-SKIP "abc"))
                       (visible-width "漢字a")
                       (visible-width "⬩▪×◦─┄"))
                 '(5 5 4 3 5 6))
    (let ((ts (tui-state-new (load-config '()) 80 24 #f)))
      (set! *panel-style* 'hairline)
      (receive (dock-h _ _) (tui-render-dock ts 40 24 (now-ms))
        (check-equal "hairline prompt dock leads with ─ separator"
                     (strip-terminal-sequences (car dock-h)) (str-repeat "─" 40)))
      (set! *panel-style* 'dotted)
      (receive (dock-d _ _) (tui-render-dock ts 40 24 (now-ms))
        (check-equal "dotted prompt dock leads with ┄ separator"
                     (strip-terminal-sequences (car dock-d)) (str-repeat "┄" 40)))
      (set! *panel-style* 'frameless)
      ;; Debug view: persisted tok/s, TTFT, exact ms tool timings, timestamps, footer stats
      (let ((cmd-it (make-tool-item "toolu_0123456789ab" "bash" "echo fast" 30 'success "fast" #f (now-ms))))
        (vector-set! cmd-it 9 42)
        (vector-set! cmd-it 10 0)
        (set! *debug-view?* #f)
        (check-equal "sub-1s ok command has no note when debug view is off"
                     (tool-row-note cmd-it #f (now-ms)) "")
        (tui-handle-slash! ts "/debug")
        (check-equal "/debug toggles debug view on and persists"
                     (list *debug-view?* (begin (load-config '()) *debug-view?*)) '(#t #t))
        (let ((note (strip-terminal-sequences (tool-row-note cmd-it #f (now-ms)))))
          (check-true "debug view tool note shows HH:MM:SS.mmm, exact ms, exit 0, and call id"
                      (and (str-contains? note "42ms")
                           (str-contains? note "exit 0")
                           (str-contains? note "toolu_01234…")
                           (str-contains? note ":"))))
        ;; Run stats persisted after run finishes
        (tui-run-begin! ts)
        (tui-run-delta! ts "hello world")
        (tui-run-call-end! ts #(1000 500 200 #f))
        (vector-set! (ts-run ts) 3 2000) ;; 2000ms streaming -> 100.0 tok/s
        (tui-run-end! ts #f)
        (let* ((rows (map strip-terminal-sequences (vector->list (tui-build-transcript-lines ts 120))))
               (footer (strip-terminal-sequences (tui-render-footer ts 120))))
          (check-true "debug view keeps tok/s, ttft, cache %, and call count after run ends"
                      (and (any (lambda (r) (and (str-contains? r "100.0 tok/s")
                                                 (str-contains? r "ttft ")
                                                 (str-contains? r "50% cached")
                                                 (str-contains? r "1 call")))
                                rows) #t))
          (check-true "debug view footer shows last tok/s, viewport size, and frame ms"
                      (and (str-contains? footer "100.0 tok/s")
                           (str-contains? footer "80×24"))))
        ;; Restore debug view off
        (tui-handle-slash! ts "/debug")
        (check-equal "/debug toggles back off" *debug-view?* #f)))

    ;; 18d-ter. Background job wakes: COLLAR_WAKE=1, -a, -m <note>
    (let* ((cfg (load-config '()))
           (_ (apply-config-sexp! cfg
                '(collar-config-v1
                   (default-provider . "remote")
                   (default-model . "m")
                   (providers . (("remote" . (("baseUrl" . "https://api.example.com/v1")
                                              ("api" . "openai-chat")
                                              ("apiKey" . "sk-ant-own-wake-key-99999999")
                                              ("models" . ("m")))))))))
           (ts (tui-state-new cfg 80 24 #f))
           (ss (tui-ensure-session! ts))
           (sdir (ss-dir ss)))
      (set-environment-variable! "COLLAR_SESSION" sdir)
      (unset-environment-variable! "COLLAR_WAKE")
      ;; Start a wake job with -m note printing a secret & normal line
      (let* ((out (with-output-to-string
                    (lambda ()
                      (bg-main (list "-m" "check deploy"
                                     "printf 'ready\\nAWS=AKIA9X8W7V6U5T4S3R2Q\\n'")))))
             (wid (string->number (str-trim out)))
             (plain-out (with-output-to-string (lambda () (bg-main (list "echo quiet-bg")))))
             (pid2 (string->number (str-trim plain-out))))
        (unset-environment-variable! "COLLAR_SESSION")
        (check-true "collar bg -m starts a wake job" (and wid #t))
        (when (and wid pid2)
          (wait-main (list "-t" "5" (number->string wid) (number->string pid2)))
          (let ((wj (job-read wid))
                (pj (job-read pid2)))
            (check-equal "wake job carries its -m note" (job-wake wj) "check deploy")
            (check-equal "bg job without COLLAR_WAKE, -a or -m has wake = #f" (job-wake pj) #f)
            (let ((msg (tui-build-job-wake-message ts ss wj)))
              (check-true "wake message includes job id, exit 0, note, log path, and output"
                          (and (str-contains? msg (string-append "[job #" (number->string wid) " exit 0"))
                               (str-contains? msg "note: check deploy")
                               (str-contains? msg "ready")
                               (str-contains? msg "/log")))
              (check-true "wake message fails closed and redacts secrets on remote URLs"
                          (and (not (str-contains? msg "AKIA9X8W7V6U5T4S3R2Q"))
                               (str-contains? msg "[redacted: AWS access key]"))))
            ;; Simulate busy session: tui-jobs-tick! stages wake job in ts-wake-queue (never followup-queue),
            ;; and --after jobs in ts-wake-after-queue, while ignoring plain jobs.
            (set-environment-variable! "COLLAR_SESSION" sdir)
            (let* ((after-out (with-output-to-string
                                (lambda () (bg-main (list "-a" "-m" "after run" "echo wake-after")))))
                   (aid (string->number (str-trim after-out))))
              (unset-environment-variable! "COLLAR_SESSION")
              (when aid
                (wait-main (list "-t" "5" (number->string aid)))
                (check-equal "after job sets wake-after? = #t" (job-wake-after? (job-read aid)) #t))
              (check-equal "-m job sets wake-after? = #f" (job-wake-after? wj) #f)
              (ts-phase-set! ts 'streaming)
              (ts-jobs-set! ts (cons 0 3))
              (tui-jobs-tick! ts (+ (now-ms) 2000))
              (check-equal "busy session does not push wake jobs into followup-queue"
                           (length (ts-followup-queue ts)) 0)
              (check-equal "busy session holds wake job in wake-queue"
                           (length (ts-wake-queue ts)) 1)
              (check-true "wake-queue entry contains note: check deploy"
                          (str-contains? (car (ts-wake-queue ts)) "note: check deploy"))
              (check-equal "busy session holds -a wake job in wake-after-queue"
                           (length (ts-wake-after-queue ts)) (if aid 1 0))
              (when aid
                (check-true "wake-after-queue entry contains note: after run"
                            (str-contains? (car (ts-wake-after-queue ts)) "note: after run")))
              ;; Tool batch completion attaches wake-queue directly into tool result and leaves wake-after-queue intact
              (ss-budget-set! ss 0.01)
              (ss-total-cost-set! ss 0.05)
              (ts-phase-set! ts 'tool)
              (tui-finish-tool-batch! ts (list (cons "call_w1" "cmd-ok\n[exit 0]")) #f #f)
              (check-equal "tui-finish-tool-batch! drains wake-queue" (length (ts-wake-queue ts)) 0)
              (check-equal "tui-finish-tool-batch! preserves wake-after-queue until run ends"
                           (length (ts-wake-after-queue ts)) (if aid 1 0))
              (let* ((items (ss-items-vec ss))
                     (last-it (and (> (vector-length items) 0) (vector-ref items (- (vector-length items) 1))))
                     (content (and last-it (json-alist-ref last-it "content" ""))))
                (receive (len err? end) (tool-result-status content)
                  (check-equal "the command ends before the job note"
                               (list (substring content 0 len) err? end) '("cmd-ok" #f 0)))
                (check-true "tool result carries wake report directly before meter"
                            (and (string? content)
                                 (str-contains? content "note: check deploy")
                                 (str-contains? content "[harness] turn "))))
              (ts-wake-after-queue-set! ts '()))
            ;; Simulate idle session with over-budget guard: appends dimmed generated user msg & enforces budget
            (ts-phase-set! ts 'idle)
            (ss-budget-set! ss 0.01)
            (ss-total-cost-set! ss 0.05)
            (set-environment-variable! "COLLAR_SESSION" sdir)
            (set-environment-variable! "COLLAR_WAKE" "1")
            (let* ((out3 (with-output-to-string (lambda () (bg-main (list "echo wake-idle")))))
                   (w3 (string->number (str-trim out3))))
              (unset-environment-variable! "COLLAR_SESSION")
              (unset-environment-variable! "COLLAR_WAKE")
              (when w3
                (wait-main (list "-t" "5" (number->string w3)))
                (check-equal "COLLAR_WAKE=1 gives a plain bg job a wake" (job-wake (job-read w3)) "")
                (ts-jobs-set! ts (cons 0 1))
                (tui-jobs-tick! ts (+ (now-ms) 4000))
                (check-true "idle wake appends dimmed generated user item and respects --budget"
                            (and (any (lambda (it) (and (eq? (vector-ref it 0) 'user)
                                                        (eq? (vector-ref it 2) #t)
                                                        (str-contains? (vector-ref it 1) "wake-idle")))
                                      (ts-items ts))
                                 (any (lambda (it) (and (eq? (vector-ref it 0) 'notice)
                                                        (str-contains? (vector-ref it 1) "Session budget reached")))
                                      (ts-items ts))
                                 #t))))))))

    ;; 18d-ter-bis. Egress gate: R and S also keep the choice as the egressGate mode
    (let* ((cfg (load-config '()))
           (_ (apply-config-sexp! cfg
                '(collar-config-v1
                   (default-provider . "remote")
                   (default-model . "m")
                   (providers . (("remote" . (("baseUrl" . "https://api.example.com/v1")
                                              ("api" . "openai-chat")
                                              ("apiKey" . "sk-test-gate-key-00000000")
                                              ("models" . ("m")))))))))
           (ts (tui-state-new cfg 80 24 #f))
           (ss (tui-ensure-session! ts))
           (hold! (lambda (key)
                    (cfg-egress-gate-set! cfg "ask")
                    (ts-phase-set! ts 'tool)
                    (tui-egress-check-and-continue! ts (list (cons "call_g" (string-append "AWS=" key "\n"))) #f #f)))
           (sent (lambda ()
                   (let ((items (ss-items-vec ss)))
                     (json-alist-ref (vector-ref items (- (vector-length items) 1)) "content" "")))))
      ;; Over budget: the next turn stops before it calls the API.
      (ss-budget-set! ss 0.01)
      (ss-total-cost-set! ss 0.05)
      (hold! "AKIA1B2C3D4E5F6G7H8J")
      (check-true "the egress gate holds the result and offers always redact and always send"
                  (let ((shown (if (ts-egress-gate ts) (map strip-terminal-sequences (egress-gate-render ts 80)) '())))
                    (and (any (lambda (l) (str-contains? l "[R] always redact")) shown)
                         (any (lambda (l) (str-contains? l "[S] always send")) shown)
                         #t)))
      (tui-handle-egress-gate-key! ts "R")
      (check-equal "R sets and saves egressGate redact"
                   (list (cfg-egress-gate cfg) (cfg-egress-gate (load-config '()))) '("redact" "redact"))
      (check-true "R sends the result redacted"
                  (and (not (ts-egress-gate ts)) (str-contains? (sent) "[redacted: AWS access key]")))
      (hold! "AKIA9J8H7G6F5E4D3C2B")
      (tui-handle-egress-gate-key! ts "S")
      (check-equal "S sets and saves egressGate off"
                   (list (cfg-egress-gate cfg) (cfg-egress-gate (load-config '()))) '("off" "off"))
      (check-true "S sends the result as it is"
                  (and (not (ts-egress-gate ts)) (str-contains? (sent) "AKIA9J8H7G6F5E4D3C2B")))
      (save-user-setting! "egressGate" "ask"))

    ;; 18d-quater. /new alias and double-Esc opens /tree
    (let* ((ts (tui-state-new (load-config '()) 80 24 #f)))
      (tui-append-item! ts (vector 'notice "hi" #f))
      ;; /new clears session identically to /clear
      (tui-handle-slash! ts "/new")
      (check-equal "/new clears transcript items like /clear" (ts-items ts) '())
      ;; Double-Esc with text in prompt or empty session does not quit and does not open /tree
      (editor-insert! (ts-editor ts) "draft")
      (tui-handle-key! ts 'esc)
      (tui-handle-key! ts 'esc)
      (check-equal "double-Esc does not quit or open tree while prompt has text"
                   (list (ts-quit? ts) (and (ts-tree-panel ts) #t)) '(#f #f))
      (ed-text-set! (ts-editor ts) "")
      (ed-cursor-set! (ts-editor ts) 0)
      (tui-handle-key! ts 'esc)
      (tui-handle-key! ts 'esc)
      (check-equal "double-Esc on empty session does not quit or open empty tree"
                   (list (ts-quit? ts) (and (ts-tree-panel ts) #t)) '(#f #f))
      ;; Ctrl+C twice still quits on empty prompt
      (tui-handle-key! ts 'ctrl-c)
      (check-equal "first Ctrl+C arms quit" (ts-quit? ts) #f)
      (tui-handle-key! ts 'ctrl-c)
      (check-equal "second Ctrl+C quits" (ts-quit? ts) #t))

    ;; Another API gets the commands and what they printed, in its own form
    (let* ((call (lambda (id cmd) (let ((a `(("command" . ,cmd)))) (vector id "bash" a (json->string a)))))
           (said (lambda (proto a b)
                   (let ((msg (assistant-items proto "Looking." '() (list (call a "ls") (call b "pwd")))))
                     (list->vector
                      (append (list (user-item proto "go" '())) msg
                              (tool-result-items proto `((,a . "x\n[exit 1]") (,b . "/tmp\n[timed out after 2s; exit 1]"))
                                                 "\n[harness] turn 1" (car msg))
                              (assistant-items proto "Done." '() '()))))))
           (protos '(gemini anthropic openai-responses codex grok openai-chat)))
      (for-each
       (lambda (from)
         (for-each
          (lambda (to)
            (let ((images '(("image/png" . "aQ=="))))
              (check-equal (format "~A to ~A keeps images without text" from to)
                           (transcript-convert to (vector (user-item from "" images)))
                           (vector (user-item to "" images))))
            (check-equal (format "~A to ~A keeps commands and output" from to)
                         (transcript-convert to (said from "functions.bash:0" "functions.bash:1"))
                         (said to "call_1" "call_2")))
          protos))
       protos)
      (check-equal "thinking stays behind, an open call is answered, and a result without a call goes"
                   (transcript-convert
                    'openai-chat
                    (vector `(("role" . "assistant")
                              ("content" . ,(vector '(("type" . "thinking") ("thinking" . "hm") ("signature" . "s"))
                                                    '(("type" . "tool_use") ("id" . "a") ("name" . "bash") ("input" . (("command" . "ls")))))))
                            `(("role" . "user")
                              ("content" . ,(vector '(("type" . "tool_result") ("tool_use_id" . "gone") ("content" . "?"))
                                                    '(("type" . "text") ("text" . "next")))))))
                   (list->vector
                    (append (assistant-items 'openai-chat "" '() (list (call "call_1" "ls")))
                            (tool-result-items 'openai-chat `(("call_1" . ,interrupted-result)) "")
                            (list (user-item 'openai-chat "next" '()))))))

    (let* ((cfg (load-config '("--provider" "anthropic")))
           (ss (session-create! cfg #t))
           (to! (lambda (p) (cfg-provider-set! cfg p) (session-refresh-endpoint! ss cfg)))
           (last-item (lambda () (last (vector->list (ss-items-vec ss)))))
           (shown (lambda () (filter-map (lambda (it) (and (eq? (vector-ref it 0) 'user) (vector-ref it 1)))
                                         (transcript->display-items (ss-items-vec ss) "bash")))))
      (session-append-user! ss "one")
      (session-append-assistant! ss "yes" "" '())
      (to! "openrouter")
      (session-append-user! ss "two")
      (check-true "the prompt after a conversion tells the model" (str-contains? (json->string (last-item)) converted-text))
      (session-append-assistant! ss "" "" (list (vector "c" "bash" '(("command" . "ls")) "{\"command\":\"ls\"}")))
      (session-append-tool-results! ss '(("c" . "x\n[exit 0]")) #f)
      (to! "anthropic")
      (check-equal "in the middle of a run a message of its own does" (last-item) (user-item 'anthropic converted-text '()))
      (session-append-user! ss "three")
      (check-equal "it is said once" (json-alist-ref (last-item) "content") "three")
      (check-equal "and the operator does not see it as a prompt" (shown) '("one" "two" "three")))

    (let* ((cfg (load-config '("--provider" "anthropic" "--model" "first")))
           (ss (session-create! cfg #f))
           (body (make-string 2400 #\a))
           (name (string-append "output-" (sha256-hex body))))
      (session-append-user! ss "read")
      (for-each
       (lambda (id text)
         (session-append-assistant! ss "" "" (list (vector id "bash" '(("command" . "ls")) "{\"command\":\"ls\"}")))
         (session-append-tool-results! ss (list (cons id (string-append text "\n[exit 0]"))) #f))
       '("a" "b") (list body (make-string 34000 #\b)))
      (let* ((old (ss-tree-head ss))
             (moved (make-pathname *test-tmp* "moved session")))
        (cfg-model-set! cfg "second")
        (session-refresh-endpoint! ss cfg)
        (rename-file (ss-dir ss) moved)
        (let* ((loaded (session-load! cfg moved #f))
               (head (ss-tree-head loaded))
               (copy (session-fork-from-dir! cfg moved #f))
               (branch (session-fork-at-node! cfg loaded head #f)))
          (define (retrieve session)
            (let* ((result (vector-ref (ss-items-vec session) 2))
                   (text (json-alist-ref (vector-ref (json-alist-ref result "content") 0) "content"))
                   (cmd (substring text (+ (str-index-of text "read with: ") 11) (str-index-of text "]")))
                   (path (make-pathname (ss-dir session) name)))
              (check-equal "saved output is private" (bitwise-and (file-permissions path) #o777) #o600)
              (for-each
               (lambda (shell)
                 (let ((sj (shell-job-start! "read" shell cmd 5 (session-child-env session cfg))))
                   (let wait () (unless (shell-job-pump! sj) (sleep-ms 5) (wait)))
                   (check-true (string-append shell " reads the exact saved bytes")
                               (and (equal? (sj-exit-code sj) 0) (equal? (shell-job-output-string sj) body)))))
               (filter find-in-path '("bash" "nu" "pwsh")))))
          (check-true "checkout before handoff restores inline output"
                      (and (session-tree-checkout! loaded old) (str-contains? (json->string (ss-items-vec loaded)) body)))
          (check-true "checkout after handoff" (session-tree-checkout! loaded head))
          (retrieve loaded)
          (delete-directory moved #t)
          (retrieve copy)
          (retrieve branch))))

    ;; What a model thought goes back to it, and to the next model, in the form it came in
    (for-each
     (lambda (api thinking events expected)
       (let* ((cfg (load-config '()))
              (_ (apply-config-sexp! cfg
                   `(collar-config-v1
                      (default-provider . "local")
                      (default-model . "m")
                      (providers . (("local" . (("baseUrl" . "http://127.0.0.1:9/v1")
                                                ("api" . ,api)
                                                ("apiKey" . "sk-test")
                                                ("models" . ("m" "m2")))))))))
              (ss (session-create! cfg #f))
              (ps (make-prov-stream (ss-proto ss) -1 -1 #f #f -1 '() "" '() '() '() '() 200 #f 0 0 0 #f #f #f)))
         (for-each (lambda (e) (ps-process-sse-line! ps (string-append "data: " (json->string e)))) events)
         (let* ((res (prov-stream-result ps))
                (get (lambda (k) (cdr (assoc k res)))))
           (check-equal (string-append api " shows the streamed reasoning once") (get 'thinking) thinking)
           (session-append-assistant! ss (get 'text) (get 'thinking) (get 'tool-calls) (get 'thinking-blocks))
           (check-equal (string-append api " gets its reasoning back")
                        (map json->string (vector->list (ss-items-vec ss))) (map json->string expected))
           (check-equal (string-append api " shows its reasoning again on resume")
                        (map (lambda (it) (vector-ref it 2)) (transcript->display-items (ss-items-vec ss) "sh"))
                        (append (if (string=? thinking "") '() (list thinking)) '("")
                                (if (pair? (get 'tool-calls)) '("sh") '())))
           (cfg-model-set! cfg "m2")
           (cfg-model-named?-set! cfg #t)
           (let* ((loaded (session-load! cfg (ss-dir ss) #f))
                  (kept (ss-items-vec loaded))
                  (refused "HTTP 400: Encrypted content could not be verified"))
             (check-equal (string-append api " reasoning goes to the next model too")
                          (json->string (vector-ref kept 0)) (json->string (car expected)))
             (check-true "a refusal of it is told from other refusals"
                         (and (thinking-refusal? 400 refused) (not (thinking-refusal? 500 refused))
                              (not (thinking-refusal? 400 "HTTP 400: model not found"))))
             (check-true (string-append api " reasoning goes when the provider refuses it")
                         (session-drop-thinking! loaded))
             (let ((sent (read-file-string (ss-transcript-path loaded))))
               (check-true "and only the reasoning"
                           (and (str-contains? sent "Looking.") (not (str-contains? sent "PLAN")))))
             (check-equal "once" (session-drop-thinking! loaded) #f)))))
     '("openai-responses" "openai-responses" "openai-chat" "openai-chat")
     '("" "PLAN" "PLAN" "PLAN")
     '(((("type" . "response.output_item.done") ("output_index" . 0)
         ("item" . (("id" . "rs_1") ("type" . "reasoning") ("summary" . #()) ("encrypted_content" . "PLAN"))))
        (("type" . "response.output_text.delta") ("output_index" . 1) ("delta" . "Looking."))
        (("type" . "response.output_item.done") ("output_index" . 1)
         ("item" . (("id" . "msg_1") ("type" . "message") ("role" . "assistant") ("phase" . "commentary")
                    ("content" . #((("type" . "output_text") ("text" . "Looking.")))))))
        (("type" . "response.output_item.added") ("output_index" . 2)
         ("item" . (("id" . "fc_1") ("type" . "function_call") ("call_id" . "c1") ("name" . "bash") ("arguments" . ""))))
        (("type" . "response.function_call_arguments.delta") ("output_index" . 2) ("delta" . "{}")))
       ((("type" . "response.reasoning_text.delta") ("delta" . "PL"))
        (("type" . "response.reasoning_text.delta") ("delta" . "AN"))
        (("type" . "response.reasoning_text.done") ("text" . "PLAN"))
        (("type" . "response.output_item.done") ("output_index" . 0)
         ("item" . (("id" . "rs_2") ("type" . "reasoning") ("status" . "completed") ("summary" . #())
                    ("content" . #((("type" . "reasoning_text") ("text" . "PLAN")))))))
        (("type" . "response.output_text.delta") ("output_index" . 1) ("delta" . "Looking.")))
       ((("choices" . #((("delta" . (("reasoning_content" . "PL")))))))
        (("choices" . #((("delta" . (("reasoning_content" . "AN")))))))
        (("choices" . #((("delta" . (("content" . "Looking.")))))))
        (("choices" . #((("delta" . (("tool_calls" . #((("index" . 0) ("id" . "c1")
                                                        ("function" . (("name" . "bash") ("arguments" . "{}")))))))))))))
       ((("choices" . #((("delta" . (("reasoning" . "PL")
                                     ("reasoning_details" . #((("type" . "reasoning.text") ("text" . "PL")
                                                               ("signature" . null) ("index" . 0))))))))))
        (("choices" . #((("delta" . (("reasoning" . "AN")
                                     ("reasoning_details" . #((("type" . "reasoning.text") ("text" . "AN")
                                                               ("signature" . "s") ("index" . 0))))))))))
        (("choices" . #((("delta" . (("content" . "Looking.")
                                     ("reasoning_details" . #((("type" . "reasoning.encrypted") ("data" . "PLAN")
                                                               ("index" . 1))))))))))
        (("choices" . #((("delta" . (("tool_calls" . #((("index" . 0) ("id" . "c1")
                                                        ("function" . (("name" . "bash") ("arguments" . "{}"))))))))))))))
     '(((("type" . "reasoning") ("summary" . #()) ("encrypted_content" . "PLAN"))
        (("type" . "message") ("role" . "assistant") ("phase" . "commentary")
         ("content" . #((("type" . "output_text") ("text" . "Looking.")))))
        (("type" . "function_call") ("call_id" . "c1") ("name" . "bash") ("arguments" . "{}")))
       ((("type" . "reasoning") ("status" . "completed") ("summary" . #())
         ("content" . #((("type" . "reasoning_text") ("text" . "PLAN")))))
        (("type" . "message") ("role" . "assistant") ("content" . #((("type" . "output_text") ("text" . "Looking."))))))
       ((("role" . "assistant") ("content" . "Looking.") ("reasoning_content" . "PLAN")
         ("tool_calls" . #((("id" . "c1") ("type" . "function")
                            ("function" . (("name" . "bash") ("arguments" . "{}"))))))))
       ((("role" . "assistant") ("content" . "Looking.")
         ("reasoning_details" . #((("type" . "reasoning.text") ("text" . "PLAN") ("index" . 0) ("signature" . "s"))
                                  (("type" . "reasoning.encrypted") ("data" . "PLAN") ("index" . 1))))
         ("tool_calls" . #((("id" . "c1") ("type" . "function")
                            ("function" . (("name" . "bash") ("arguments" . "{}"))))))))))

    (let* ((cfg (load-config '("--provider" "anthropic" "--model" "source")))
           (url "http://127.0.0.1:9/v1")
           (ss (begin (cfg-base-url-set! cfg url) (session-create! cfg #f))))
      (define (usage session)
        (list (ss-context-tokens session) (ss-total-in session) (ss-total-cached session)
              (ss-total-out session) (ss-total-cost session)))
      (ss-name-set! ss "review")
      (ss-named?-set! ss #t)
      (ss-turn-count-set! ss 4)
      (ss-context-tokens-set! ss 1300)
      (ss-total-in-set! ss 3200)
      (ss-total-cached-set! ss 1100)
      (ss-total-out-set! ss 300)
      (ss-total-cost-set! ss 0.25)
      (session-append-user! ss "one")
      (let* ((copy (session-fork-from-dir! (load-config '()) (ss-dir ss) #f))
             (branch (session-fork-at-node! (load-config '()) copy (ss-tree-head copy) #f)))
        (check-equal "a whole-session fork carries the usage totals" (usage copy) (usage ss))
        (check-equal "a fork at a node starts new usage totals" (usage branch) '(0 0 0 0 0.0))
        (for-each
         (lambda (child parent)
           (let ((saved (session-load! (load-config '()) (ss-dir child) #f)))
             (check-equal "a fork saves its own totals" (usage saved) (usage child))
             (check-equal "a fork keeps the name, turn and endpoint, and names its immediate parent"
                          (list (ss-name saved) (ss-named? saved) (ss-turn-count saved) (ss-provider saved)
                                (ss-model saved) (ss-base-url saved) (ss-forked-from saved))
                          (list "review" #t 4 "anthropic" "source" url (session-id parent)))))
         (list copy branch) (list ss copy))))

    (let* ((cfg (load-config '("--provider" "anthropic")))
           (ss (session-create! cfg #f)))
      (session-append-user! ss "first")
      (session-append-user! ss "second")
      (check-true "a fork at an unchanged head does not report a move"
                  (not (ss-moved? (session-fork-at-node! cfg ss 2 #f))))
      (let* ((root (session-fork-at-node! cfg ss 0 #f))
             (saved (session-load! cfg (ss-dir root) #f)))
        (check-true "a fork before the first prompt keeps the move at the empty root"
                    (and (ss-moved? root) (ss-moved? saved) (null? (ss-tree-nodes saved))))
        (session-append-user! saved "replacement")
        (check-true "the first prompt after reopening the fork reports unchanged files"
                    (str-contains? (json->string (ss-items-vec saved)) moved-text)))
      (session-tree-checkout! ss 1)
      (check-true "a fork at the current head keeps a pending move"
                  (ss-moved? (session-fork-at-node! cfg ss 1 #f))))

    ;; 18d-sexies. /tree (Esc Esc) sidecar DAG branching/forking & cross-directory /resume
    (let* ((cfg (load-config '()))
           (_ (apply-config-sexp! cfg
                '(collar-config-v1
                   (default-provider . "local")
                   (default-model . "m")
                   (providers . (("local" . (("baseUrl" . "http://127.0.0.1:9/v1")
                                             ("api" . "anthropic")
                                             ("apiKey" . "sk-test")
                                             ("models" . ("m")))))))))
           (ts (tui-state-new cfg 100 30 #f))
           (ss (tui-ensure-session! ts))
           (orig-dir (ss-dir ss)))
      ;; Build a realistic multi-turn session: user1 -> tool1 -> asst1 -> user2 -> asst2
      (session-append-user! ss "does iv support farbfeld?")
      (session-append-assistant! ss "" "" (list (vector "call_1" "bash" '(("command" . "ls -a")) "{\"command\":\"ls -a\"}")))
      (session-append-tool-results! ss '(("call_1" . "farbfeld.zig\n[exit 0]")) #f)
      (session-append-assistant! ss "Yep, iv supports farbfeld." "" '())
      (session-append-user! ss "add a test")
      (session-append-assistant! ss "Added test_farbfeld.zig." "" '())
      (check-equal "tree tracks 5 legal nodes (user, paired tool, asst, user, asst)"
                   (map tn-kind (ss-tree-nodes ss)) '(user tool assistant user assistant))
      (check-true "tree.jsonl exists on disk alongside flat transcript.json"
                  (and (file-exists? (session-tree-path ss))
                       (file-exists? (ss-transcript-path ss))))
      (let* ((log (read-file-string (session-tree-path ss)))
             (copy-session
              (lambda (name tree-file content)
                (let ((d (make-pathname (sessions-root) name)))
                  (mkdir-p-mode! d #o700)
                  (for-each (lambda (f)
                              (write-file-atomic! (make-pathname d f)
                                                  (read-file-string (make-pathname orig-dir f)) #o600))
                            '("transcript.json" "meta.json"))
                  (write-file-atomic! (make-pathname d tree-file) content #o600)
                  d))))
        (check-equal "tree.jsonl holds one line per node"
                     (length (filter (lambda (l) (> (string-length l) 0)) (str-split-lines log))) 5)
        (let* ((d (copy-session "torn-tree" "tree.jsonl" (string-append log "{\"id\":6,\"par")))
               (s2 (session-load! cfg d #f)))
          (check-equal "a torn last line in tree.jsonl is dropped"
                       (map tn-kind (ss-tree-nodes s2)) '(user tool assistant user assistant))
          (check-equal "and the file is written whole again"
                       (read-file-string (make-pathname d "tree.jsonl")) log))
        (let* ((doc (json->string `(("version" . 1) ("head" . 5) ("next_id" . 6)
                                    ("nodes" . ,(list->vector (map json-parse (filter (lambda (l) (str-prefix? "{" l)) (str-split-lines log))))))))
               (d (copy-session "old-tree" "tree.json" doc))
               (s3 (session-load! cfg d #f)))
          (check-equal "an old tree.json loads" (map tn-kind (ss-tree-nodes s3)) '(user tool assistant user assistant))
          (check-true "and is replaced by tree.jsonl"
                      (and (file-exists? (make-pathname d "tree.jsonl"))
                           (not (file-exists? (make-pathname d "tree.json")))))))
      ;; Double-Esc on empty idle prompt opens /tree on the active head (node 5)
      (tui-handle-key! ts 'esc)
      (check-true "first Esc flashes esc again for tree"
                  (and (ts-flash-msg ts) (str-contains? (vector-ref (car (ts-flash-msg ts)) 1) "tree")))
      (tui-handle-key! ts 'esc)
      (check-true "second Esc opens /tree panel" (and (ts-tree-panel ts) #t))
      (check-equal "/tree starts focused on current head"
                   (tn-id (vector-ref (list-ref (trp-shown (ts-tree-panel ts)) (trp-index (ts-tree-panel ts))) 0)) 5)
      ;; Move up 1 to user2 ("add a test") and press Enter -> rewinds to asst1 (node 3) and pre-fills editor!
      (tui-handle-key! ts 'up)
      (tui-handle-key! ts 'enter)
      (check-equal "Enter on user node rewinds tree head to parent (asst1)" (ss-tree-head ss) 3)
      (check-true "the move is one head line at the end of tree.jsonl"
                  (str-suffix? "{\"head\":3,\"moved\":true}\n" (read-file-string (session-tree-path ss))))
      (check-equal "Enter on user node restores prompt into editor" (ed-text (ts-editor ts)) "add a test")
      (check-equal "flat transcript.json matches rewound branch (4 anthropic items: u1, a_tu, u_tr, a1)"
                   (vector-length (ss-items-vec ss)) 4)
      ;; Create a sibling branch from asst1
      (ed-text-set! (ts-editor ts) "")
      (ed-cursor-set! (ts-editor ts) 0)
      (session-append-user! ss "actually check benchmarks")
      (session-append-assistant! ss "Benchmarks look fast." "" '())
      (check-equal "new branch keeps original branch intact (7 total nodes)" (length (ss-tree-nodes ss)) 7)
      (let ((again (session-load! cfg (ss-dir ss) #f)))
        (check-equal "tree.jsonl replays to the same tree"
                     (list (map tn-id (ss-tree-nodes again)) (ss-tree-head again) (ss-moved? again))
                     (list (map tn-id (ss-tree-nodes ss)) (ss-tree-head ss) (ss-moved? ss))))
      ;; Reopen /tree via rapid legacy \x1b\x1b in one chunk
      (ts-in-buf-set! ts "\x1b\x1b")
      (tui-drain-input! ts)
      ;; First esc armed, second esc in buffer is pending 25ms -> tick settles it
      (when (ts-esc-pending-ms ts)
        (ts-esc-pending-ms-set! ts (- (now-ms) 1))
        (tui-tick-async! ts))
      (check-true "legacy \\x1b\\x1b opens /tree panel" (and (ts-tree-panel ts) #t))
      (let ((rendered (map strip-terminal-sequences (trp-render (ts-tree-panel ts) 100 30))))
        (check-true "/tree renders fork connectors, current head, and sibling branch tag"
                    (and (any (lambda (r) (str-contains? r "├─")) rendered)
                         (any (lambda (r) (str-contains? r "└─")) rendered)
                         (any (lambda (r) (str-contains? r "current")) rendered)
                         (any (lambda (r) (str-contains? r "branch")) rendered)
                         #t))
        (check-true "/tree marks a command with $, as the transcript does"
                    (and (any (lambda (r) (str-contains? r "$ ")) rendered)
                         (not (any (lambda (r) (or (str-contains? r "▪") (str-contains? r "×"))) rendered)))))
      ;; Tab cycles All -> Prompts -> Branches -> All
      (tui-handle-key! ts 'tab)
      (check-equal "Tab switches /tree filter to Prompts" (trp-filter (ts-tree-panel ts)) 'prompts)
      (tui-handle-key! ts 'tab)
      (check-equal "second Tab switches /tree filter to Branches" (trp-filter (ts-tree-panel ts)) 'branches)
      (tui-handle-key! ts 'tab)
      (check-equal "third Tab returns /tree filter to All" (trp-filter (ts-tree-panel ts)) 'all)
      ;; Left/Right jumps between branch tips (node 7 -> node 5 -> node 7)
      (tui-handle-key! ts 'left)
      (check-equal "Left jumps to sibling branch tip (node 5)"
                   (tn-id (vector-ref (list-ref (trp-shown (ts-tree-panel ts)) (trp-index (ts-tree-panel ts))) 0)) 5)
      ;; Enter switches back to original branch tip (node 5)
      (tui-handle-key! ts 'enter)
      (check-equal "switching back restores original branch head 5" (ss-tree-head ss) 5)
      (check-true "restored transcript contains original branch text"
                  (str-contains? (json->string (ss-items-vec ss)) "Added test_farbfeld.zig."))
      ;; Freehand manual edit to transcript.json appends snapshot node & can be rewound past!
      (write-file-atomic! (ss-transcript-path ss) "[{\"role\":\"user\",\"content\":\"compacted summary\"}]" #o600)
      (check-equal "Freehand edit adopted into session and tree" (session-check-transcript-edit! ss) 'adopted)
      (check-equal "Freehand edit recorded as snapshot node in tree" (tn-kind (last (ss-tree-nodes ss))) 'edit)
      (check-true "rewinding past Freehand edit restores pre-edit transcript"
                  (and (session-tree-checkout! ss 5)
                       (str-contains? (json->string (ss-items-vec ss)) "Added test_farbfeld.zig.")))
      (check-true "moving in /tree marks the session moved and the context size unknown"
                  (and (ss-moved? ss) (= (ss-context-tokens ss) 0)))
      ;; Ctrl+F in /tree forks from selected tool node (node 2) into a brand-new standalone session!
      (tui-handle-slash! ts "/tree")
      (tui-handle-key! ts "ls -a")
      (check-equal "fuzzy search finds tool node"
                   (tn-id (vector-ref (car (trp-shown (ts-tree-panel ts))) 0)) 2)
      (tui-handle-key! ts 'ctrl-f)
      (let ((forked (ts-session ts)))
        (check-true "Ctrl+F creates a brand-new standalone session ID"
                    (not (string=? (ss-dir forked) orig-dir)))
        (check-equal "forked session records forkedFrom original session ID"
                     (ss-forked-from forked) (pathname-strip-directory orig-dir))
        (check-equal "forked transcript ends cleanly after paired tool call (3 items: u1, a_tu, u_tr)"
                     (vector-length (ss-items-vec forked)) 3)
        ;; Original session on disk stayed untouched at head 5
        (let ((reloaded-orig (session-load! cfg orig-dir #t)))
          (check-equal "original session remains untouched at head 5" (ss-tree-head reloaded-orig) 5))
        (check-true "a fork from an earlier turn starts moved" (ss-moved? forked))
        (session-append-user! forked "next")
        (let ((items (ss-items-vec forked)))
          (check-true "the prompt after a move tells the model the files did not move"
                      (str-contains? (json->string (vector-ref items (- (vector-length items) 1)))
                                     "Files on disk were not changed"))
          (check-true "the model is told once" (not (ss-moved? forked)))
          (check-equal "the tree keeps the prompt as typed" (tn-text (last (ss-tree-nodes forked))) "next")
          (check-equal "the screen shows the prompt as typed"
                       (vector-ref (last (filter (lambda (it) (eq? (vector-ref it 0) 'user))
                                                 (transcript->display-items items "bash")))
                                   1)
                       "next")))
      ;; Old session without tree.json synthesizes linear tree across wire families
      (for-each
       (lambda (proto items expected-kinds)
         (receive (snodes shead _snext) (tree-synthesize-from-items proto items)
           (check-equal (format "tree synthesis for ~A" proto) (map tn-kind snodes) expected-kinds)
           (check-equal (format "synthesized tree reconstructs ~A losslessly" proto)
                        (tree-reconstruct-items snodes shead) items)))
       '(anthropic openai-chat openai-responses)
       (list
        (vector `(("role" . "user") ("content" . "hi"))
                `(("role" . "assistant") ("content" . ,(vector `(("type" . "tool_use") ("id" . "1") ("name" . "bash") ("input" . (("command" . "pwd")))))))
                `(("role" . "user") ("content" . ,(vector `(("type" . "tool_result") ("tool_use_id" . "1") ("content" . "/tmp\n[exit 0]")))))
                `(("role" . "assistant") ("content" . ,(vector `(("type" . "text") ("text" . "done"))))))
        (vector `(("role" . "user") ("content" . "hi"))
                `(("role" . "assistant") ("content" . null)
                  ("tool_calls" . ,(vector `(("id" . "c1") ("type" . "function") ("function" . (("name" . "bash") ("arguments" . "{\"command\":\"pwd\"}")))))))
                `(("role" . "tool") ("tool_call_id" . "c1") ("content" . "/tmp\n[exit 0]"))
                `(("role" . "assistant") ("content" . "done")))
        (vector `(("type" . "message") ("role" . "user") ("content" . ,(vector `(("type" . "input_text") ("text" . "hi")))))
                `(("type" . "reasoning") ("summary" . #()) ("encrypted_content" . "x"))
                `(("type" . "function_call") ("call_id" . "r1") ("name" . "bash") ("arguments" . "{\"command\":\"pwd\"}"))
                `(("type" . "function_call_output") ("call_id" . "r1") ("output" . "/tmp\n[exit 0]"))
                `(("type" . "reasoning") ("summary" . #()) ("encrypted_content" . "y"))
                `(("type" . "message") ("role" . "assistant") ("content" . ,(vector `(("type" . "output_text") ("text" . "done")))))))
       '((user tool assistant) (user tool assistant) (user tool assistant)))

      ;; Cross-directory /resume: Here vs All tabs, path search, and directory prompt (fork vs chdir)
      (let* ((orig-cwd (current-directory))
             (other-dir (make-pathname tmp "other-project"))
             (other-sess-dir (make-pathname (sessions-root) "other-proj-sess")))
        (mkdir-p-mode! other-dir #o700)
        (mkdir-p-mode! other-sess-dir #o700)
        (write-file-atomic! (make-pathname other-sess-dir "transcript.json")
                            "{\"items\":[{\"role\":\"user\",\"content\":\"from other repo\"}]}\n" #o600)
        (write-file-atomic! (make-pathname other-sess-dir "meta.json")
                            (string-append
                             (json->string
                              `(("id" . "other-proj-sess") ("name" . "other work") ("named" . #t)
                                ("cwd" . ,other-dir) ("provider" . "local") ("model" . "m")
                                ("proto" . "anthropic") ("created" . 100) ("updated" . ,(+ (now-epoch) 50))
                                ("turns" . 2) ("context" . 0) ("in" . 0) ("cached" . 0) ("out" . 0) ("usd" . 0.0)))
                             "\n")
                            #o600)
        (tui-handle-slash! ts "/resume")
        (check-equal "/resume starts on Here tab and hides other-project session"
                     (list (rp-scope (ts-resume-panel ts))
                           (and (member other-sess-dir (map car (rp-shown (ts-resume-panel ts)))) #t))
                     '(here #f))
        (tui-handle-key! ts 'tab)
        (check-equal "Tab switches /resume to All and includes other-project session"
                     (list (rp-scope (ts-resume-panel ts))
                           (and (member other-sess-dir (map car (rp-shown (ts-resume-panel ts)))) #t))
                     '(all #t))
        ;; Fuzzy search matches by path!
        (tui-handle-key! ts "other-project")
        (check-equal "/resume fuzzy search matches by directory path"
                     (map car (rp-shown (ts-resume-panel ts))) (list other-sess-dir))
        ;; Selecting other-dir session opens cross-dir prompt (defaulting to Session directory = index 0)
        (tui-handle-key! ts 'enter)
        (check-true "selecting cross-dir session opens directory prompt" (and (ts-dir-prompt ts) #t))
        (check-equal "cross-dir prompt defaults to Session directory when it exists"
                     (vector-ref (ts-dir-prompt ts) 3) 0)
        ;; Pick option 1: Current directory (fork)
        (tui-handle-key! ts 'down)
        (tui-handle-key! ts 'enter)
        (check-equal "forking cross-dir session stays in current directory" (current-directory) orig-cwd)
        (check-true "forking cross-dir session creates new session ID with forkedFrom"
                    (and (not (string=? (ss-dir (ts-session ts)) other-sess-dir))
                         (equal? (ss-forked-from (ts-session ts)) "other-proj-sess")))
        (check-equal "original session's meta.json cwd remains untouched"
                     (meta-str (session-read-meta other-sess-dir) "cwd") other-dir)
        ;; Now resume via /resume other-proj-sess and pick option 0: Session directory (chdir)
        (tui-handle-slash! ts "/resume other-proj-sess")
        (check-true "/resume <id> in another dir also opens directory prompt" (and (ts-dir-prompt ts) #t))
        (tui-handle-key! ts 'enter)
        (check-equal "picking Session directory chdirs into the session's directory"
                     (current-directory) other-dir)
        (check-equal "and resumes the original session in-place"
                     (ss-dir (ts-session ts)) other-sess-dir)
        ;; Restore original working directory for subsequent tests!
        (change-directory orig-cwd)
        ;; Missing directory defaults to Current directory (index 1)
        (let ((miss-sess (make-pathname (sessions-root) "missing-dir-sess")))
          (mkdir-p-mode! miss-sess #o700)
          (write-file-atomic! (make-pathname miss-sess "transcript.json") "{\"items\":[]}\n" #o600)
          (write-file-atomic! (make-pathname miss-sess "meta.json")
                              (string-append
                               (json->string
                                `(("id" . "missing-dir-sess") ("name" . "gone") ("named" . #f)
                                  ("cwd" . "/nonexistent/collar-test-path-xyz") ("provider" . "local")
                                  ("model" . "m") ("proto" . "anthropic") ("created" . 100) ("updated" . 100)
                                  ("turns" . 0) ("context" . 0) ("in" . 0) ("cached" . 0) ("out" . 0) ("usd" . 0.0)))
                               "\n")
                              #o600)
          (tui-resume-or-ask-dir! ts miss-sess)
          (check-equal "missing session directory defaults prompt to Current directory (fork)"
                       (list (vector-ref (ts-dir-prompt ts) 2) (vector-ref (ts-dir-prompt ts) 3))
                       '(#f 1))
          (tui-handle-key! ts 'esc))))

    ;; 18e. Landlock: vault-shield blocks ~/.ssh where the kernel has Landlock; elsewhere a leashed command does not run
    (if (sys-landlock-supported?)
      (let* ((fake-home (make-pathname tmp "ll-home"))
             (ssh-dir (make-pathname fake-home ".ssh"))
             (key-file (make-pathname ssh-dir "id_ed25519"))
             (work-dir (make-pathname tmp "ll-work"))
             (old-home (get-environment-variable "HOME")))
        (mkdir-p-mode! ssh-dir #o700)
        (mkdir-p-mode! work-dir #o700)
        (write-file-atomic! key-file "TOP-SECRET-KEY\n" #o600)
        (set-environment-variable! "HOME" fake-home)
        (let* ((spec (vector 1 work-dir session (jobs-dir)))
               (sj (shell-job-start! "ll" "sh"
                                     (string-append "cat '" key-file "' 2>&1 || printf 'BLOCKED_OK'")
                                     5 '() spec)))
          (let w ((n 0)) (unless (or (shell-job-pump! sj) (> n 200)) (sleep-ms 15) (w (+ n 1))))
          (let ((out (shell-job-output-string sj)))
            (check-true "Landlock vault-shield blocks reading ~/.ssh/id_ed25519"
                        (and (str-contains? out "BLOCKED_OK")
                             (not (str-contains? out "TOP-SECRET-KEY"))))))
        (if old-home (set-environment-variable! "HOME" old-home) (unset-environment-variable! "HOME")))
      (let ((sj (shell-job-start! "ll" "sh" "printf RAN" 5 '() (vector 1 tmp session (jobs-dir)))))
        (let w ((n 0)) (unless (or (shell-job-pump! sj) (> n 200)) (sleep-ms 15) (w (+ n 1))))
        (check-true "without Landlock, a leashed command does not run"
                    (not (str-contains? (shell-job-output-string sj) "RAN")))))

    ;; 18f. Truncated state files (0-byte and mid-JSON) degrade cleanly without errors (Issue #2)
    (let* ((empty-f (make-pathname tmp "empty-file.json"))
           (miss-f  (make-pathname tmp "no-such-file.json"))
           (cfg (load-config '()))
           (mk-sess
            (lambda (name meta-s tr-s tree-s)
              (let ((d (make-pathname (sessions-root) name)))
                (mkdir-p-mode! d #o700)
                (when meta-s (write-file-atomic! (make-pathname d "meta.json") meta-s #o600))
                (when tr-s   (write-file-atomic! (make-pathname d "transcript.json") tr-s #o600))
                (when tree-s (write-file-atomic! (make-pathname d "tree.jsonl") tree-s #o600))
                d))))
      (write-file-atomic! empty-f "" #o600)
      (check-equal "read-file-string returns empty string (not #!eof) on 0-byte file"
                   (read-file-string empty-f) "")
      (check-equal "read-file-string returns #f on missing file"
                   (read-file-string miss-f) #f)
      ;; Truncated history.jsonl (0-byte and mid-line without newline)
      (write-file-atomic! (prompt-history-path) "" #o600)
      (let ((ed (editor-new)))
        (editor-history-ensure! ed)
        (check-equal "0-byte history.jsonl loads cleanly as empty" (ed-history ed) '()))
      (write-file-atomic! (prompt-history-path) "\"first prompt\"\n\"broken" #o600)
      (let ((ed (editor-new)))
        (editor-history-push! ed "second prompt" #f)
        (check-equal "mid-line truncated history.jsonl keeps intact entries and appends cleanly"
                     (ed-history ed) '("second prompt" "first prompt")))
      (let ((ed2 (editor-new)))
        (editor-history-ensure! ed2)
        (check-equal "healed history.jsonl reloads both prompts cleanly"
                     (ed-history ed2) '("second prompt" "first prompt")))
      ;; Nonexistent / empty non-session directory still fails closed
      (let ((not-sess (make-pathname tmp "not-a-session")))
        (mkdir-p-mode! not-sess #o700)
        (check-equal "session-load! fails closed on nonexistent directory"
                     (session-load! cfg (make-pathname tmp "no-such-session") #f) #f)
        (check-equal "session-load! fails closed on empty non-session directory"
                     (session-load! cfg not-sess #f) #f))
      (let* ((cfg (load-config '("--provider" "openai-responses")))
             (dir (mk-sess "no-proto" #f #f #f))
             (call '(("type" . "function_call") ("name" . "bash") ("call_id" . "lost") ("arguments" . "{}")))
             (node `(("id" . 1) ("parent" . 0) ("kind" . "tool") ("items" . ,(vector call)))))
        (write-file-atomic! (make-pathname dir "tree.jsonl") (string-append (json->string node) "\n") #o600)
        (let ((ss (session-load! cfg dir #t
                                 (lambda (s)
                                   (check-true "recovery paints before reading credentials" (not (cfg-secrets-loaded? cfg)))
                                   (check-equal "recovery shows the saved call" (vector-ref (ss-items-vec s) 0) call)))))
          (check-equal "unlabelled nodes take the configured protocol" (tn-proto (car (ss-tree-nodes ss))) 'openai-responses)
          (check-equal "the missing result uses the configured protocol"
                       (json-alist-ref (vector-ref (ss-items-vec ss) 1) "output") interrupted-result)))
      ;; 0-byte transcript.json opens cleanly as empty session and heals disk file
      (let* ((d (mk-sess "trunc-tr-zero"
                         "{\"id\":\"trunc-tr-zero\",\"proto\":\"anthropic\",\"provider\":\"local\",\"model\":\"m\"}\n"
                         "" #f))
             (ss (session-load! cfg d #f)))
        (check-true "0-byte transcript.json loads cleanly" (and ss #t))
        (when ss
          (check-equal "0-byte transcript.json starts with empty items" (vector-length (ss-items-vec ss)) 0)
          (check-true "0-byte transcript.json is healed to valid JSON on disk"
                      (json-object? (json-parse-safe (read-file-string (ss-transcript-path ss)))))))
      (let* ((ss (session-create! (load-config '("--provider" "anthropic")) #f))
             (path (ss-transcript-path ss)))
        (session-append-user! ss "saved in the tree")
        (delete-file path)
        (check-equal "a fork recovers a missing transcript from the copied tree"
                     (ss-items-vec (session-fork-from-dir! (load-config '()) (ss-dir ss) #f)) (ss-items-vec ss))
        (check-true "forking leaves the source untouched" (not (file-exists? path)))
        (write-file-atomic! path "" #o600)
        (check-equal "an empty transcript takes precedence over the tree in a fork"
                     (ss-items-vec (session-fork-from-dir! (load-config '()) (ss-dir ss) #f)) #()))
      (let* ((cfg (load-config '("--provider" "anthropic")))
             (ss (session-create! cfg #f))
             (dir (ss-dir ss))
             (old (make-pathname dir "tree.json")))
        (session-append-user! ss "first")
        (session-append-user! ss "other branch")
        (session-tree-checkout! ss 1)
        (let ((nodes (list->vector (map (lambda (n) (cons (cons "items" (tn-items n)) (tree-node-fields n)))
                                        (ss-tree-nodes ss)))))
          (write-file-atomic! old (json->string `(("version" . 1) ("head" . 1) ("nodes" . ,nodes) ("moved" . #t))) #o600))
        (write-file-atomic! (session-tree-path ss) "" #o600)
        (delete-file (ss-transcript-path ss))
        (let ((child (session-fork-from-dir! cfg dir #f)))
          (check-equal "fork recovers the old head beside an empty log" (ss-items-vec child) (ss-items-vec ss))
          (check-equal "fork copies the old branches" (map tn-id (ss-tree-nodes child)) '(1 2)))
        (let ((saved (session-load! cfg dir #f)))
          (check-equal "resume recovers the old head beside an empty log" (ss-items-vec saved) (ss-items-vec ss))
          (check-equal "resume keeps the old branches" (map tn-id (ss-tree-nodes saved)) '(1 2))
          (check-true "resume keeps the old move" (ss-moved? saved))
          (check-true "resume converts the old tree" (not (file-exists? old)))))
      ;; Mid-JSON truncated transcript.json recovers from intact tree.jsonl
      (let* ((tree-line (string-append
                         (json->string
                          `(("id" . 1) ("parent" . 0) ("kind" . "user") ("label" . "recovered")
                            ("err" . #f) ("snapshot" . #f) ("proto" . "anthropic") ("ts" . 100)
                            ("items" . ,(vector `(("role" . "user") ("content" . "recovered from tree"))))))
                         "\n"))
             (d (mk-sess "trunc-tr-mid"
                         "{\"id\":\"trunc-tr-mid\",\"proto\":\"anthropic\",\"provider\":\"local\",\"model\":\"m\"}\n"
                         "{\"items\":[{\"role\":\"us"
                         tree-line))
             (ss (session-load! cfg d #f)))
        (check-true "mid-JSON truncated transcript.json loads via tree.jsonl recovery" (and ss #t))
        (when ss
          (check-equal "mid-JSON truncated transcript.json recovers 1 item from tree.jsonl"
                       (vector-length (ss-items-vec ss)) 1)
          (check-equal "recovered item content matches tree.jsonl"
                       (json-alist-ref (vector-ref (ss-items-vec ss) 0) "content" "") "recovered from tree")))
      ;; Truncated transcript.json + 0-byte tree.jsonl degrades to empty transcript cleanly
      (let* ((d (mk-sess "trunc-both"
                         "{\"id\":\"trunc-both\",\"proto\":\"anthropic\",\"provider\":\"local\",\"model\":\"m\"}\n"
                         "{\"items\":[" ""))
             (ss (session-load! cfg d #f)))
        (check-true "truncated transcript.json + 0-byte tree.jsonl still loads" (and ss #t))
        (when ss
          (check-equal "degrades to empty items vector" (vector-length (ss-items-vec ss)) 0)))
      ;; 0-byte and mid-JSON meta.json still lists in sessions-list and loads transcript.json
      (let* ((d (mk-sess "trunc-meta"
                         "{\"id\":\"trunc-"
                         "{\"items\":[{\"role\":\"user\",\"content\":\"kept\"}]}\n"
                         ""))
             (listed (sessions-list))
             (ss (session-load! cfg d #f)))
        (check-true "sessions-list includes session with truncated meta.json"
                    (and (assoc d listed) #t))
        (check-equal "a directory without a session has none to continue"
                     (let ((here (current-directory)))
                       (change-directory "/")
                       (let ((hit (session-find #t))) (change-directory here) hit))
                     #f)
        (check-true "session-load! opens session with truncated meta.json and 0-byte tree.jsonl" (and ss #t))
        (when ss
          (check-equal "transcript content survives truncated meta.json"
                       (vector-length (ss-items-vec ss)) 1)
          (check-true "meta.json is healed to valid JSON on disk"
                      (json-object? (session-read-meta d)))
          ;; Truncating transcript.json to 0 bytes mid-session reverts cleanly without crashing
          (write-file-atomic! (ss-transcript-path ss) "" #o600)
          (let ((st (session-check-transcript-edit! ss)))
            (check-true "0-byte transcript.json mid-session rejects & reverts cleanly (no #!eof crash)"
                        (and (string? st) (str-contains? st "reverted")))
            (check-equal "reverted transcript.json keeps previous items"
                         (vector-length (ss-items-vec ss)) 1)))))

    ;; 18g. GC / large-list safety, O(N) string/markdown transforms & tool output caching (Issue #4)
    (let* ((n 40000)
           (chunks (make-list n "a"))
           (joined (string-concat chunks))
           (rjoined (string-concat-rev chunks)))
      (check-equal "string-concat joins 40k chunks without apply/GC hang" (string-length joined) n)
      (check-equal "string-concat-rev joins 40k chunks without apply/GC hang" (string-length rjoined) n)
      (check-equal "string-concat-rev preserves order" (string-concat-rev '("c" "b" "a")) "abc")
      ;; JSON string with 40k escaped newlines parses cleanly without apply/GC hang
      (let* ((big-json (string-append "\"" (str-repeat "\\n" n) "\""))
             (parsed (json-parse-safe big-json)))
        (check-equal "json-parse handles 40k escape chunks cleanly" (and (string? parsed) (string-length parsed)) n))
      ;; Streaming accumulator with 40k deltas finalizes cleanly
      (let ((ps (make-prov-stream 'openai-chat -1 -1 #f #f -1 '() "" '() '() '() '() 200 "stop" 0 0 0 #f #f #t)))
        (ps-text-acc-set! ps chunks)
        (ps-thinking-acc-set! ps chunks)
        (let ((res (prov-stream-result ps)))
          (check-equal "prov-stream-result joins 40k text chunks cleanly"
                       (string-length (cdr (assoc 'text res))) n)
          (check-equal "prov-stream-result joins 40k thinking chunks cleanly"
                       (string-length (cdr (assoc 'thinking res))) n)))
      ;; O(N) render helpers preserve exact semantics
      (check-equal "render-inline-md handles plain, bold, code, italic, escapes"
                   (strip-terminal-sequences (render-inline-md "hi **bold** `code` *it* \\*esc\\*"))
                   "hi bold code it *esc*")
      (check-equal "cc-hard-wrap splits long ANSI line keeping color"
                   (map strip-terminal-sequences (cc-hard-wrap (theme-fg 'literal "abcdefghij") 4))
                   '("abcd" "efgh" "ij"))
      (check-equal "apply-row-bg restores bg after reset"
                   (apply-row-bg "a\x1b[0mb" "\x1b[48;2;1;2;3m")
                   "\x1b[48;2;1;2;3ma\x1b[0m\x1b[48;2;1;2;3mb")
      ;; tui-pump-shown-output! preserves string identity when no new bytes arrived
      (let* ((ts (tui-state-new (load-config '()) 80 24 #f))
             (sj (make-shell-job "c1" "echo hi" 10 -1 -1 0 10000 '("hi\n") 3 #f #f #f -1 0 #f))
             (it (make-tool-item "c1" "bash" "echo hi" 10 'pending "" #f 0)))
        (tui-pump-shown-output! ts sj it #f 100)
        (let ((s1 (vector-ref it 6)))
          (check-equal "tui-pump-shown-output! populates initial output" s1 "hi\n")
          (tui-pump-shown-output! ts sj it #f 200)
          (check-true "tui-pump-shown-output! keeps exact string identity when bytes unchanged"
                      (eq? (vector-ref it 6) s1)))))

    ;; 18h. Persistent cross-session memory (~/.local/state/collar/memory.md)
    (let* ((mem (collar-memory-path))
           (cfg (load-config '()))
           (ss (session-create! cfg #f)))
      (handle-exceptions _ #f (delete-file mem))
      (unset-environment-variable! "COLLAR_NO_MEMORY")
      (check-equal "missing memory.md loads as empty" (load-memory-md-section) "")
      (let ((p (build-system-prompt "sh" 'anthropic (load-prompt-files #f #f))))
        (check-true "system prompt names memory.md path" (str-contains? p mem))
        (check-true "build-system-prompt does not pre-create memory.md" (not (file-exists? mem))))
      ;; Empty / whitespace-only file emits nothing
      (write-file-atomic! mem "" #o600)
      (check-equal "0-byte memory.md loads as empty" (load-memory-md-section) "")
      (write-file-atomic! mem "   \n\t\n" #o600)
      (check-equal "whitespace-only memory.md loads as empty" (load-memory-md-section) "")
      ;; Non-empty memory.md is included in both normal and --no-tools prompts
      (write-file-atomic! mem "I run on NixOS.\n" #o600)
      (let ((p-tools (build-system-prompt "sh" 'anthropic (load-prompt-files #f #f)))
            (p-notools (build-system-prompt "sh" 'anthropic (load-prompt-files #f #f) #t)))
        (check-true "memory.md content appears in normal system prompt"
                    (and (str-contains? p-tools "# Persistent memory (")
                         (str-contains? p-tools "I run on NixOS.")))
        (check-true "memory.md content appears in --no-tools system prompt"
                    (str-contains? p-notools "I run on NixOS.")))
      ;; A session keeps the text it started with
      (let ((text (session-prompt-files! ss cfg)))
        (write-file-atomic! mem "I run on OpenBSD.\n" #o600)
        (check-true "an edit of memory.md does not change the prompt of a running session"
                    (and (str-contains? text "NixOS") (string=? (session-prompt-files! ss cfg) text)))
        (delete-file (make-pathname (ss-dir ss) "prompt.md"))
        (check-true "without prompt.md the files are read again"
                    (str-contains? (session-prompt-files! ss cfg) "OpenBSD")))
      ;; Oversize memory.md truncates cleanly without splitting multi-byte UTF-8
      (let* ((prefix (str-repeat "a" (- *memory-md-cap* 1)))
             (oversize (string-append prefix "─tail")))
        (write-file-atomic! mem oversize #o600)
        (let ((sec (load-memory-md-section)))
          (check-true "oversize memory.md appends [truncated]" (str-contains? sec "\n[truncated]"))
          (check-true "oversize memory.md drops incomplete trailing UTF-8 char"
                      (not (str-contains? sec "─")))
          (check-true "oversize memory.md stays bounded" (< (string-length sec) (+ *memory-md-cap* 256)))))
      ;; ensure-file-mode! never clobbers existing content
      (write-file-atomic! mem "KEEP_THIS\n" #o600)
      (check-true "ensure-file-mode! returns #t on existing file" (ensure-file-mode! mem #o600))
      (check-equal "ensure-file-mode! preserves existing memory.md" (read-file-string mem) "KEEP_THIS\n")
      ;; Child env exports COLLAR_MEMORY unless COLLAR_NO_MEMORY is set
      (let ((env1 (session-child-env ss cfg)))
        (check-equal "session-child-env exports COLLAR_MEMORY" (cdr (assoc "COLLAR_MEMORY" env1)) mem))
      (set-environment-variable! "COLLAR_NO_MEMORY" "1")
      (check-equal "COLLAR_NO_MEMORY=1 disables load-memory-md-section" (load-memory-md-section) "")
      (let ((p-off (build-system-prompt "sh" 'anthropic (load-prompt-files #f #f)))
            (env-off (session-child-env ss cfg)))
        (check-true "COLLAR_NO_MEMORY=1 omits memory.md from prompt" (not (str-contains? p-off mem)))
        (check-equal "COLLAR_NO_MEMORY=1 omits COLLAR_MEMORY from child env"
                     (assoc "COLLAR_MEMORY" env-off) #f))
      (unset-environment-variable! "COLLAR_NO_MEMORY")
      ;; Under Landlock vault-shield, memory.md is RW while auth.sexp in the same dir is blocked
      (when (sys-landlock-supported?)
        (handle-exceptions _ #f (delete-file mem))
        (let* ((auth-f (make-pathname (collar-state-dir) "auth.sexp"))
               (cfg-ll (load-config '("--leash" "vault-shield")))
               (spec (session-sandbox-spec cfg-ll ss)))
          (write-file-atomic! auth-f "SECRET_AUTH_TOKEN\n" #o600)
          (check-true "session-sandbox-spec creates empty memory.md inode for Landlock"
                      (file-exists? mem))
          (let ((sj (shell-job-start! "ll-long" "sh" long-command 5 '() spec)))
            (let w ((n 0)) (unless (or (shell-job-pump! sj) (> n 200)) (sleep-ms 15) (w (+ n 1))))
            (check-equal "a long command runs on a leash" (str-trim (shell-job-output-string sj)) "400000"))
          (let ((sj (shell-job-start!
                     "ll-mem" "sh"
                     (string-append "printf 'MEM_OK\\n' > '" mem "' && cat '" mem
                                    "' && (cat '" auth-f "' 2>&1 || printf 'AUTH_BLOCKED\\n')")
                     5 (list (cons "HOME" tmp)) spec)))
            (let w ((n 0)) (unless (or (shell-job-pump! sj) (> n 200)) (sleep-ms 15) (w (+ n 1))))
            (let ((out (shell-job-output-string sj)))
              (check-true "Landlock vault-shield allows reading and writing memory.md"
                          (str-contains? out "MEM_OK"))
              (check-true "Landlock vault-shield still blocks auth.sexp next to memory.md"
                          (and (str-contains? out "AUTH_BLOCKED")
                               (not (str-contains? out "SECRET_AUTH_TOKEN"))))))))
      ;; default-memory seed: host-aware NixOS filtering & atomic one-shot creation
      (let* ((seed-f (make-pathname tmp "seed-memory.md"))
             (seed-body (string-append
                         "<!-- if:nixos -->\n"
                         "# System\n\nOn NixOS.\n"
                         "<!-- else -->\n"
                         "# System\n\nGeneric Unix.\n"
                         "<!-- endif -->\n\n"
                         "# Common\n\nKeep me.\n"
                         "<!-- if:not-nixos -->\n"
                         "Non-NixOS note.\n"
                         "<!-- endif -->\n")))
        (write-file-atomic! seed-f seed-body #o644)
        (check-equal "filter-memory-seed keeps NixOS branch when nixos? is #t"
                     (filter-memory-seed seed-body #t)
                     "# System\n\nOn NixOS.\n\n# Common\n\nKeep me.\n")
        (check-equal "filter-memory-seed keeps non-NixOS branches when nixos? is #f"
                     (filter-memory-seed seed-body #f)
                     "# System\n\nGeneric Unix.\n\n# Common\n\nKeep me.\nNon-NixOS note.\n")
        (check-equal "filter-memory-seed passes plain text through untouched"
                     (filter-memory-seed "Plain memory\n" #t)
                     "Plain memory\n")
        ;; Config validation accepts default-memory top-level key
        (check-equal "config-problems accepts default-memory key"
                     (config-problems `(collar-config-v1 (default-memory . ,seed-f)))
                     '())
        ;; One-shot seeding when memory.md does not exist
        (handle-exceptions _ #f (delete-file mem))
        (check-true "seed-memory-if-missing! seeds missing memory.md"
                    (seed-memory-if-missing! seed-f #t))
        (check-equal "seeded memory.md matches NixOS-filtered seed"
                     (read-file-string mem)
                     "# System\n\nOn NixOS.\n\n# Common\n\nKeep me.\n")
        ;; Does NOT overwrite existing memory.md (even if empty)
        (write-file-atomic! mem "" #o600)
        (check-equal "seed-memory-if-missing! refuses to overwrite existing empty memory.md"
                     (seed-memory-if-missing! seed-f #t) #f)
        (check-equal "existing empty memory.md stays empty" (read-file-string mem) "")
        ;; load-prompt-files seeds memory.md when it is given a seed
        (handle-exceptions _ #f (delete-file mem))
        (let ((p (build-system-prompt "sh" 'anthropic (load-prompt-files seed-f #f))))
          (check-true "a seeded memory.md is in the prompt of turn 1"
                      (and (file-exists? mem) (str-contains? p "Keep me."))))
        ;; system-prompt: read-only operator instructions, ordered before memory.md
        (let ((sys-f (make-pathname tmp "sys-prompt.md")))
          (write-file-atomic! sys-f "Shared.\n<!-- if:interactive -->\nChat.\n<!-- else -->\nPipe.\n<!-- endif -->\n" #o600)
          (cfg-system-prompt-set! cfg sys-f)
          (check-true "interactive sessions include only the chat branch"
                      (str-prefix? "\n\nShared.\nChat.\n\n"
                                   (session-prompt-files! (session-create! cfg #t) cfg)))
          (check-true "headless sessions include only the pipe branch"
                      (str-prefix? "\n\nShared.\nPipe.\n\n"
                                   (session-prompt-files! (session-create! cfg #f) cfg)))
          (write-file-atomic! sys-f "# Engineering\n\nCheck every syscall.\n" #o444)
          (check-equal "config-problems accepts system-prompt key"
                       (config-problems `(collar-config-v1 (system-prompt . ,sys-f)))
                       '())
          (let ((p-tools (build-system-prompt "sh" 'anthropic (load-prompt-files #f sys-f)))
                (p-notools (build-system-prompt "sh" 'anthropic (load-prompt-files #f sys-f) #t)))
            (check-true "system-prompt injects into normal prompt before memory.md"
                        (and (str-contains? p-tools "Check every syscall.")
                             (< (str-index-of p-tools "Check every syscall.")
                                (str-index-of p-tools "Keep me."))))
            (check-true "system-prompt injects into --no-tools prompt"
                        (str-contains? p-notools "Check every syscall.")))))
      (handle-exceptions _ #f (delete-file mem)))

    ;; 18i. /tree working-tree snapshots & reversible file restore (zero .git/.jj mutation)
    (check-equal "vcs-safe-rel-path? rejects traversal, absolute, and VCS metadata paths"
                 (map vcs-safe-rel-path?
                      '("a/b.txt" "file with spaces.scm" "" "/etc/passwd" "../escape" "a/../b" ".git/config" ".jj/op"))
                 '(#t #t #f #f #f #f #f #f))
    (check-equal "vcs-parse-restore-diff fails closed on unsafe path"
                 (vcs-parse-restore-diff "M\x00../evil\x00") #f)
    (when (find-in-path "git")
      (let* ((cwd (current-directory))
             (repo (make-pathname tmp "tree-restore-repo")))
        (mkdir-p-mode! repo #o700)
        (change-directory repo)
        (let ((r (vcs-run-cmd "git init -q ." 10)))
          (check-equal "init isolated git repo for /tree restore" (car r) #t))
        ;; Create initial files + gitignored file
        (write-file-atomic! ".gitignore" "ignored.log\n" #o644)
        (write-file-atomic! "keep.txt" "v1\n" #o644)
        (write-file-atomic! "gone-later.txt" "original\n" #o644)
        (write-file-atomic! "ignored.log" "must-survive\n" #o644)
        (let* ((cfg (load-config '()))
               (ts (tui-state-new cfg 80 24 #f))
               (ss (tui-ensure-session! ts)))
          ;; Turn 1: user sends prompt -> snapshots v1 on user node
          (tui-send-user! ts ss "first prompt")
          (let ((n1 (car (ss-tree-nodes ss))))
            (check-true "user node records Git tree snapshot" (vcs-id? (tn-vcs-tree n1)))
            ;; Simulate tool modifying keep.txt, deleting gone-later.txt, adding nested/new.txt
            (write-file-atomic! "keep.txt" "v2\n" #o644)
            (delete-file "gone-later.txt")
            (mkdir-p-mode! "nested/sub" #o700)
            (write-file-atomic! "nested/sub/added.txt" "created\n" #o644)
            (write-file-atomic! "ignored.log" "edited-ignored\n" #o644)
            (session-append-assistant! ss "" "" (list (vector "c1" "bash" '(("command" . "edit")) "{\"command\":\"edit\"}")))
            (session-append-tool-results! ss '(("c1" . "ok")) #f (tui-capture-snapshot! ts))
            (session-append-assistant! ss "done" "" '())
            ;; User makes a manual edit after the turn (tests pre-rewind safety branch)
            (write-file-atomic! "keep.txt" "manual-edit\n" #o644)
            ;; Open /tree and press Enter on user node n1 -> opens 2-row rewind dock (default idx 0)
            (tui-open-tree-panel! ts)
            (tui-tree-apply! ts n1 #f)
            (check-true "Enter on snapshotted turn opens 2-row rewind dock"
                        (and (vector? (ts-choice-prompt ts)) (= (vector-ref (ts-choice-prompt ts) 2) 0)))
            (let ((dock-txt (str-join (map strip-terminal-sequences (choice-prompt-render ts 80)) "\n")))
              (check-true "rewind dock offers Conversation only and Conversation and files"
                          (and (str-contains? dock-txt "Conversation only")
                               (str-contains? dock-txt "Conversation and files"))))
            ;; Choose Conversation and files (Down + Enter)
            (tui-handle-key! ts 'down)
            (tui-handle-key! ts 'enter)
            (let ((preview (str-join (choice-prompt-render ts 80) "\n")))
              (check-true "preview lists deletes and restores without changing files"
                          (and (str-contains? preview "nested/sub/added.txt") (str-contains? preview "keep.txt")
                               (file-exists? "nested/sub/added.txt"))))
            (write-file-atomic! "late.txt" "new\n" #o644)
            (tui-handle-key! ts 'down) (tui-handle-key! ts 'enter)
            (check-true "a stale preview resets to cancel and lists the new file"
                        (and (ts-choice-prompt ts) (zero? (vector-ref (ts-choice-prompt ts) 2))
                             (str-contains? (str-join (choice-prompt-render ts 80) "\n") "late.txt")
                             (file-exists? "late.txt")))
            ;; First fail after deleting a file. Then simulate a concurrent edit.
            (let ((path (get-environment-variable "PATH")) (head (ss-tree-head ss))
                  (git (make-pathname tmp "git")))
              (write-file-atomic! git
                (string-append "#!" (find-in-path "sh") "\n"
                               "if [ \"$1\" = read-tree ] && [ ! -f \"$GIT_DIR/fault\" ]; then\n"
                               "  touch \"$GIT_DIR/fault\"; rm late.txt; exit 1\nfi\n"
                               "if [ \"$1\" = read-tree ] && [ -f late.txt ] && [ ! -f \"$GIT_DIR/race\" ]; then\n"
                               "  touch \"$GIT_DIR/race\"; echo concurrent > keep.txt; exit 1\nfi\n"
                               "exec " (shell-word (find-in-path "git")) " \"$@\"\n") #o755)
              (set-environment-variable! "PATH" (string-append tmp ":" path))
              (tui-handle-key! ts 'down) (tui-handle-key! ts 'enter)
              (check-equal "failed checkout leaves the conversation in place" (ss-tree-head ss) head)
              (check-true "partial checkout rolls back" (and (file-exists? "late.txt")
                                                            (equal? (read-file-string "late.txt") "new\n")))
              (tui-preview-rewind! ts n1 (tn-vcs-tree n1) #f)
              (tui-handle-key! ts 'down) (tui-handle-key! ts 'enter)
              (set-environment-variable! "PATH" path)
              (delete-file git)
              (check-equal "rollback preserves a concurrent edit" (read-file-string "keep.txt") "concurrent\n")
              (check-equal "rollback conflict keeps the conversation" (ss-tree-head ss) head)
              (write-file-atomic! "keep.txt" "manual-edit\n" #o644))
            (tui-preview-rewind! ts n1 (tn-vcs-tree n1) #f)
            (tui-handle-key! ts 'down) (tui-handle-key! ts 'enter)
            (check-equal "rewind dock closes after Enter" (ts-choice-prompt ts) #f)
            (check-equal "keep.txt restored to v1" (read-file-string "keep.txt") "v1\n")
            (check-equal "deleted file gone-later.txt restored" (read-file-string "gone-later.txt") "original\n")
            (check-true "added file nested/sub/added.txt removed" (not (file-exists? "nested/sub/added.txt")))
            (check-true "empty parent directory nested/ pruned" (not (directory-exists? "nested")))
            (check-equal "gitignored file is untouched by restore" (read-file-string "ignored.log") "edited-ignored\n")
            (check-equal "files restored clears ss-moved? flag" (ss-moved? ss) #f)
            (check-equal "rewinding to user prompt prefills editor" (ed-text (ts-editor ts)) "first prompt")
            ;; Safety snapshot node was saved before rewind, so we can undo the rewind completely!
            (let ((safety (find (lambda (n) (string=? (tn-label n) "working tree before rewind"))
                                (ss-tree-nodes ss))))
              (check-true "pre-rewind working tree saved as a recoverable branch node"
                          (and safety (vcs-id? (tn-vcs-tree safety))))
              (when safety
                (tui-preview-rewind! ts safety (tn-vcs-tree safety) #f)
                (tui-handle-key! ts 'down) (tui-handle-key! ts 'enter)
                (check-equal "jumping back to safety node restores manual-edit"
                             (read-file-string "keep.txt") "manual-edit\n")
                (check-equal "jumping back restores nested/sub/added.txt"
                             (read-file-string "nested/sub/added.txt") "created\n")
                (check-true "jumping back re-deletes gone-later.txt"
                            (not (file-exists? "gone-later.txt")))))))
        (change-directory cwd)))))

(printf "\nTests completed: ~A passed, ~A failed\n" *tests-passed* *tests-failed*)
(exit (if (= *tests-failed* 0) 0 1))
