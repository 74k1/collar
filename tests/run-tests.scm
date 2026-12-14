;;;; run-tests.scm — Comprehensive unit & mock-API integration tests for collar.

(include "sys.scm")
(include "text.scm")
(include "config.scm")
(include "auth.scm")
(include "spinners.scm")
(include "render.scm")
(include "providers.scm")
(include "kb.scm")
(include "rlm.scm")
(include "jobs.scm")
(include "changes.scm")
(include "images.scm")
(include "secret.scm")
(include "agent.scm")
(include "goal.scm")
(include "tui.scm")

(import (chicken base)
        (chicken file)
        (chicken format)
        (chicken pathname)
        (chicken port)
        (chicken process)
        (chicken process-context)
        (chicken string))

;; The rail style is the default; the tags style has its own section.
(set-style! 'rail)

;; Nothing below reads or writes your own settings, state or data.
(define *test-tmp*
  (let* ((root (or (get-environment-variable "TMPDIR") "/tmp"))
         (tmp (make-pathname root (string-append "collar-test-" (number->string (sys-getpid))))))
    (mkdir-p-mode! tmp #o700)
    (set-environment-variable! "XDG_DATA_HOME" (make-pathname tmp "xdg-data"))
    (set-environment-variable! "XDG_CONFIG_HOME" (make-pathname tmp "xdg-config"))
    (set-environment-variable! "XDG_STATE_HOME" (make-pathname tmp "xdg-state"))
    tmp))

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
(check-equal "json malformed rejected"
             (json-parse-safe "{bad json") #f)
(check-equal "json trailing garbage rejected"
             (json-parse-safe "{} extra") #f)

(check-equal "visible-width ASCII + ANSI"
             (visible-width "\x1b[38;2;114;133;254mhello\x1b[39m") 5)
(check-equal "visible-width CJK double-width"
             (visible-width "太陽") 4)
(check-equal "visible-width Braille"
             (visible-width "⠋⠙⠹⠸") 4)
(check-equal "slice-by-column preserves active color"
             (strip-terminal-sequences (slice-by-column "\x1b[32mabcdef\x1b[39m" 2 3 #t)) "cde")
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
       (pay (base64url-encode "{\"https://api.openai.com/auth\":{\"chatgpt_account_id\":\"acct_98765\"}}"))
       (tok (string-append hdr "." pay ".sig")))
  (check-equal "JWT extracts Codex chatgpt_account_id"
               (jwt-extract-codex-account-id tok) "acct_98765"))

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

(check-equal "SFW label count" (sfw-label-count) 424)
(check-equal "NSFW label count" (nsfw-label-count) 149)
(check-equal "total labels with nsfw=#t" (thinking-label-total #t) 573)
(check-equal "total labels with nsfw=#f" (thinking-label-total #f) 424)
(let ((sfw-all (thinking-all-labels #f))
      (both-all (thinking-all-labels #t)))
  (check-true "{total} interpolated for SFW"
              (any (lambda (s) (string=? s "This label was 1 in 424...")) sfw-all))
  (check-true "{total} interpolated for SFW+NSFW"
              (any (lambda (s) (string=? s "This label was 1 in 573...")) both-all)))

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
  (check-equal "wrapped paragraph copies as one line" (cdr res) *para*)
  (check-true "no private space marks leak"
              (not (any (lambda (l) (str-contains? l "\x1b]7377;")) (car res)))))

(let ((src (string-append *para* "\n\nSecond paragraph that is long enough to wrap at forty columns too.\nA soft break.")))
  (check-equal "paragraphs and line breaks stay separate" (cdr (copy-all src 40)) src))

(let ((res (copy-all "- first item that is long enough to wrap around the edge of a narrow terminal\n- second" 30)))
  (check-equal "wrapped list item copies without hanging indent"
               (cdr res)
               "- first item that is long enough to wrap around the edge of a narrow terminal\n- second"))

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

;; Streaming Markdown fuzz: render every single character prefix (1..N) of a
;; 5-column table + prose + code + quote across narrow/normal/wide widths.
(let* ((stream-doc
        (string-append
         "Here's the comparison of the three mechanisms:\n\n"
         "| Mechanism | Command / Location | Scope & lifetime | Best for | Provenance / Notes |\n"
         "| :--- | :--- | :---: | ---: | --- |\n"
         "| **KB** | `collar kb` | workspace + global | facts & rules | `why` proof trees |\n"
         "| **RLM** | `collar rlm` | session traces | large files | pipe \\| escaped |\n"
         "| **Plan** | `collar plan` | `.collar/plan.sexp` | multi-step | `:receipt` |\n\n"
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
      (let* ((req (prov-build-request proto "test-model" "sys" #() sh include-tool?: #t))
             (tools (if (eq? proto 'claude-code)
                        (cdr (assoc 'tools req))
                        (json-alist-ref req "tools" #()))))
        (check-equal (format "strictly 1 tool for ~A/~A" proto sh) (vector-length tools) 1)
        (let* ((t0 (vector-ref tools 0))
               (tname (if (eq? proto 'openai-chat)
                          (json-alist-ref (json-alist-ref t0 "function" '()) "name" "")
                          (json-alist-ref t0 "name" ""))))
          (check-equal (format "tool name ~A/~A" proto sh) tname sh))))
    '("bash" "nu")))
 '(anthropic openai-chat openai-responses codex claude-code))

;; Reasoning parameters per protocol
(let ((ar (prov-build-request 'anthropic "claude-sonnet-4-6" "sys" #() "bash" thinking: "high"))
      (cr (prov-build-request 'codex "gpt-5.3-codex" "sys" #() "bash" thinking: "xhigh"))
      (orr (prov-build-request 'openai-chat "anthropic/claude-sonnet-4.5" "sys" #() "bash" provider: "openrouter" thinking: "medium"))
      (dsr (prov-build-request 'openai-chat "DeepSeek-V4.1-Flash-TF" "sys" #() "bash" provider: "example-provider" thinking: "high"))
      (dso (prov-build-request 'openai-chat "DeepSeek-V4.1-Flash-TF" "sys" #() "bash" provider: "example-provider" thinking: "off")))
  (check-equal "anthropic thinking budget for high"
               (json-alist-ref (json-alist-ref ar "thinking" '()) "budget_tokens" 0) 16384)
  (check-true "anthropic max_tokens exceeds budget"
              (> (json-alist-ref ar "max_tokens" 0) 16384))
  (check-equal "codex store is #f" (json-alist-ref cr "store" #t) #f)
  (check-equal "codex omits max_output_tokens" (assoc "max_output_tokens" cr) #f)
  (check-equal "codex reasoning effort"
               (json-alist-ref (json-alist-ref cr "reasoning" '()) "effort" "") "xhigh")
  (check-equal "openrouter reasoning effort"
               (json-alist-ref (json-alist-ref orr "reasoning" '()) "effort" "") "medium")
  (check-equal "DeepSeek chat_template_kwargs enable_thinking=#t"
               (json-alist-ref (json-alist-ref dsr "chat_template_kwargs" '()) "enable_thinking" #f) #t)
  (check-equal "DeepSeek chat_template_kwargs enable_thinking=#f when off"
               (json-alist-ref (json-alist-ref dso "chat_template_kwargs" '()) "enable_thinking" #t) #f))

;; Custom provider key resolution (inline apiKey, $ENV indirection, apiKeyEnv, apiKeyFile)
(let ((cfg (load-config '())))
  (apply-config-sexp!
   cfg
   '(collar-config-v1
      (default-provider . "example-provider")
      (default-model . "DeepSeek-V4.1-Flash-TF")
      (providers . (("example-provider" . (("baseUrl" . "https://llm.example.com/v1")
                                   ("api" . "openai-chat")
                                   ("apiKey" . "sk-inline-local")
                                   ("models" . ("DeepSeek-V4.1-Flash-TF"))))))))
  (receive (proto url mod key pname _hdrs) (cfg-resolve-endpoint cfg)
    (check-equal "custom provider protocol" proto 'openai-chat)
    (check-equal "custom provider baseUrl" url "https://llm.example.com/v1")
    (check-equal "custom provider model" mod "DeepSeek-V4.1-Flash-TF")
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
                                   ("models" . ("DeepSeek-V4.1-Flash-TF"))))))))
  (receive (_proto _url mod key _pname _hdrs) (cfg-resolve-endpoint cfg)
    (check-equal "custom provider fallback model from models list" mod "DeepSeek-V4.1-Flash-TF")
    (check-equal "custom provider $ENV apiKey indirection" key "sk-from-env")))

;;; ---------------------------------------------------------------------------
;;; 6. Symbolic KB (Datalog inference, why proofs, stratification, conflicts)
;;; ---------------------------------------------------------------------------

(let* ((tmp-root (or (get-environment-variable "TMPDIR") "/tmp"))
       (tmp (make-pathname tmp-root (string-append "collar-test-" (number->string (sys-getpid)))))
       (kb-path (make-pathname tmp "kb.sexp")))
  (mkdir-p-mode! tmp #o700)
  (set-environment-variable! "COLLAR_KB" kb-path)
  (set-environment-variable! "XDG_DATA_HOME" (make-pathname tmp "xdg-data"))
  (set-environment-variable! "XDG_CONFIG_HOME" (make-pathname tmp "xdg-config"))
  (set-environment-variable! "XDG_STATE_HOME" (make-pathname tmp "xdg-state"))
  ;; Whatever shell runs the tests, the tool under test is bash.
  (set-environment-variable! "COLLAR_SHELL" "bash")

  ;; Auth store & saved user defaults round-trip (isolated in temp XDG)
  (auth-save! "openrouter" '((type . "api-key") (key . "sk-or-test-key")))
  (auth-save! "codex" '((type . "oauth") (access . "tok-abc") (refresh . "ref-xyz") (expires . 9999999999) (account-id . "acct_1")))
  (check-equal "auth-get openrouter key" (sexp-ref (auth-get "openrouter") 'key #f) "sk-or-test-key")
  (receive (acc aid) (auth-resolve-codex!)
    (check-equal "auth-resolve-codex! access token" acc "tok-abc")
    (check-equal "auth-resolve-codex! account id" aid "acct_1"))
  (auth-delete! "openrouter")
  (check-equal "auth-delete! removes provider" (auth-get "openrouter") #f)
  (save-user-defaults! "codex" "gpt-5.3-codex" "high")
  (let ((defs (user-saved-defaults)))
    (check-equal "saved default provider" (vector-ref defs 0) "codex")
    (check-equal "saved default model" (vector-ref defs 1) "gpt-5.3-codex")
    (check-equal "saved default thinking" (vector-ref defs 2) "high"))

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
    (unset-environment-variable! "COLLAR_NO_AGENTS_MD"))

  ;; Assert facts & transitive rule
  (with-output-to-string (lambda () (kb-main '("assert" "(depends web api)" "--id" "f1" "--source" "arch.md:4"))))
  (with-output-to-string (lambda () (kb-main '("assert" "(depends api db)" "--id" "f2" "--source" "compose.yml:9"))))
  (with-output-to-string (lambda () (kb-main '("rule" "r-trans" "(depends ?a ?c)" ":-" "(depends ?a ?b)" "(depends ?b ?c)"))))

  (let ((hits (kb-query-matches '(depends web ?target))))
    (check-equal "KB transitive closure derives 2 targets (api + db)" (length hits) 2)
    (check-true "KB derived (depends web db)"
                (any (lambda (h) (equal? (sexp-ref (car h) 'prop '()) '(depends web db))) hits))
    (let* ((derived (find (lambda (h) (equal? (sexp-ref (car h) 'prop '()) '(depends web db))) hits))
           (did (sexp-ref (car derived) 'id ""))
           (why-out (with-output-to-string (lambda () (kb-main (list "why" did))))))
      (check-true "KB why includes rule r-trans" (str-contains? why-out "rule=r-trans"))
      (check-true "KB why traces back to source arch.md:4" (str-contains? why-out "source=arch.md:4"))))

  ;; Negative cycle rejected
  (let ((rc (with-output-to-string
              (lambda ()
                (kb-main '("rule" "r-bad1" "(p ?x)" ":-" "(not (q ?x))"))))))
    (check-true "stratified single negation allowed" (str-contains? rc "r-bad1")))
  (let ((rc (kb-main '("rule" "r-bad2" "(q ?x)" ":-" "(p ?x)"))))
    (check-equal "negative dependency cycle rejected" rc 1))

  ;; Conflict detection
  (with-output-to-string (lambda () (kb-main '("assert" "(not (depends web api))" "--id" "f-neg"))))
  (let ((cs (kb-detect-conflicts (kb-closure (kb-load-merged)))))
    (check-equal "KB detects opposing fact conflict" (length cs) 1))

  ;; Retract clears conflict
  (with-output-to-string (lambda () (kb-main '("retract" "f-neg"))))
  (check-equal "KB conflict cleared after retract" (length (kb-detect-conflicts (kb-closure (kb-load-merged)))) 0)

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

  ;;; 8. End-to-End Mock API Integration Tests (Freehand edit, HTTP 400 rollback, RLM, Goal)
  (let ((collar-bin (if (file-exists? "build/collar") "build/collar" "collar"))
        (mock-bin "./build/mock-server"))
    (when (and (file-exists? collar-bin) (file-exists? mock-bin))
      (let ((run-with-mock
             (lambda (port scenario max-reqs fn)
               (let* ((cap (make-pathname tmp (string-append "cap-" scenario)))
                      (proc (proc-spawn (list mock-bin (number->string port) scenario cap (number->string max-reqs))
                                        '() #t #f)))
                 (when proc
                   (let ((pid (vector-ref proc 0))
                         (rfd (vector-ref proc 1)))
                     ;; Wait for READY line
                     (let wait-ready ((tries 0) (acc ""))
                       (when (and (< tries 40) (not (str-contains? acc "READY")))
                         (let ((c (fd-read-nb rfd 256)))
                           (if (and (string? c) (> (string-length c) 0))
                               (wait-ready tries (string-append acc c))
                               (let ((fds (make-s32vector 1 rfd)) (evs (make-s32vector 1 POLLIN)) (revs (make-s32vector 1 0)))
                                 (sys-poll fds evs revs 1 50)
                                 (wait-ready (+ tries 1) acc))))))
                     (let ((res (fn cap)))
                       (proc-kill-group! pid SIGTERM)
                       (fd-close! rfd)
                       (proc-wait-nb pid)
                       res))))))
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

      ;; 8c. RLM slice, search, infer, parallel map with budget cap & meter.json rollup
      (let ((f1 (make-pathname tmp "alpha.txt"))
            (f2 (make-pathname tmp "beta.txt"))
            (f3 (make-pathname tmp "gamma.txt"))
            (sdir (make-pathname tmp "sess-rlm")))
        (mkdir-p-mode! sdir #o700)
        (write-file-atomic! f1 "line1\nALPHA_DATA needle here\nline3\n" #o644)
        (write-file-atomic! f2 "BETA_DATA payload\n" #o644)
        (write-file-atomic! f3 "GAMMA_DATA payload\n" #o644)
        (let ((sl (capture-cmd (list collar-bin "rlm" "slice" "--file" f1 "--lines" "2:2") '()))
              (sr (capture-cmd (list collar-bin "rlm" "search" "--file" f1 "--pattern" "needle") '())))
          (check-true "rlm slice extracts line 2" (str-contains? (cdr sl) "ALPHA_DATA"))
          (check-true "rlm search matches pattern" (str-contains? (cdr sr) "2: ALPHA_DATA")))
        (run-with-mock
         18923 "rlm" 6
         (lambda (cap)
           (let* ((env `(("COLLAR_SESSION" . ,sdir)
                         ("COLLAR_PROVIDER" . "openai")
                         ("COLLAR_BASE_URL" . "http://127.0.0.1:18923/v1")
                         ("OPENAI_API_KEY" . "test-key")))
                  (inf (capture-cmd (list collar-bin "rlm" "infer" "--prompt" "summarize" "--file" f1) env))
                  (mp  (capture-cmd (list collar-bin "rlm" "map" "--prompt" "classify" "--concurrency" "2" "--max-calls" "2" f1 f2 f3) env))
                  (meter (json-parse-safe (or (read-file-string (make-pathname sdir "meter.json")) ""))))
             (check-equal "rlm infer exit 0" (car inf) 0)
             (check-true "rlm infer returned answer + trace"
                         (and (str-contains? (cdr inf) "RLM_ANS") (str-contains? (cdr inf) "[trace:tr-")))
             (check-equal "rlm map exit 0" (car mp) 0)
             (check-true "rlm map preserved order and capped 3rd call"
                         (and (str-contains? (cdr mp) "ALPHA")
                              (str-contains? (cdr mp) "BETA")
                              (str-contains? (cdr mp) "call budget exhausted")))
             (check-true "rlm rolled up token spend to meter.json"
                         (and meter (> (json-alist-ref meter "in" 0) 0)))))))

      ;; 8d. A goal: the check fails, collar runs, it fails again, collar continues, it passes
      (run-with-mock
       18924 "goal-loop" 6
       (lambda (cap)
         (let ((flag (make-pathname (current-directory) "goal-passed.flag")))
           (when (file-exists? flag) (delete-file flag))
           (let ((res (capture-cmd
                       (list collar-bin "goal" "-n" "4" "test -f goal-passed.flag"
                             "-p" "finish the goal"
                             "--provider" "anthropic"
                             "--base-url" "http://127.0.0.1:18924")
                       '(("ANTHROPIC_API_KEY" . "test-key")))))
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

      (receive (code st err) (extract-code-state-from-text "http://localhost:1455/auth/callback?code=xyz_99&state=s123")
        (check-equal "OAuth callback extracts code" code "xyz_99")
        (check-equal "OAuth callback extracts state" st "s123")
        (check-equal "OAuth callback no error" err #f))
      (let ((bound (tcp-listen-loopback 0)))
        (check-true "tcp-listen-loopback binds ephemeral port" (and bound (> (cdr bound) 0)))
        (when bound (fd-close! (car bound))))
      (check-equal "clamp-thinking-level maps xhigh onto DeepSeek high"
                   (clamp-thinking-level (model-default-thinking-levels "example-provider" "DeepSeek-V4.1-Flash-TF") "xhigh")
                   "high"))))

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
    (ts-steer-queue-set! ts '("check tests"))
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
  (check-equal "fmt-duration always has the seconds" (fmt-duration 3600) "1h 0s")
  (check-equal "the line that closes a run" (run-metrics-text 6 29100 623 48.4) "6s · ↑29.1K ↓623 · 48 tok/s")
  (check-equal "a run with no call finished" (run-metrics-text 3 0 0 #f) "3s")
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
    (let ((rows (map strip-terminal-sequences (tool-rows failed 'preview))))
      (check-true "a failed command says how it ended" (str-contains? (cadr rows) "exit 2 · 14s"))
      (check-equal "folded, a command shows the end of what it printed" (cddr rows) '("   one" "   boom")))
    (vector-set! failed 6 "1\n2\n3\n4\n5\n")
    (check-equal "three rows at most, the first a count"
                 (cddr (map strip-terminal-sequences (tool-rows failed 'preview)))
                 '("   … 3 lines above" "   4" "   5"))
    (vector-set! failed 11 '(("±" . "Makefile")))
    (vector-set! failed 12 "- old\n+ new\n")
    (check-equal "what it changed is shown without a key: the file, then the diff"
                 (cdddr (cddr (map strip-terminal-sequences (tool-rows failed 'preview))))
                 '("   ± Makefile" "   - old" "   + new")))
  (let* ((mine (make-tool-item "user" "!" "ls" 120 'success "a\nb\n\n" #f #f))
         (rows (map strip-terminal-sequences (tool-rows mine 'preview))))
    (check-equal "a command of your own shows what it printed, without the blank end" (length rows) 4)
    (check-true "its mark is the one you typed" (str-prefix? " ! ls" (cadr rows)))
    (check-true "its output hangs on a rail" (str-contains? (caddr rows) "│ a")))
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
                (str-contains? (list-ref (render-startup-header "collar" 80) 8) "put your agent on a leash."))
    (tui-append-item! ts (vector 'notice "x" #f))
    (check-equal "and gives the rows back with the first thing said" (vector-length (tui-build-transcript-lines ts 80)) 2)
    (check-true "the answer starts where commands do"
                (str-prefix? "   answer" (strip-terminal-sequences (car (render-markdown "answer" 60 (gutter-width))))))
    (check-equal "a thought in full stands under the mark that folds it"
                 (map strip-terminal-sequences (thought-rows "a thought\nand more" #t 60))
                 '(" ▾ a thought" "   and more"))
    (check-equal "folded, it is one row that counts its lines"
                 (map strip-terminal-sequences (thought-rows "a thought\nand more" #f 60))
                 '(" ▸ thought, 2 lines"))
    (check-equal "nothing thought is no row" (thought-rows "  \n" #t 60) '())
    (receive (dock cur-r _c) (tui-render-dock ts 80 24 0)
      (check-equal "the commands are listed above the prompt" (length dock) 5)
      (check-true "each with what it does" (str-contains? (strip-terminal-sequences (list-ref dock 1)) "sign in"))
      (check-equal "the cursor stays on the prompt" cur-r 3))
    (tui-handle-key! ts 'down)
    (tui-handle-key! ts 'tab)
    (check-equal "tab completes to the command the list points at" (ed-text ed) "/logout ")
    (check-equal "a completed command is no longer listed" (tui-completions ts) '()))
  (let ((p (build-system-prompt "bash" "/t.json" 'anthropic #t #f))
        (q (build-system-prompt "bash" "/t.json" 'anthropic #f #f)))
    (check-true "the prompt carries the craft" (str-contains? p "YAGNI"))
    (check-true "the prompt names the job commands" (str-contains? p "collar bg"))
    (check-true "a person may get a joke" (str-contains? p "meow"))
    (check-true "a pipe does not" (not (str-contains? q "meow"))))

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

  ;;; 12. The shell collar runs, and what a command changed
  (check-true "the tool is a shell known by name" (and (member (current-shell) *shell-names*) #t))
  (let ((found *shell-path*))
    (set! *shell-path* "/opt/x/bin/zsh")
    (check-equal "the shell collar was started from runs from where it was found, and not as a login shell"
                 (shell-command-argv "zsh" "ls") '("/opt/x/bin/zsh" "-c" "ls"))
    (check-equal "another shell is looked up on PATH" (shell-command-argv "fish" "ls") '("fish" "-c" "ls"))
    (set! *shell-path* found))
  (check-true "a snapshot id is hex" (vcs-id? "a0fdca92b653d79dc183763280733af4a181b615"))
  (check-true "nothing else is one" (not (vcs-id? "a0fdca92b653d79dc183763280733af4a181b61; x")))
  (let ((repo (make-pathname tmp "repo")))
    (mkdir-p-mode! (make-pathname repo ".git") #o700)
    (mkdir-p-mode! (make-pathname (list repo "a") "b") #o700)
    (check-equal "git is found from a directory below" (vcs-detect (make-pathname (list repo "a") "b")) 'git)
    (mkdir-p-mode! (make-pathname repo ".jj") #o700)
    (check-equal "jj wins where both are" (vcs-detect (make-pathname (list repo "a") "b")) 'jj)
    (check-equal "no version control, nothing to ask" (vcs-detect "/") #f))
  (when (find-in-path "git")
    (let* ((repo (make-pathname tmp "gitrepo"))
           (run (lambda (cmd)
                  (let ((sj (shell-job-start! "t" "sh" (string-append "cd '" repo "' && " cmd) 20 '())))
                    (let loop ((n 0))
                      (if (or (shell-job-pump! sj) (> n 800))
                          (str-trim (shell-job-output-string sj))
                          (begin (sleep-ms 25) (loop (+ n 1)))))))))
      (mkdir-p-mode! repo #o700)
      (run "git init -q . && printf 'one\\ntwo\\n' > a.txt")
      (let ((a (run (vcs-snapshot-command 'git))))
        (run "printf 'one\\n2\\n' > a.txt && printf 'x\\n' > b.txt")
        (let ((b (run (vcs-snapshot-command 'git))))
          (check-true "a git snapshot is an id" (vcs-id? a))
          (check-true "a changed working copy is another" (and (vcs-id? b) (not (equal? a b))))
          (check-equal "the files between two snapshots, and what happened to each"
                       (map vcs-name-line (str-split-lines (run (vcs-names-command 'git a b))))
                       '(("±" . "a.txt") ("+" . "b.txt")))
          (check-true "and their diff" (str-contains? (run (vcs-diff-command 'git a b #f)) "two"))
          (check-equal "the real index is left alone" (run "git status --porcelain") "?? a.txt\n?? b.txt")))))

  (save-user-setting! "diff" "difftastic")
  (load-config '())
  (check-true "config.sexp keeps which program draws a diff" *diff-by-difft?*)
  (save-user-setting! "diff" "own")
  (load-config '())
  (check-true "and the version control's own is the default" (not *diff-by-difft?*))
  (check-equal "a file that is gone is marked so" (vcs-name-line "D old.txt") '("-" . "old.txt"))
  (check-equal "the diff of one file does not name it a second time"
               (diff-without-its-title "Added regular file a/b.scm:\n   1: x\n" '(("+" . "a/b.scm"))) "   1: x\n")
  (check-equal "the diff of several keeps its titles"
               (diff-without-its-title "Added regular file a:\n   1: x\n" '(("+" . "a") ("±" . "b")))
               "Added regular file a:\n   1: x\n")
  (check-equal "a rename names both ends" (vcs-name-line "R100\told.txt\tnew.txt") '("±" . "old.txt → new.txt"))
  (let ((it (make-tool-item "c" "bash" "x" 120 'success "" #f #f)))
    (vector-set! it 11 '(("+" . "new.scm") ("-" . "old.scm") ("±" . "main.scm")))
    (check-equal "each changed file stands after its mark"
                 (strip-terminal-sequences (car (tool-edit-rows it 60)))
                 "   + new.scm  - old.scm  ± main.scm"))
  (let* ((esc (string (integer->char 27)))
         (ground (rgb-fg-code (palette-rgb 'tool-out)))
         (line (on-quiet-ground (string-append "ctx " esc "[38;5;2mnew" esc "[39m tail"))))
    (check-equal "a diff line keeps its text" (strip-terminal-sequences line) "ctx new tail")
    (check-true "what it does not colour is drawn as command output is"
                (and (str-prefix? ground line) (str-contains? line (string-append esc "[39m" ground " tail"))))
    (check-true "a colour of its own is left alone"
                (not (str-contains? line (string-append esc "[38;5;2m" ground)))))

  ;;; 13. Long pastes, Tab for ! history, the end of a file, the jobs panel
  (let* ((cfg (load-config '()))
         (ts (tui-state-new cfg 80 24 #f))
         (long (str-join (make-list 12 "line") "\n")))
    (check-equal "a short paste is itself" (tui-fold-paste! ts "one\ntwo") "one\ntwo")
    (let ((note (tui-fold-paste! ts long)))
      (check-equal "a long paste is a note" note "[pasted #1 · 12 lines]")
      (check-equal "the model gets the text the note stands for"
                   (tui-unfold-pastes ts (string-append "see " note " please"))
                   (string-append "see " long " please")))
    (ed-history-set! (ts-editor ts) '("! make test" "hello" "!! cat .env" "! make build"))
    (check-equal "tab in shell mode finds the newest command that starts so" (tui-shell-history-match ts "make") "make test")
    (check-equal "also one that was kept from the model" (tui-shell-history-match ts "cat") "cat .env")
    (check-equal "and nothing when nothing starts so" (tui-shell-history-match ts "zz") #f)
    (ts-jobs-panel-set! ts (vector 0 #f))
    (let ((rows (map strip-terminal-sequences (jp-render ts 80 30))))
      (check-true "the jobs panel lists the jobs" (and (any (lambda (r) (str-contains? r "exit 3")) rows) #t))
      (check-true "and shows the end of the picked job's log" (and (any (lambda (r) (str-contains? r "│ err")) rows) #t)))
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
      (check-equal "an attached image stands in the prompt as a marker" (ed-text (ts-editor ts)) "[Image #1]")
      (check-true "and a row above the prompt says what it is"
                  (str-contains? (strip-terminal-sequences (car (render-image-rows ts 80)))
                                 "[Image #1] shot one.png · 28 B · 1280×720"))
      (ed-text-set! (ts-editor ts) "")
      (check-equal "an image whose marker was deleted is not shown" (render-image-rows ts 80) '())))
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

  ;;; 16. Settings
  (let* ((cfg (load-config '()))
         (ts (tui-state-new cfg 80 24 #f))
         (was (cfg-copy-on-select cfg)))
    (tui-open-settings! ts)
    (check-true "the settings panel lists what config.sexp holds"
                (and (any (lambda (r)
                            (let ((row (strip-terminal-sequences r)))
                              (and (str-contains? row "a command may run for") (str-suffix? "2m 0s" row))))
                          (settings-render ts 80))
                     #t))
    (for-each (lambda (k) (tui-handle-key! ts k)) '(down down down down down down enter))
    (check-equal "enter changes the row it is on" (cfg-copy-on-select cfg) (not was))
    (check-equal "and the change is kept in config.sexp"
                 (cfg-copy-on-select (load-config '())) (not was))
    (tui-handle-key! ts 'enter)
    (for-each (lambda (k) (tui-handle-key! ts k)) '(down down right))
    (check-equal "right moves a number up its steps" (cfg-default-timeout-s cfg) 300)
    (tui-handle-key! ts 'left)
    (tui-handle-key! ts 'esc)
    (check-equal "esc closes the panel" (ts-settings ts) #f))

  ;;; 16b. Work is counted; a click on a first row unfolds it
  (let* ((cfg (load-config '()))
         (ts (tui-state-new cfg 80 24 #f))
         (a (vector 'assistant "" "first thought" ""))
         (c1 (make-tool-item "c1" "bash" "make test" 120 'success "1\n2\n3\n4\n5\n" #f #f))
         (c2 (make-tool-item "c2" "bash" "sed -i s/a/b/ x" 120 'error "boom\n" #t #f))
         (b (vector 'assistant "done" "second thought" ""))
         (plain (lambda () (map strip-terminal-sequences (vector->list (tui-build-transcript-lines ts 80))))))
    (vector-set! c2 11 '(("±" . "x")))
    (vector-set! c2 12 "- a\n+ b\n")
    (for-each (lambda (it) (tui-append-item! ts it)) (list (vector 'user "go" #f) a c1 c2 b))
    (set! *detail* 0)
    (set! *show-thoughts?* #f)
    (check-equal "the work before an answer is one row that counts it; what it changed stays in view"
                 (plain)
                 '("" " ┃ go" "" " ▸ 2 commands, 1 failed · 2 thoughts" "   ± x" "   - a" "   + b" "" "   done"))
    (check-equal "a click on a row that heads nothing does nothing" (tui-click-row! ts 1) #f)
    ;; the mouse: press and release in one place, on the row of the count
    (ts-content-vec-set! ts (tui-build-transcript-lines ts 80))
    (tui-handle-mouse! ts 0 6 3 #f)
    (tui-handle-mouse! ts 0 6 3 #t)
    (check-true "a click on the count unfolds the run" (flipped? (ts-flips ts) 'block a))
    (check-true "and selects nothing" (not (ts-sel-anchor ts)))
    (check-equal "each command with the end of its output, each thought as a row"
                 (plain)
                 '("" " ┃ go" "" " ▾ 2 commands, 1 failed · 2 thoughts"
                   " ▸ thought, 1 line"
                   " ✓ make test" "   … 3 lines above" "   4" "   5" ""
                   " ✗ sed -i s/a/b/ x" "   boom" "   ± x" "   - a" "   + b" ""
                   " ▸ thought, 1 line" "" "   done"))
    (check-true "the view no longer follows the end" (not (ts-follow-end? ts)))
    (tui-click-row! ts 4)
    (check-equal "a click on a thought shows it" (list-ref (plain) 4) " ▾ first thought")
    (tui-click-row! ts 5)
    (check-equal "a click on a command shows all it printed" (list-ref (plain) 6) " │ 1")
    (check-equal "the row that counts the hidden lines is a handle too"
                 (begin (tui-click-row! ts 5) (plain) (tui-click-row! ts 6) (list-ref (plain) 6))
                 " │ 1")
    (tui-click-row! ts 3)
    (check-equal "a second click on the count folds the run again" (length (plain)) 9)
    (tui-set-detail! ts 1)
    (check-true "ctrl+o shows every command and counts nothing"
                (and (member " ✓ make test" (plain)) (not (member " ▸ 2 commands, 1 failed · 2 thoughts" (plain))) #t))
    (tui-set-detail! ts 2)
    (check-true "once more, and each command is in full" (and (member " │ 5" (plain)) #t))
    (tui-set-detail! ts 0)
    (tui-set-show-thoughts! ts #t)
    (check-equal "thoughts that are shown stand where they occur, outside the count"
                 (list (list-ref (plain) 3) (list-ref (plain) 5))
                 '(" ▾ first thought" " ▸ 2 commands, 1 failed"))
    (tui-set-show-thoughts! ts #f)
    (let ((c3 (make-tool-item "c3" "bash" "sleep 9" 120 'pending "" #f (now-ms))))
      (tui-append-item! ts c3)
      (check-equal "a command that has only just started is counted and has no row: it may be over at once"
                   (car (reverse (plain))) " ▸ 1 command")
      (vector-set! c3 8 (- (now-ms) 2500))
      (check-true "once it has run for a second it has a row under the count"
                  (let ((rows (reverse (plain))))
                    (and (str-prefix? " · sleep 9" (car rows)) (str-suffix? "2s / 120s" (car rows))
                         (string=? (cadr rows) " ▸ 1 command")))))
    (let ((a (tui-build-transcript-lines ts 80))
          (b (tui-build-transcript-lines ts 80)))
      (check-true "the rows of what a run changed are drawn once and kept" (eq? (vector-ref a 5) (vector-ref b 5))))
    (tui-flash! ts "copied" 5000)
    (tui-flash! ts "spinner · dots" 5000)
    (check-equal "notes stack, the newest first"
                 (map (lambda (n) (vector-ref n 1)) (ts-flash-msg ts)) '("spinner · dots" "copied"))
    (check-equal "a note says what it is about, then the rest"
                 (strip-terminal-sequences (render-note "spinner · dots" #f 40)) "spinner dots"))
  (let* ((same (lambda (s) s))
         (left (list (vector 0 "~/dev/74k1/collar (0cc727e)" same) (vector 4 "whats your system prompt" same)
                     (vector 1 "ctx 11.6K" same) (vector 0 "1 job ↓" same)))
         (right "deepseek/deepseek-v4.1-flash · xhigh"))
    (check-true "a last line that is too narrow cuts the session's name short"
                (let ((l (format-footer-line left right " · " 98)))
                  (and (str-contains? l "whats y… · ctx 11.6K · 1 job ↓") (= (visible-width l) 98))))
    (check-true "narrower, the name goes, and the context and the jobs stay"
                (let ((l (format-footer-line left right " · " 90)))
                  (and (str-contains? l "(0cc727e) · ctx 11.6K · 1 job ↓") (not (str-contains? l "whats")))))
    (check-true "the jobs are the last to go"
                (str-contains? (format-footer-line left right " · " 60) "1 job ↓")))
  (let ((ts (tui-state-new (load-config '()) 80 24 #f)))
    (ts-jobs-set! ts (cons (now-ms) 0))
    (tui-jobs-look-now! ts)
    (check-equal "when a command ends, the jobs are looked at now and not a second later" (car (ts-jobs ts)) 0))
  (check-equal "text is as wide as the terminal" (tui-text-width 200) 200)
  (save-user-setting! "detail" "commands")
  (save-user-setting! "showThoughts" #t)
  (save-user-setting! "width" 100)
  (load-config '())
  (check-equal "config.sexp keeps how much of the work is shown" (list *detail* *show-thoughts?* *measure*) '(1 #t 100))
  (check-equal "and a measure narrows the text" (tui-text-width 200) 100)
  (save-user-setting! "detail" "quiet")
  (save-user-setting! "showThoughts" #f)
  (save-user-setting! "width" 0)
  (load-config '())
  (check-equal "no width is the terminal's" (list *detail* *show-thoughts?* *measure*) '(0 #f #f))
  (check-equal "an argument is shown as a shell would need it" (shell-word "sleep 40 && echo x") "'sleep 40 && echo x'")
  (check-equal "a plain one as it is" (shell-word "--flag=a/b.c") "--flag=a/b.c")
  (check-equal "a quote inside it survives" (shell-word "it's") "'it'\\''s'")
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
    (let ((ss (session-create! cfg #f)))
      (session-append-user! ss "hi")
      (check-equal "with no edit pending there is nothing to go back to" (vector-length (ss-prev-items-vec ss)) 0)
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
              (and (too-long-refusal? 400 "HTTP 400: {\"error\":{\"message\":\"prompt is too long: 250000 tokens > 200000 maximum\"}}")
                   (too-long-refusal? 400 "This endpoint's maximum context length is 131072 tokens.")
                   (not (too-long-refusal? 400 "messages.0.content: field required"))
                   (not (too-long-refusal? 429 "context length"))))

  ;;; 16d. The model picker: favourites, their order, when a model was last used
  (let* ((a (make-model-entry "anthropic" "fable" #f '("off" "high")))
         (b (make-model-entry "openai" "astra" #f '("off" "high")))
         (c (make-model-entry "local" "zeta" #f '("off")))
         (ids (lambda (ms) (map me-id ms)))
         (used (list (cons "local/zeta" 500) (cons "openai/astra" 100))))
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
                (let ((p (assoc "local/zeta" (models-used-read)))) (and p (> (cdr p) 1000000))))
    (let* ((cfg (load-config '()))
           (ts (tui-state-new cfg 100 30 #f))
           (mp (make-model-panel (list a b c) '() 0 "" "anthropic" "fable" #f #f #f "off" #f '() #f 'dim 'custom used))
           (row-with (lambda (text) (pair? (filter (lambda (r) (str-contains? r text))
                                                   (map strip-terminal-sequences (mp-render mp 100 40 0)))))))
      (mp-refilter! mp)
      (ts-model-panel-set! ts mp)
      (check-equal "the picker opens in your own order" (ids (mp-shown mp)) '("astra" "zeta" "fable"))
      (tui-handle-model-panel-key! ts 'tab)
      (check-equal "tab sorts by when each was last used" (ids (mp-shown mp)) '("zeta" "astra" "fable"))
      (check-equal "and stays on the model it was on" (me-id (mp-selected-model mp)) "astra")
      (tui-handle-model-panel-key! ts 'tab)
      (check-equal "then by name" (ids (mp-shown mp)) '("astra" "fable" "zeta"))
      (tui-handle-model-panel-key! ts 'tab)
      (tui-handle-model-panel-key! ts 'down)
      (tui-handle-model-panel-key! ts 'ctrl-f)
      (check-equal "ctrl+f stars the model the list is on" *favourites* '("openai/astra" "local/zeta"))
      (check-equal "and the list stays on it" (me-id (mp-selected-model mp)) "zeta")
      (tui-handle-model-panel-key! ts 'alt-up)
      (check-equal "alt+up moves it up among the favourites" *favourites* '("local/zeta" "openai/astra"))
      (check-true "a favourite shows its star and the place alt+number takes" (row-with "★ 1  zeta"))
      (check-true "the model in use says so, and the others when they were last used"
                  (and (row-with "in use") (row-with "now")
                       (row-with (fmt-ago (- (now-epoch) 500)))))
      (check-equal "a key that is alt and a digit is a place among the favourites" (map alt-digit '(alt-1 alt-9 alt-0 alt-up tab)) '(1 9 #f #f #f))
      (tui-handle-model-panel-key! ts 'alt-2)
      (check-equal "alt+2 takes the second favourite and closes the list"
                   (list (cfg-provider cfg) (cfg-model cfg) (ts-model-panel ts)) '("openai" "astra" #f)))
    (favourites-set! '()))

  ;;; 17. The tags style, and rows that are drawn once
  (set-style! 'tags)
  (let* ((cfg (load-config '()))
         (ts (tui-state-new cfg 80 24 #f)))
    (receive (dock _r cur-c) (tui-render-dock ts 80 24 0)
      (check-true "in the tags style the prompt is marked USR"
                  (str-prefix? " USR " (strip-terminal-sequences (cadr dock))))
      (check-equal "and text starts after a gutter of five" cur-c 5)))
  (let ((ok (make-tool-item "c" "bash" "make" 120 'success "done\n" #f #f))
        (bad (make-tool-item "c" "bash" "make" 120 'error "boom\n" #t #f)))
    (vector-set! ok 11 '(("+" . "Makefile")))
    (check-equal "a command that worked is tagged OK, and its change MOD"
                 (map strip-terminal-sequences (cdr (tool-rows ok 'preview)))
                 '("  OK make" "     done" " MOD + Makefile"))
    (check-true "a failure is tagged ERR"
                (str-prefix? " ERR make" (strip-terminal-sequences (cadr (tool-rows bad 'preview))))))
  (check-equal "an answer starts in the same column"
               (map strip-terminal-sequences (render-markdown "hi" 60 (gutter-width)))
               '("     hi"))
  (set-style! 'rail)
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
    (set-environment-variable! "COLLAR_SESSION" session)
    (set-environment-variable! "COLLAR_UI" "0")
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
        (fd-close! (vector-ref proc 1))))))

(printf "\nTests completed: ~A passed, ~A failed\n" *tests-passed* *tests-failed*)
(exit (if (= *tests-failed* 0) 0 1))
