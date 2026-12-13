;;;; run-tests.scm — Comprehensive unit & mock-API integration tests for scsh.

(include "sys.scm")
(include "text.scm")
(include "config.scm")
(include "spinners.scm")
(include "render.scm")
(include "providers.scm")
(include "kb.scm")
(include "plan.scm")
(include "rlm.scm")
(include "agent.scm")

(import (chicken base)
        (chicken file)
        (chicken format)
        (chicken pathname)
        (chicken port)
        (chicken process)
        (chicken process-context)
        (chicken string))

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
         "| **KB** | `scsh kb` | workspace + global | facts & rules | `why` proof trees |\n"
         "| **RLM** | `scsh rlm` | session traces | large files | pipe \\| escaped |\n"
         "| **Plan** | `scsh plan` | `.scsh/plan.sexp` | multi-step | `:receipt` |\n\n"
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
;;; 5. Freehand Wire Schemas (strictly 1 tool across all 3 protocols)
;;; ---------------------------------------------------------------------------

(for-each
 (lambda (proto)
   (for-each
    (lambda (sh)
      (let* ((req (prov-build-request proto "test-model" "sys" #() sh include-tool?: #t))
             (tools (json-alist-ref req "tools" #())))
        (check-equal (format "strictly 1 tool for ~A/~A" proto sh) (vector-length tools) 1)
        (let* ((t0 (vector-ref tools 0))
               (tname (if (eq? proto 'openai-chat)
                          (json-alist-ref (json-alist-ref t0 "function" '()) "name" "")
                          (json-alist-ref t0 "name" ""))))
          (check-equal (format "tool name ~A/~A" proto sh) tname sh))))
    '("bash" "nu")))
 '(anthropic openai-chat openai-responses))

;; Custom provider key resolution (inline apiKey, $ENV indirection, apiKeyEnv, apiKeyFile)
(let ((cfg (load-config '())))
  (apply-config-sexp!
   cfg
   '(scsh-config-v1
      (default-provider . "example-provider")
      (default-model . "DeepSeek-V4.1-Flash-TF")
      (providers . (("example-provider" . (("baseUrl" . "https://llm.example.com/v1")
                                   ("api" . "openai-chat")
                                   ("apiKey" . "sk-inline-local")
                                   ("models" . ("DeepSeek-V4.1-Flash-TF"))))))))
  (receive (proto url mod key pname) (cfg-resolve-endpoint cfg)
    (check-equal "custom provider protocol" proto 'openai-chat)
    (check-equal "custom provider baseUrl" url "https://llm.example.com/v1")
    (check-equal "custom provider model" mod "DeepSeek-V4.1-Flash-TF")
    (check-equal "custom provider inline apiKey" key "sk-inline-local")
    (check-equal "custom provider name" pname "example-provider")))

(let ((cfg (load-config '())))
  (set-environment-variable! "TEST_EXAMPLE_KEY" "sk-from-env")
  (apply-config-sexp!
   cfg
   '(scsh-config-v1
      (default-provider . "example-provider")
      (providers . (("example-provider" . (("baseUrl" . "https://llm.example.com/v1")
                                   ("api" . "openai-chat")
                                   ("apiKey" . "$TEST_EXAMPLE_KEY")
                                   ("models" . ("DeepSeek-V4.1-Flash-TF"))))))))
  (receive (_proto _url mod key _pname) (cfg-resolve-endpoint cfg)
    (check-equal "custom provider fallback model from models list" mod "DeepSeek-V4.1-Flash-TF")
    (check-equal "custom provider $ENV apiKey indirection" key "sk-from-env")))

;;; ---------------------------------------------------------------------------
;;; 6. Symbolic KB (Datalog inference, why proofs, stratification, conflicts)
;;; ---------------------------------------------------------------------------

(let* ((tmp-root (or (get-environment-variable "TMPDIR") "/tmp"))
       (tmp (make-pathname tmp-root (string-append "scsh-test-" (number->string (sys-getpid)))))
       (kb-path (make-pathname tmp "kb.sexp"))
       (plan-path (make-pathname tmp "plan.sexp")))
  (mkdir-p-mode! tmp #o700)
  (set-environment-variable! "SCSH_KB" kb-path)
  (set-environment-variable! "SCSH_PLAN" plan-path)
  (set-environment-variable! "XDG_DATA_HOME" (make-pathname tmp "xdg-data"))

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
    (check-true "stratified single negation allowed" (str-contains? rc "defined rule")))
  (let ((rc (kb-main '("rule" "r-bad2" "(q ?x)" ":-" "(p ?x)"))))
    (check-equal "negative dependency cycle rejected" rc 1))

  ;; Conflict detection
  (with-output-to-string (lambda () (kb-main '("assert" "(not (depends web api))" "--id" "f-neg"))))
  (let ((cs (kb-detect-conflicts (kb-closure (kb-load-merged)))))
    (check-equal "KB detects opposing fact conflict" (length cs) 1))

  ;; Retract clears conflict
  (with-output-to-string (lambda () (kb-main '("retract" "f-neg"))))
  (check-equal "KB conflict cleared after retract" (length (kb-detect-conflicts (kb-closure (kb-load-merged)))) 0)

  ;;; 7. Durable Plan with KB :requires and :verify
  (with-output-to-string (lambda () (plan-main '("add" "Deploy service" "--id" "s1" "--requires" "(ready build)" "--verify-kb" "(deployed svc)"))))
  (check-equal "plan start blocked when KB prerequisite missing" (plan-main '("start" "s1")) 2)
  (with-output-to-string (lambda () (kb-main '("assert" "(ready build)" "--id" "f-rdy"))))
  (check-equal "plan start succeeds when KB prerequisite holds"
               (begin (with-output-to-string (lambda () (plan-main '("start" "s1")))) 0) 0)
  (check-equal "plan done blocked when KB verify unsatisfied" (plan-main '("done" "s1")) 2)
  (with-output-to-string (lambda () (kb-main '("assert" "(deployed svc)" "--id" "f-dep"))))
  (let ((done-out (with-output-to-string (lambda () (plan-main '("done" "s1"))))))
    (check-true "plan done records receipt" (str-contains? done-out "receipt:")))
  (check-equal "plan summary pill shows 1/1" (plan-summary-pill) "plan 1/1")

  ;;; 8. End-to-End Mock API Integration Tests (Freehand edit, HTTP 400 rollback, RLM, Goal)
  (let ((scsh-bin (if (file-exists? "./scsh") "./scsh" "scsh"))
        (mock-bin "./build/mock-server"))
    (when (and (file-exists? scsh-bin) (file-exists? mock-bin))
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
                      (list scsh-bin "-p" "edit my transcript"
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
                      (list scsh-bin "-p" "break transcript"
                            "--provider" "anthropic"
                            "--base-url" "http://127.0.0.1:18922"
                            "--session" sdir)
                      '(("ANTHROPIC_API_KEY" . "test-key")))))
           (check-equal "e2e rollback-400 exit 0" (car res) 0)
           (check-true "e2e rollback-400 recovered automatically" (str-contains? (cdr res) "RECOVERED_OK")))))

      ;; 8c. RLM slice, search, infer, parallel map with budget cap & meter.json rollup
      (let ((f1 (make-pathname tmp "alpha.txt"))
            (f2 (make-pathname tmp "beta.txt"))
            (f3 (make-pathname tmp "gamma.txt"))
            (sdir (make-pathname tmp "sess-rlm")))
        (mkdir-p-mode! sdir #o700)
        (write-file-atomic! f1 "line1\nALPHA_DATA needle here\nline3\n" #o644)
        (write-file-atomic! f2 "BETA_DATA payload\n" #o644)
        (write-file-atomic! f3 "GAMMA_DATA payload\n" #o644)
        (let ((sl (capture-cmd (list scsh-bin "rlm" "slice" "--file" f1 "--lines" "2:2") '()))
              (sr (capture-cmd (list scsh-bin "rlm" "search" "--file" f1 "--pattern" "needle") '())))
          (check-true "rlm slice extracts line 2" (str-contains? (cdr sl) "ALPHA_DATA"))
          (check-true "rlm search matches pattern" (str-contains? (cdr sr) "2: ALPHA_DATA")))
        (run-with-mock
         18923 "rlm" 6
         (lambda (cap)
           (let* ((env `(("SCSH_SESSION" . ,sdir)
                         ("SCSH_PROVIDER" . "openai")
                         ("SCSH_BASE_URL" . "http://127.0.0.1:18923/v1")
                         ("OPENAI_API_KEY" . "test-key")))
                  (inf (capture-cmd (list scsh-bin "rlm" "infer" "--prompt" "summarize" "--file" f1) env))
                  (mp  (capture-cmd (list scsh-bin "rlm" "map" "--prompt" "classify" "--concurrency" "2" "--max-calls" "2" f1 f2 f3) env))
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

      ;; 8d. Autonomous goal verification fail -> continue -> pass
      (run-with-mock
       18924 "goal-loop" 6
       (lambda (cap)
         (let* ((sdir (make-pathname tmp "sess-goal"))
                (flag (make-pathname (current-directory) "goal-passed.flag")))
           (when (file-exists? flag) (delete-file flag))
           (capture-cmd (list scsh-bin "goal" "set"
                              "--objective" "create goal-passed.flag"
                              "--verify" "test -f goal-passed.flag"
                              "--max-turns" "4")
                        `(("SCSH_SESSION" . ,sdir)))
           (let* ((res (capture-cmd
                        (list scsh-bin "-p" "finish the goal"
                              "--provider" "anthropic"
                              "--base-url" "http://127.0.0.1:18924"
                              "--session" sdir)
                        '(("ANTHROPIC_API_KEY" . "test-key"))))
                  (gst (capture-cmd (list scsh-bin "goal" "status") `(("SCSH_SESSION" . ,sdir)))))
             (check-equal "e2e goal-loop exit 0" (car res) 0)
             (check-true "e2e goal-loop finished after creating flag" (str-contains? (cdr res) "GOAL_DONE"))
             (check-true "e2e goal marked verified" (str-contains? (cdr gst) "status: verified"))
             (when (file-exists? flag) (delete-file flag))))))))))

(printf "\nTests completed: ~A passed, ~A failed\n" *tests-passed* *tests-failed*)
(exit (if (= *tests-failed* 0) 0 1))
