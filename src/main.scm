;;;; main.scm — scsh whole-program entry point & fast subcommand router.
;;;;
;;;; Compiles all 11 flat modules into a single optimized CHICKEN 5 native ELF
;;;; binary with zero external egg dependencies and minimal cold-start overhead.

(include "sys.scm")
(include "text.scm")
(include "config.scm")
(include "auth.scm")
(include "spinners.scm")
(include "render.scm")
(include "providers.scm")
(include "kb.scm")
(include "plan.scm")
(include "rlm.scm")
(include "agent.scm")
(include "tui.scm")

(define (scsh-usage)
  (display
   (string-append
    "scsh " *scsh-version* " — minimal single-shell Scheme TUI agent harness\n\n"
    "Usage:\n"
    "  scsh [options]                 Launch fullscreen TUI\n"
    "  scsh -p '<prompt>' [options]   Headless single-shell Freehand run\n"
    "  scsh kb <subcmd> ...           Symbolic S-exp KB (assert/retract/rule/query/why/conflicts/note/dump)\n"
    "  scsh rlm <subcmd> ...          Recursive Language Model (slice/search/infer/map/trace)\n"
    "  scsh plan <subcmd> ...         Durable workspace plan (add/start/done/show/clear)\n"
    "  scsh goal <subcmd> ...         Verification-gated autonomous goal (set/status/clear)\n\n"
    "Options:\n"
    "  -s, --shell <name>             Singular shell tool (default: bash; e.g. nu, zsh, sh)\n"
    "  -m, --model <id>               Model identifier\n"
    "      --provider <name>          anthropic | openrouter | codex | claude-code | openai | <custom>\n"
    "      --thinking <level>         off | minimal | low | medium | high | xhigh | max\n"
    "      --base-url <url>           Override API base URL\n"
    "      --spinner <name|random>    Working spinner (all 109 pi-agent spinners)\n"
    "      --label <text|random>      Working label\n"
    "      --no-nsfw                  Restrict thinking labels to SFW pool\n"
    "      --session <dir>            Explicit session directory\n"
    "  -p, --print <prompt>           Run headlessly and print final response\n"
    "  -v, --version                  Print version\n"
    "  -h, --help                     Show this help\n")))

(define (scsh-main args)
  (cond
    ((and (pair? args) (or (string=? (car args) "-v") (string=? (car args) "--version")))
     (display (string-append "scsh " *scsh-version* "\n"))
     0)
    ((and (pair? args) (or (string=? (car args) "-h") (string=? (car args) "--help")))
     (scsh-usage)
     0)
    ((and (pair? args) (string=? (car args) "_inert-tool"))
     (claude-inert-tool-main (cdr args)))
    ((and (pair? args) (string=? (car args) "_claude-relay"))
     (claude-relay-main (cdr args)))
    ((and (pair? args) (string=? (car args) "kb"))
     (kb-main (cdr args)))
    ((and (pair? args) (string=? (car args) "plan"))
     (plan-main (cdr args)))
    ((and (pair? args) (string=? (car args) "goal"))
     (goal-main (cdr args)))
    ((and (pair? args) (string=? (car args) "rlm"))
     (let ((cfg (load-config '())))
       (rlm-main cfg (cdr args))))
    (else
     (let ((cfg (load-config args)))
       (if (cfg-print-prompt cfg)
           (agent-run-headless! cfg (cfg-print-prompt cfg))
           (tui-main cfg))))))

(exit (scsh-main (command-line-arguments)))
