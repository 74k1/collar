;;;; main.scm — collar whole-program entry point & fast subcommand router.
;;;;
;;;; Compiles all flat modules into a single optimized CHICKEN 5 native ELF
;;;; binary with zero external egg dependencies and minimal cold-start overhead.

;; The Makefile compiles with -explicit-use, so the interpreter units (eval,
;; expand, modules, chicken-syntax) are neither linked nor initialised at
;; startup; collar never calls eval. That flag also drops csc's default
;; imports, which these two forms restore at compile time only.
(declare (uses library))
(import-syntax scheme (chicken base) (chicken syntax))

(include "sys.scm")
;; Keep the heap elastic. CHICKEN_main parses the real arguments after this,
;; so an explicit -:hf setting still wins.
(foreign-declare "
static void __attribute__((constructor)) collar_heap_reserve(void) {
    static char *args[] = {\"collar\", \"-:hf1m\", NULL};
    C_word heap, stack, symbols;
    CHICKEN_parse_command_line(2, args, &heap, &stack, &symbols);
}")

(include "text.scm")
(include "config.scm")
(include "auth.scm")
(include "prices.scm")
(include "spinners.scm")
(include "render.scm")
(include "providers.scm")
(include "jobs.scm")
(include "usage.scm")
(include "changes.scm")
(include "images.scm")
(include "secret.scm")
(include "agent.scm")
(include "goal.scm")
(include "vt.scm")
(include "drawings.scm")
(include "transcript.scm")
(include "editor.scm")
(include "vim.scm")
(include "completion.scm")
(include "panels.scm")
(include "find.scm")
(include "voice.scm")
(include "settings.scm")
(include "commands.scm")
(include "tui.scm")
(include "rpc.scm")

(define (collar-usage)
  (display
   (string-append
    "collar " *collar-version* " - one shell, the model's own memory, and a meter\n\n"
    "usage: collar [options]                  fullscreen, when stdin and stdout are a terminal\n"
    "       collar [options] -p <prompt>      run once: the answer on stdout, nothing else\n"
    "       <command> | collar [-p <prompt>]  stdin is the prompt, or is appended to it\n"
    "       collar sessions [--json]          id, age, turns, name, cwd; newest first\n"
    "       collar rpc start [prompt]         start a managed session and print its id\n"
    "       collar rpc <id> <command>         status, answer, send text, model provider/model, interrupt, stop\n"
    "       collar bg [-i] [-a] [-m note] cmd start a job (-i: accept input, -a: wake after the run)\n"
    "       collar send <n>                   send standard input to a job started with -i\n"
    "       collar jobs [-a] [--json]         number, state, time, command\n"
    "       collar wait [-t sec] [-m text] [n...]  wait for all exits or the first log with text\n"
    "       collar kill [-s signal] <n...>    signal a job and everything it started\n"
    "       collar name <words>               name this session after its task\n"
    "       collar ask question [option...]   ask for a choice or a written answer\n"
    "       collar secret NAME [why]          ask you for a value the model will not see\n"
    "       collar askpass [prompt]           one-shot password prompt (SUDO_ASKPASS / SSH_ASKPASS)\n"
    "       collar goal [-n attempts] <check> [options] -p <prompt>\n"
    "                                         run collar until the check passes\n\n"
    "  -p, --print <prompt>     run headless\n"
    "      --json               with a prompt: one JSON object per event (pipe it to jq)\n"
    "      --ephemeral          delete the session directory when the headless run exits\n"
    "      --no-tools           omit the shell tool for a single-turn completion\n"
    "  -c, --continue [id]      continue the latest session of this directory, or <id>\n"
    "      --resume [id]        the same; fullscreen and without an id it asks which\n"
    "  -m, --model <id>\n"
    "      --provider <name>    anthropic | gemini | openrouter | codex | claude-code | openai | <custom>\n"
    "      --thinking <level>   a level the model has; /thinking lists them\n"
    "      --base-url <url>\n"
    "      --budget <usd>       stop before dispatching a turn once session spend reaches <usd>\n"
    "      --leash <mode>       off | vault-shield | workspace (Linux Landlock sandbox)\n"
    "  -s, --shell <name>       the one tool (default bash)\n"
    "      --session <dir>      use this directory as the session\n"
    "      --spinner <name|random>, --label <text|random>, --no-nsfw\n"
    "  -v, --version\n"
    "  -h, --help\n\n"
    "exit status: 0 answered, 1 failed.  See collar(1).\n")))

(define (collar-main args)
  (cond
    ((and (pair? args) (or (string=? (car args) "-v") (string=? (car args) "--version")))
     (display (string-append "collar " *collar-version* "\n"))
     0)
    ((and (pair? args) (or (string=? (car args) "-h") (string=? (car args) "--help")))
     (collar-usage)
     0)
    ((and (pair? args) (string=? (car args) "_inert-tool"))
     (claude-inert-tool-main (cdr args)))
    ((and (pair? args) (string=? (car args) "_claude-relay"))
     (claude-relay-main (cdr args)))
    ((and (pair? args) (string=? (car args) "_prices"))
     (prices-main))
    ((and (pair? args) (string=? (car args) "_codex-usage"))
     (codex-usage-main))
    ((and (pair? args) (string=? (car args) "sessions"))
     (sessions-main (cdr args)))
    ((equal? args '("_rpc")) (rpc-serve!))
    ((and (pair? args) (string=? (car args) "rpc")) (rpc-main (cdr args)))
    ((and (pair? args) (string=? (car args) "bg"))
     (bg-main (cdr args)))
    ((and (pair? args) (string=? (car args) "send"))
     (send-main (cdr args)))
    ((and (pair? args) (string=? (car args) "jobs"))
     (jobs-main (cdr args)))
    ((and (pair? args) (string=? (car args) "wait"))
     (wait-main (cdr args)))
    ((and (pair? args) (string=? (car args) "kill"))
     (kill-main (cdr args)))
    ((and (pair? args) (string=? (car args) "name"))
     (name-main (cdr args)))
    ((and (pair? args) (string=? (car args) "secret"))
     (secret-main (cdr args)))
    ((and (pair? args) (member (car args) '("ask" "askpass")))
     (prompt-main (car args) (cdr args)))
    ((and (pair? args) (string=? (car args) "goal"))
     (goal-main (cdr args)))
    ((and (pair? args) (not (str-prefix? "-" (car args))))
     (fprintf (current-error-port) "collar: unknown command: ~A. See collar --help.\n" (car args))
     2)
    (else
     ;; A prompt can come from -p, from stdin, or both (stdin is appended: `git diff | h -p review`).
     ;; With a prompt we run once and print the answer; without one we need a terminal.
     (let* ((cfg (load-config args))
            (piped (and (stdin-piped?) (read-all-stdin)))
            (piped (and piped (> (string-length (str-trim piped)) 0) piped))
            (p (cfg-print-prompt cfg))
            (prompt (cond ((and p piped) (string-append p "\n\n" piped))
                          (p p)
                          (else piped))))
       (if prompt
           (begin
             (for-each (lambda (p) (fprintf (current-error-port) "collar: ~a\n" p)) *config-problems*)
             (agent-run-headless! cfg prompt))
           (tui-main cfg))))))

(exit (collar-main (command-line-arguments)))
