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

(include "collar.scm")

;; Keep the heap elastic. CHICKEN_main parses the real arguments after this,
;; so an explicit -:hf setting still wins.
(foreign-declare "
static void __attribute__((constructor)) collar_heap_reserve(void) {
    static char *args[] = {\"collar\", \"-:hf1m\", NULL};
    C_word heap, stack, symbols;
    CHICKEN_parse_command_line(2, args, &heap, &stack, &symbols);
}")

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
    "      --provider <name>    anthropic | gemini | grok | openrouter | codex | claude-code | openai | <custom>\n"
    "      --thinking <level>   a level the model has; /thinking lists them\n"
    "      --base-url <url>\n"
    "      --budget <usd>       stop before dispatching a turn once session spend reaches <usd>\n"
    "      --leash <mode>       off | vault-shield | workspace (Linux Landlock sandbox)\n"
    "  -s, --shell <name>       the one tool (default bash)\n"
    "      --session <dir>      use this directory as the session\n"
    "      --spinner <name|random>, --label <text|random>, --no-nsfw\n"
    "  -v, --version\n"
    "  -h, --help\n\n"
    "exit status: 0 answered, 1 failed, 2 invalid arguments.  See collar(1).\n")))

(define (collar-main args)
  (let ((cmd (and (pair? args) (car args))))
    (cond
      ((member cmd '("-v" "--version"))
       (display (string-append "collar " *collar-version* "\n"))
       0)
      ((member cmd '("-h" "--help")) (collar-usage) 0)
      ((equal? cmd "_inert-tool") (claude-inert-tool-main (cdr args)))
      ((equal? cmd "_claude-relay") (claude-relay-main (cdr args)))
      ((equal? cmd "_prices") (prices-main))
      ((equal? cmd "_codex-usage") (codex-usage-main))
      ((equal? args '("_rpc")) (rpc-serve!))
      ((equal? cmd "sessions") (sessions-main (cdr args)))
      ((equal? cmd "rpc") (rpc-main (cdr args)))
      ((equal? cmd "bg") (bg-main (cdr args)))
      ((equal? cmd "send") (send-main (cdr args)))
      ((equal? cmd "jobs") (jobs-main (cdr args)))
      ((equal? cmd "wait") (wait-main (cdr args)))
      ((equal? cmd "kill") (kill-main (cdr args)))
      ((equal? cmd "name") (name-main (cdr args)))
      ((equal? cmd "secret") (secret-main (cdr args)))
      ((member cmd '("ask" "askpass")) (prompt-main cmd (cdr args)))
      ((equal? cmd "goal") (goal-main (cdr args)))
      ((and cmd (not (str-prefix? "-" cmd)))
       (fprintf (current-error-port) "collar: unknown command: ~A. See collar --help.\n" cmd)
       2)
      (else
       (let* ((cfg (load-config args))
              (piped (and (stdin-piped?) (read-all-stdin)))
              (piped (and piped (> (string-length (str-trim piped)) 0) piped))
              (p (cfg-print-prompt cfg))
              (prompt (cond ((and p piped) (string-append p "\n\n" piped))
                            (p p)
                            (else piped))))
         ;; Resolve an explicit selector before entering raw mode.
         (when (string? (cfg-resume cfg))
           (let* ((which (cfg-resume cfg)) (dir (session-find which)))
             (unless (string? dir)
               (fprintf (current-error-port) "collar: ~A\n" (session-match-error dir which))
               (exit 2))
             (cfg-resume-set! cfg dir)))
         (if prompt
             (begin
               (for-each (lambda (p) (fprintf (current-error-port) "collar: ~a\n" p)) *config-problems*)
               (agent-run-headless! cfg prompt))
             (tui-main cfg)))))))

(exit (collar-main (command-line-arguments)))
