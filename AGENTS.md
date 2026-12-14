# AGENTS.md — collar

`collar` is a minimal, native-compiled **CHICKEN Scheme 5** fullscreen TUI coding agent harness implementing the Freehand single-shell architecture (strictly one shell tool, mutable native `transcript.json`, per-turn resource meter) with programs that ride on that one shell (`kb`, `rlm`, `bg`/`jobs`/`wait`/`kill`) and one that stands around the loop (`goal`).

## Architecture & Module Layout

All modules are whole-program `include`d from [src/main.scm](src/main.scm) into a single static native ELF binary (`csc -O3 -d0 -no-trace -static`) linking only `libc`, `libm`, and `libdl`:

- `src/sys.scm` — Audited POSIX/TTY/poll(2)/process-group/`SIGWINCH`/wcwidth/SHA-256/loopback-socket C FFI, the detached-job supervisor.
- `src/text.scm` — Zero-egg list/hash helpers, UTF-8, `visible-width`, ANSI/SGR slicing & wrapping, Base64/Base64url, URL encoding, RFC 8259 JSON parser/encoder.
- `src/config.scm` — Layered S-expression config (Nix `COLLAR_DECLARED_CONFIG` → `~/.config/collar/config.sexp` → env → CLI), lazy secret loading, lazy `AGENTS.md` discovery, the shell collar was started from, the system prompt (Freehand's runtime description, then voice and craft).
- `src/auth.scm` — `/login` & `/logout` credential store (`0600` `~/.local/state/collar/auth.sexp`), PKCE OAuth (`openrouter`, `codex`), `claude` CLI auth (`claude-code`), token refresh, and live model catalog discovery.
- `src/spinners_data.h` / `src/spinners.scm` — Read-only C static tables for all 109 spinners and 573 thinking labels (0ms boot cost).
- `src/render.scm` — the `snqn` (rail) and tags palettes, thinking slider, Markdown renderer (`lines` fenced code blocks, aligned box tables), OSC-8 clean-copy markers & cell-aware table selection.
- `src/providers.scm` — Lazy non-blocking `curl -sS -N` SSE client (`0600` `-K` headers, zero keys in `argv`) for Anthropic Messages, OpenAI Chat/OpenRouter, OpenAI Responses, Codex Responses, and Claude Code CLI relay; strictly 1 tool schema.
- `src/kb.scm` — `collar kb` stratified Horn/Datalog symbolic KB (`.collar/kb.sexp`).
- `src/goal.scm` — `collar goal`: runs collar until a check command passes, as a loop around the harness and not a mode inside it.
- `src/rlm.scm` — `collar rlm` bounded recursive `slice`/`search`/`infer`/`map`/`trace`.
- `src/jobs.scm` — `collar bg` / `jobs` / `wait` / `kill`: detached commands as directories under `~/.local/state/collar/jobs/`, no daemon.
- `src/secret.scm` — `collar secret NAME`: a request the TUI answers with a masked prompt; storage (`0600`), and redaction of the value from command output.
- `src/images.scm` — which files are images, their dimensions, and the image block each provider wants.
- `src/changes.scm` — the `jj` / `git` commands that snapshot the working copy and diff two snapshots (what a command changed).
- `src/agent.scm` — Singular shell executor, mutable native `transcript.json` with atomic write & HTTP 400 rollback, the start-over from a pointer to the full record when a provider refuses the conversation as too long, `[harness]` meter, sessions (`meta.json`, `collar sessions`, `-c`), headless `-p` loop with `--json` events.
- `src/tui.scm` — Fullscreen alt-screen `poll(2)` TUI, synchronized row-diff painter, the transcript (work counted in one row, unfolded by a click; rows drawn once and kept), SGR mouse auto-copy, notes at the bottom right, rail editor, steering/follow-up queues, `!` / `!!` shell mode, `/` command completion, run metrics, `/models` & `/thinking` panels, `/settings`, `/login`, `/resume`.

## Hard Invariants

1. **Zero external CHICKEN eggs**: Use only CHICKEN 5 core units and standard POSIX C FFI. Keep `Makefile` and `nix/collar.nix` dependency-free.
2. **Cold startup (~3–5ms)**: Never spawn subprocesses, make network calls, read secret files, read `auth.sexp`, or scan `AGENTS.md` before frame 0 paints.
3. **Freehand purity**: Expose strictly **one** shell tool (the shell collar was started from, swappable via `--shell`) to the LLM. Anything else the model can do is a program on that shell (`collar kb`, `collar bg`, ...), never a second tool. Do not add MCP client machinery, a skill framework, or harness mode states.
4. **OpenBSD/IBM engineering discipline**: Check every syscall return value, bound buffers, fail closed on malformed inputs, never pass secrets on command lines or into the Nix store, write state/secrets atomically with `0600` inside `0700` dirs, prefer flat simple code (YAGNI).
5. **TTY safety**: Any fatal path in interactive mode must restore raw termios and leave alt-screen before printing diagnostics.

6. **Unix behaviour**: with a prompt (`-p` or stdin) `collar` is a filter: the answer on stdout, diagnostics on stderr, a meaningful exit status, `--json` for one object per line. Subcommands are quiet on success and print only what a pipe needs. `man/collar.1` documents the whole interface; change it with the code.
7. **Purpose**: every cell on screen answers a question the operator has. No frames, no flash for a state that is already visible. The deliberate exceptions are the user's own: the spinners and labels, the moving thinking slider, and the mark (collar, leash and name) that an empty session shows.

## Build, Test & Verify

Build with Nix. Nothing is ever built into the top directory: no `collar`, no `collar.link`.

```bash
nix build path:.                            # the package: result/bin/collar
nix flake check -L path:.                   # evaluation, secret guards, unit + mock-API tests, PTY smoke, startup bench
nix develop path:. -c make test             # the same tests in the dev shell; products go to build/
```

## VCS (`jj`)

This repository is a colocated Jujutsu (`jj`) + git repository:
- Always use `jj` (never run mutating `git` commands like `git commit` or `git checkout`).
- Prefix mutating `jj` commands with `JJ_EDITOR=false`.
- Use Conventional Commits (`feat:`, `fix:`, `docs:`, `refactor:`, `test:`).
- Do not push or move bookmarks unless explicitly requested.
