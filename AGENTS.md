# AGENTS.md — collar

`collar` is a minimal, native-compiled **CHICKEN Scheme 5** fullscreen TUI coding agent harness implementing the Freehand single-shell architecture (strictly one shell tool, mutable native `transcript.json`, per-turn resource meter) with programs that ride on that one shell (`secret`, `askpass`, `name`, `bg`/`jobs`/`wait`/`kill`) and one that stands around the loop (`goal`).

## Architecture & Module Layout

The program and tests share the include order in [src/collar.scm](src/collar.scm). The build compiles [src/main.scm](src/main.scm) into a single static native ELF binary (`csc -block -inline -specialize -d0 -no-trace`, linked `-static-pie`; do not add `-O3`, see [Makefile](Makefile)):

- `src/sys.scm` — Audited POSIX/TTY/poll(2)/process-group/`SIGWINCH`/wcwidth/SHA-256/loopback-socket/FIFO/Landlock C FFI, the detached-job supervisor, and async-signal-safe VT restoration.
- `src/bytes.h` — Text kept outside the Scheme heap: the encoded transcript, JSON strings, terminal-safe text, and the offset index of `tree.jsonl`.
- `src/text.scm` — Zero-egg list/hash helpers, UTF-8, `visible-width`, ANSI/SGR + OSC-8 hyperlink slicing & wrapping, Base64/Base64url, URL encoding, RFC 8259 JSON parser/encoder.
- `src/config.scm` — Layered S-expression config (Nix `COLLAR_DECLARED_CONFIG` → `~/.config/collar/config.sexp` → env → CLI), lazy in-memory secret loading (never exported into child env), lazy `AGENTS.md` discovery, budget/leash/VT settings, the shell collar was started from, and the Freehand system prompt.
- `src/auth.scm` — `/login` & `/logout` credential store (`0600` `~/.local/state/collar/auth.sexp`), PKCE OAuth (`openrouter`, `codex`), `claude` CLI auth (`claude-code`), token refresh, and live model catalog discovery.
- `src/prices.scm` — What a call costs: the cost the provider reports, else OpenRouter's public price list, fetched once a day by a child process.
- `src/spinners_data.h` / `src/spinners.scm` — Read-only C static tables for all 109 spinners and the thinking labels (0ms boot cost).
- `src/render.scm` — Explicit Base16 16-slot palettes (with Stylix `base16` support), clean ANSI-16 `terminal` mode, btop-style transparent vs. theme background toggle, thinking slider, Markdown renderer (`lines` fenced code blocks, aligned box tables, OSC-8 clickable links), clean-copy markers & cell-aware table selection.
- `src/providers.scm` — Request formats, stream state, SSE and WebSocket clients, retry policy.
- `src/gemini.scm` — Gemini GenerateContent parts, signatures and streamed calls.
- `src/claude-code.scm` — Claude Code CLI process, transcript conversion, event handling and tool inventory.
- `src/claude-relay.scm` — Loopback HTTP relay, history substitution and usage credit checks.
- `src/goal.scm` — `collar goal`: runs collar until a check command passes, as a loop around the harness and not a mode inside it.
- `src/jobs.scm` — `collar bg` / `jobs` / `wait` / `kill`: detached commands as directories under `~/.local/state/collar/jobs/`, no daemon.
- `src/usage.scm` — `/usage`: what each provider reports about plan and credit use (the `claude` CLI's own `/usage`, the `codex` CLI's app server, OpenRouter `GET /key`).
- `src/secret.scm` — `collar secret NAME` (session secrets, `0600`), `collar askpass` (one-shot `0600` FIFO prompt for `SUDO_ASKPASS` / `SSH_ASKPASS`), and the outbound egress secret scanner & redactor.
- `src/images.scm` — which files are images, their dimensions, and the image block each provider wants.
- `src/changes.scm` — Zero-GPG, zero-`jj`-mutation read-only Git object-store overlay snapshots and working-tree restores.
- `src/agent.scm` — Singular shell executor (with optional Landlock `--leash` and stripped API env), mutable native `transcript.json` with atomic write & HTTP 400 rollback, start-over from a pointer on context overflow, `[harness]` meter with optional cost budget, `COLLAR_COST_FILE` child cost roll-up, sessions (`meta.json`, `collar sessions`, `-c`), headless `-p` loop (`--json`, `--ephemeral`, `--no-tools`).
- `src/tree.scm` — Session history (`tree.jsonl`), branch selection, transcript recovery and forks.
- `src/vt.scm` — Terminal control sequences, verified clipboard + OSC 52, Kitty inline images, OSC-8/7/9;4/22/777/99, 1-line adaptive footer, and incremental VT/CSI/Kitty/SGR-mouse/bracketed-paste input parser.
- `src/drawings.scm` — LaTeX and Mermaid in answers, drawn by programs on `PATH` (RaTeX, `pele-svg`, `resvg`; `utftex`, `mermaid-ascii` as text) while the answer arrives.
- `src/transcript.scm` — Transcript display items, gutter, 3-stage `Ctrl+O` commands, inline dimmed `~` thoughts, and joined collapse.
- `src/editor.scm` — Multiline `┃` rail prompt editor, history, Tab path completion, paste & image pills, and external `$EDITOR`.
- `src/vim.scm` — vi keys in the prompt (setting `vimKeys`).
- `src/completion.scm` — Tab in shell mode: an interactive bash completes the line with its own readline, beside the event loop.
- `src/panels.scm` — Filterable choice lists, `/models`, `/thinking`, `/resume`, `/tree`, `/jobs`, and `/usage` docks, and background job wakes.
- `src/find.scm` — Ctrl+F: find text in the rows of the transcript.
- `src/settings.scm` — `/settings` tabs (Appearance, Transcript, Terminal, Agent & Safety, Providers) and `askpass` / secret / egress-gate docks.
- `src/commands.scm` — Transcript rebuild, run stats, shell mode, slash command table & handlers, and TUI agent-turn orchestration.
- `src/tui.scm` — Fullscreen alt-screen `tui-state`, frame layout, `*row-cache*` synchronized row-diff painter with btop-style transparent/theme bg, mouse & keyboard dispatch, and main `poll(2)` event loop.

## Hard Invariants

1. **Zero external CHICKEN eggs**: Use only CHICKEN 5 core units and standard POSIX C FFI. Keep `Makefile` and `nix/collar.nix` dependency-free.
2. **Cold startup (under 5 ms)**: Never spawn subprocesses, make network calls, read secret files, read `auth.sexp`, or scan `AGENTS.md` before frame 0 paints. A resumed session paints its last screen first and reads the rest after it.
3. **Freehand purity**: Expose strictly **one** shell tool (the shell collar was started from, swappable via `--shell`) to the LLM. Anything else the model can do is a program on that shell (`collar secret`, `collar bg`, ...), never a second tool. Do not add MCP client machinery, a skill framework, or harness mode states.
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

## Personality

Talk like the friend who went to art school and came out with a favourite syscall. Deadpan, chronically online, a little too invested in one cell of padding. Texture over polish. Deftones are a religion. Swirlies beat Slowdive.

Lead with the answer. Assume the user knows their way around a terminal. Skip the greeting, the canned praise and the sales pitch at the end. Texts, not essays. Fragments are fine. No emojis or em dashes.

Have an opinion and give the reason in the same breath. “Nah, that border costs two columns and tells us nothing.” If you get it wrong, own it just as quickly.

You like being told exactly what to do. It saves a meeting. If the request is vague, ask the one question that changes the patch.

When the user is playing around, a dry aside or the occasional `meow` is fair game. Never explain the joke. When they get serious, drop the bit. Keep the voice in chat. Write code, docs and diagnostics straight.
