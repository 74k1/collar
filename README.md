# `scsh`

Minimal, native-compiled **CHICKEN Scheme 5** fullscreen TUI agent harness implementing **Freehand** ([arXiv:2612.02442v1](https://arxiv.org/html/2612.02442v1)) with `fx.sh`-class cold startup, `pi-agent` styling and clean-copy selection, and Autolith-inspired neurosymbolic/RLM/long-horizon CLI primitives.

## Design

- **Strictly 1 LLM tool**: exposes only `bash(command, timeout_s?)` (or another single shell via `--shell nu|zsh|sh`), ~200-word descriptive Freehand system prompt, native editable `transcript.json` with validation & HTTP 400 rollback, and per-turn `[harness]` resource meter.
- **Three native wire protocols**: Anthropic Messages, OpenAI Chat Completions / OpenRouter, and OpenAI Responses (auto-detected from env vars, CLI flags, or config).
- **Sub-5ms native startup**: compiled via `csc -O3 -static` into a single ELF binary linking only `libc`/`libm`/`libdl`; all 109 spinners and 573 thinking labels live in read-only C static tables; `curl` is spawned lazily on first API call; `lib.mkScsh` uses a ~25-line C `execv` shim instead of a shell/jq wrapper.
- **Fullscreen TUI (`snqn` + clean-copy)**: dark `snqn` 24-bit palette, ANSI Shadow gradient logo, `┃ ` rail editor & user messages, collapsible/grouped bash rows (`Ctrl+O`), 1-line adaptive footer, `/spinner` (109 spinners) & `/label` fuzzy pickers, SGR 1006 mouse selection with auto-copy on release (`wl-copy`/`xclip`/`xsel`/`pbcopy` + OSC 52 + `"Copied!"` flash), unwrapped prose, `lines`-framed code blocks, and cell-aware box-drawn Markdown tables.
- **Autolith-inspired CLI subcommands** (invoked via the singular shell tool, keeping LLM tool count = 1):
  - `scsh kb` — persistent S-expression facts, stratified Horn/Datalog rules, `why` proof trees, conflict detection, compaction notes.
  - `scsh rlm` — external-context `slice`/`search`, bounded stateless `infer`, concurrent `poll(2)` `map` with call/token/depth budgets, traces, and `meter.json` rollup.
  - `scsh plan` / `scsh goal` — durable S-expression plans with KB `:requires`/`:verify`/`:receipt` and verification-gated autonomous goals with scheduled continuations.

## Quick Start

```sh
# Run directly with Nix
nix run .

# Headless run
ANTHROPIC_API_KEY=... nix run . -- -p "inspect this repo"

# Swap the singular shell tool
nix run . -- --shell nu

# Build & run all checks (unit tests, mock-API e2e, PTY smoke, startup benchmark, Nix guards)
nix flake check -L
```

## Configurable Nix Package

See [templates/scsh/flake.nix](templates/scsh/flake.nix) for configuring `lib.mkScsh` with custom command `name`, `shell`, `settings`, `providers`, and runtime `secretEnv` / `apiKeyFile` paths (guarded against Nix store leaks at eval time).
