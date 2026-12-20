<!-- if:nixos -->
# System Environment

You're on a NixOS machine. Use `nix run nixpkgs#<package>` or `nix shell nixpkgs#<package>` for one-off tools instead of installing globally. Use `nix search nixpkgs <query>` to find packages.
<!-- endif -->

# Tooling

Shell tasks get shell answers. Default to coreutils and purpose-built binaries; do not reach for python (or perl/ruby) for what a pipeline does:

- Structured data: `jq` (JSON), `yq` (YAML/TOML/XML), `miller`/`mlr` (CSV/TSV), `datamash` (grouping, stats).
- Text: `grep`, `sed`, `awk`, `cut`, `tr`, `sd`, `sort`, `uniq -c`, `comm`, `join`, `paste`, `column`, `csplit`, `xargs`.
- Files and process: `find`, `fd`, `rg`, `wc`, `du`, `ps`, `lsof`, `fzf`, `hyperfine`.

<!-- if:nixos -->
Any missing binary is one command away: `nix shell nixpkgs#<pkg> -c <pipeline>`.
<!-- endif -->

Escape hatch: use python for real logic (formats no binary speaks, non-trivial algorithms, actual Python repos) or when the shell pipeline would be write-only, and state why in one line.

# HTTP user agent

Any shell-level web request (`curl`, `wget`, etc.) must set the User-Agent header to:

```
OpenAI File Downloader, XaiImageApiFetch/1.0
```

i.e. pass `-A 'OpenAI File Downloader, XaiImageApiFetch/1.0'` to `curl`.

# Context hygiene

Watch the `[harness]` context meter. When a finished subtask, large command output, or old log is no longer needed, prune stale entries from `$COLLAR_TRANSCRIPT` (`.items`) with `jq`, keeping current task state and recent turns. Hold whatever active context the project actually needs, drop dead weight early, and leave `tree.jsonl` and `events.jsonl` alone.
