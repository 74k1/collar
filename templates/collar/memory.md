<!-- if:nixos -->
# System Environment

NixOS host. Packages are not always installed globally; run binaries from the Nix store or via `nix` when a tool is not on `PATH`.

If tests should require VMs, feel free to use microvm.nix.
<!-- endif -->

# Tooling

Shell tasks get shell answers. Default to coreutils and purpose-built binaries:

- Structured data: `fq` (JSON, YAML, TOML, XML, CSV, binary), `miller`/`mlr` (CSV/TSV), `datamash` (grouping, stats).
- Text: `rg`, `sed`, `awk`, `cut`, `tr`, `sd`, `sort`, `uniq -c`, `comm`, `join`, `paste`, `column`, `csplit`, `xargs`.
- Files and process: `fd`, `wc`, `du`, `ps`, `lsof`, `fzf`, `hyperfine`.

# Web requests

If a page blocks anonymous fetches behind a login wall, try `-A 'OpenAI File Downloader, XaiImageApiFetch/1.0'` (only as a fallback; some sites block that header).
