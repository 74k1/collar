# TODO

- [x] Add an optional bell when a run ends.
  - include other Terminal amenities / niceties (https://ghostty.org/docs/vt): OSC 7, OSC 8 links, OSC 9;4 progress, OSC 22 pointer, OSC 777/9/99 notifications, Kitty keyboard protocol (`CSI > 1 u`).
- [x] Let the operator set a cost budget (`--budget`, `COLLAR_BUDGET`, `/settings`).
- [x] Map Base16 theme slots to UI roles (plus Stylix `base16` support & btop-style `themeBackground` transparent/theme toggle). The `terminal` palette uses clean ANSI-16 colors with terminal defaults (`39`/`49`), zero RGB escapes.
- [x] Security without breaking legitimate work on keys:
  - Keep `secret-env` in memory (never export API keys into child shells).
  - Outbound Egress Secret Gate (`[r]` redact & send / `[s]` send anyway for session / `[c]` cancel; bypassed on localhost).
  - Optional Linux Landlock `--leash` (`off` | `vault-shield` | `workspace`).
  - Zero-disk-persistence `collar askpass` (`0600` FIFO) for local `sudo -A` and remote `ssh` + `sudo -S`.
- [x] Binary subcommands kept minimal (`sessions`, `bg`/`jobs`/`wait`/`kill`, `secret`, `askpass`, `goal`) as ordinary Unix tools without prescriptive prompt nudging.
- [x] KB removed (`47cbcd144e70`).
- [x] Unix-native RLM fan-out (`--ephemeral`, `--no-tools`, `COLLAR_COST_FILE` child cost roll-up).
- [x] Keep the entire harness minimal & idiomatic (zero external CHICKEN eggs, single static ELF, ~3–5ms cold start).
- [x] UI / UX overhaul:
  - `leash` default chrome style with geometric status glyphs (`▪`, `×`, `◦`, `⬩`, `┃`, `│`, `∑`) plus `buckle`, `heel`, `choker`; frameless panels by default (hairline/recessed optional).
  - Compact `$ cmd` rows by default (zero output); `Ctrl+O` cycles `collapsed` / `compact` / `expanded` (persisted); `Ctrl+T` toggles thoughts `shown` / `hidden` (persisted); joined collapse + blank padding below work.
  - Post-turn `∑ N files +A -D` beneath final answer, zero-GPG/zero-`jj`-mutation read-only Git overlay, `difft` default, `>50`-line `$PAGER`/`$EDITOR` offer, per-tool deltas on expand.
  - Shared underlined tab bar across `/settings` (4 tabs), `/models` (`Custom` / `Recent` / `Name`, no `"sort"` label), and `/resume` (`Named` / `Automatic`).
  - `Alt+M` favourite model cycling; `/thinking` slider; `Alt+T` removed.

## Design references

Keep one shell tool and an editable transcript. Test changes to the harness against these papers:

- [Freehand: The Bitter Lesson Comes to Agent Harnesses](https://arxiv.org/pdf/2612.02442)
- [An Empirical Study of Harness Design for Coding Agents](https://arxiv.org/pdf/2609.20804)
- [Harness Engineering: Anatomy, Architecture, and Evolution of Coding Agents](https://arxiv.org/pdf/2609.00006)
