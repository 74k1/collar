<p align="center"><img src="assets/collar.png" width="168" alt=""></p>
<h1 align="center">collar</h1>
<p align="center"><em>Let your agent off the leash.</em></p>

A harness: one shell, the model's own memory, and a meter
([Freehand, arXiv:2612.02442](https://arxiv.org/html/2612.02442v1)).
CHICKEN Scheme 5, one native binary, no eggs. Formerly `scsh`.

## What it does

- gives the model exactly one tool, `shell(command, timeout_s?)`: the shell you started
  collar from, with the environment it has (`--shell <name>` names another)
- keeps the conversation in `transcript.json`, which the model may edit. So may you.
- appends one meter line per turn: turn, context, tokens in and out, cost, minutes, jobs
- decides nothing else

The same core runtime prompt describes this loop in the terminal and in a pipe (fullscreen
sessions append interactive notes for image display, credentials, naming, and background jobs). Put personal
preferences in `~/.config/collar/AGENTS.md` and project instructions in the repository's
`AGENTS.md`. Set `COLLAR_NO_AGENTS_MD=1` to skip both. A session keeps the text it started
with; an edit counts from the next session.

An answer without a command ends the run. If the provider reports an output limit
or returns neither an answer nor a command, collar reports an error and counts the
reported tokens. `collar goal <check> -p <prompt>` runs collar until the check passes
or the attempt limit is reached.

## As a Unix program

With a prompt `collar` is a filter. Without one it is a screen.

```sh
collar -p 'why does the build fail'            # the answer on stdout, nothing else
git diff | collar -p 'review this'             # stdin is appended to the prompt
echo 'summarise README.md' | collar            # stdin is the prompt
collar -p 'summarise' --ephemeral --no-tools   # fast single-turn leaf call, auto-cleaned
collar -p 'fix the tests' --budget 2.50 --json | jq -c 'select(.type == "sh") | {command, exit}'
collar -c -p 'now run them again'              # continue this directory's last session
collar goal -n 6 'make test' -p 'make the tests pass'   # until the check passes, six times at most

collar sessions                                # id, age, turns, name, cwd; tab-separated
collar sessions --json | jq -r 'select(.usd > 1) | .id'

n=$(collar bg make test)                       # start it, get its number, return at once
collar bg -m 'check deploy' 'sleep 180'        # inside a session: wake it in three minutes
collar jobs                                    # number, state, time, command
collar wait -t 600 $n && echo passed           # waiting is a command; so is its timeout
collar kill $n                                 # the job and everything it started
```

- stdout is the answer, or one JSON object per line with `--json`. Diagnostics go to stderr.
- exit status: 0 answered, 1 failed.
- everything is a file:
  `~/.config/collar/config.sexp`,
  `~/.local/state/collar/sessions/<id>/{transcript,tree,meta}.json`,
  `~/.local/state/collar/jobs/<n>/{cmd,session,pid,log,rc,wake,wake-after}`.

`man/collar.1` is the reference: `man -l man/collar.1`.

## On screen

After [lazydsh](https://github.com/nuskey8/lazydsh): one column, no frames. The first character of a row says what the row is. An empty session shows the mark, a collar in braille, and nothing else; your first message takes its place.

Thoughts appear dimmed inline with `~` and commands appear as compact one-line `$ command` rows (zero output lines by default). Press `Ctrl+O` to cycle commands through `collapsed`, `compact` (default), and `expanded` (with output). Press `Ctrl+T` to toggle thoughts (`shown` / `hidden`). Hidden thoughts are counted on a row at the top of their burst; when commands are collapsed too, the two join into one foldable row. Click any command to expand or fold its output.

| you see | it answers |
|---|---|
| `┃ text` | what you said, and where you type |
| `~ thought` | dimmed, italicized reasoning (toggle with `Ctrl+T`, click to fold one) |
| `$ cmd` | a command; the colour of the `$` is how it went (ran, running, skipped, failed); click to expand output |
| `+ 2 thoughts · 6 commands · 1 failed · 4.5s` | joined work summary when commands are collapsed and thoughts hidden |
| `! command` and its output | what you ran yourself, and the model will see |
| `!! command` and its output | what you ran yourself, and the model will not |
| a dim `┃ text` | a note from collar itself |
| a spinner, a label, `(12s · ↑14.2K ↓40 · ~85 tok/s)` | that it is working: for how long, on how many tokens, how fast |
| a few words at the bottom right | that a key or the mouse did something (`copied`); they go away by themselves |
| the last line | path, session name, context, cost (and optional `/ $budget`), running jobs, model and thinking level |
| the terminal title | `directory: session name` after a mark: `?` waits for you, `◦` works; until a key or you come back, `✓` done, `▪` stopped, `×` failed |

| key | does |
|---|---|
| `Enter` | send. While it works: steer, delivered after the running command |
| `Alt+Enter` | queue for when the run is over |
| `Up`, `Alt+Up` | take queued messages back into the prompt |
| `Esc` | cancel the run; twice on an empty idle prompt to open `/tree` |
| `Tab` / `Shift+Tab` | complete the command being typed, or else the path before the cursor (what the matches share, then step through them); in panels, switch tabs; in shell mode, complete from `!` history |
| `Ctrl+G` | write the prompt in `$VISUAL` or `$EDITOR` |
| `Ctrl+V` | paste the text on the clipboard, or attach the image on it |
| `Down` | in an empty prompt: the session's jobs, and the end of the picked one's log |
| `Ctrl+O` | cycle commands: `collapsed` · `compact` (default) · `expanded` (persisted) |
| `Alt+O` | all that the last command printed, in `$PAGER`; the run goes on behind it |
| `Ctrl+T` | toggle thoughts: `shown` (default) · `hidden` (persisted) |
| a click | open an http(s) link; expand or fold a burst, command, or thought |
| `Ctrl+L` | model picker (`Custom` / `Recent` / `Name` tabs): `Ctrl+F` favourite, `Alt+↑↓` order, `←→` thinking slider (remembered per model, `Del` forgets), `Ctrl+S` default, `Alt+R` refresh |
| `Alt+N` | cycle favourite (or recent) models without opening `/models` |
| `Ctrl+C` | clear the prompt; twice to leave. `Ctrl+D` leaves |

**Your shell.** `!` at the start of the prompt turns it into your shell: `! git status` (the
blank is optional) runs in the session's shell, beside whatever the model is doing, and shows
the output. If the model is idle when it ends, the model gets both with your next message and no
turn starts; while the model works, `Enter` steers them into the run and `Alt+Enter` queues them
for after it. `!!` keeps them from the model. One command of yours runs at a time; `Esc` stops
the model first, then your command. Backspace at the start of the line leaves the mode.

**Commands.** Type `/` and the commands are listed above the prompt with what each does;
`Tab` completes, and `Enter` runs the one the list points at, so `/lo` and `Enter` is
`/login`: `/models`, `/thinking`, `/login`, `/logout`, `/resume [id]`, `/tree`, `/name [text]`,
`/new`, `/clear`, `/jobs`, `/usage`, `/settings`, `/debug`, `/transcript`, `/help`, `/quit`.
A first word with a second `/`, or one that names a file or directory that exists, is a path:
`/etc/nixos/configuration.nix is broken` goes to the model. A word in the prompt that starts
with `/`, `./`, `../` or `~/` and names a file or directory that exists uses the accent colour:
`./red` is, `red` is not. A `/` alone counts only in quotes, so `a / b` is not a path.

**Snapshots and `/tree` file restore.** Inside a Git or Jujutsu working copy, collar snapshots the working tree per turn via a strictly read-only Git object-store overlay inside `$COLLAR_SESSION/snap/` — it never invokes `jj`, never mutates `.git` or `.jj`, and never triggers GPG signing. Pressing `Enter` on a turn in `/tree` offers **Conversation only** (default) or **Conversation and files** (saves your current working copy first as a recoverable branch tip, then restores only changed non-ignored paths).

**Images.** `Ctrl+V` attaches the image on the clipboard; a pasted or dropped path of an
image file attaches the file. Either leaves `[Image #1]` in the prompt and a row above it
with the name, size and dimensions. It enters the transcript as a native image block, so
the model can remove it again.

**Secrets, `sudo` & Outbound Egress Gate.**
- `collar secret NAME [why]` prompts you with a masked dock input; the value is injected as `$NAME` in later commands and redacted from output.
- `collar askpass [prompt]` delivers one-shot passwords over a mode `0600` FIFO (`SUDO_ASKPASS` / `SSH_ASKPASS` / `SSH_ASKPASS_REQUIRE=force` are wired automatically in interactive sessions, supporting local `sudo -A` and remote `collar askpass | ssh host 'sudo -S ...'`). Passwords never touch disk and are wiped from memory when the command finishes.
- Collar's own API keys never enter child shell environments and are always hard-redacted if they appear in output. Before sending tool output to a non-local API endpoint, an outbound egress gate flags high-confidence credential patterns and lets you `[r]` redact & send, `[s]` send anyway (allow this session), `[R]` always redact, `[S]` always send, or `[c]` cancel. `R` and `S` save the mode (`redact` or `off`) to `config.sexp`.
- Optional `--leash vault-shield|workspace` enables a Linux Landlock LSM sandbox (`off` by default so local setuid `sudo` continues to work unless opted in).

**Pastes.** Ten lines or a thousand characters pasted at once stand in the prompt as one
note, `[pasted #1 · 212 lines]`. The model gets the text.

**Context.** Nothing compacts the conversation but the model: it is told the size of its
context after every turn and may edit `transcript.json`. Tell it to trim, or edit the file
yourself (`/transcript` prints where it is); your version is taken up with your next message.
When a provider refuses the conversation because it no longer fits the model's window, or over
its size or its images, collar does not summarise it and does not cut it: the transcript is kept
as a file beside the live one, and the conversation starts over with one message that says where
that file is. What to take from the record is the model's to decide, with the shell it already
has.

**Questions.** There is no ask-the-user tool. A reply without a command ends the run, so
the model asks and stops, and you answer.

**Style & Themes.** Frameless / hairline (`─`) / dotted (`┄`) / recessed prompt & panel chrome, Base16 palettes (plus Stylix-compatible `base16` config in `mkCollar` / `config.sexp` and clean ANSI-16 `terminal` mode), and a btop-style transparent vs. theme background toggle (`themeBackground`).
Choose a **theme** (including `snqn`, `snqn OLED` and `snqn Light`) and one **accent** in `/settings` → Appearance. The prompt, selections and links use that slot (`base08` to `base0F`, default `base0D`) in each theme. Existing `palette` settings still work.

**Code blocks.** In tagged Markdown fences, declarations, writes, literals and comments use fixed theme slots, independent of the interface accent. Reads and keywords stay plain. The renderer uses local patterns, not a language server. Unknown tags give plain text.

**Settings & Debug View.** `/settings` is organized into five tabs (`Appearance`, `Transcript`, `Terminal`, `Agent & Safety`, `Providers`) sharing the same underlined tab bar as `/models` and `/resume`, covering spinners/labels, transcript detail, diff limits, `/debug` telemetry (persisted `tok/s`, TTFT, cache %, `HH:MM:SS.mmm` + ms command timings, live frame paint time), optional BEL/OSC 777/9/99 notifications, OSC 9;4 progress bar, Kitty keyboard protocol, session USD cost budget, egress gate, and Landlock leash. `Left`/`Right` step a setting; `Enter` on the theme, accent, spinner or thinking label lists the choices (live preview for themes and accents), and `Enter` or `Esc` returns to `/settings`.

A model list is refetched at most once every five minutes and only while the picker is
open; a provider that has no list yet is asked when the picker opens.

## Background jobs

`collar bg [-a|--after] [-m <note>] <command>` starts a command that outlives the call that
started it, the session and collar itself. One word is a command line for the shell; several
words are a program and its arguments, run as they are, so `collar bg sh -c 'a && b'` keeps its
quotes. There is no daemon: a job is a directory and its output is a file.

In fullscreen, a job the model starts wakes it when it ends (its shell has `COLLAR_WAKE=1`), so
the model replies instead of waiting and you can keep talking to it. The wake carries the exit
status, the `-m` note and the end of the log, with secrets redacted. It arrives with the next
command result if the model is running commands, else as a new turn, within `--budget`.
`-a` / `--after` holds it until the model's run ends. A job you start with `!collar bg` wakes the model only with `-m`
or `-a`. A note makes a timer: `collar bg -m 'check deploy' 'sleep 180'`. With `-p` nothing wakes
the model, and `collar wait` is how it collects its jobs.

The last line of the screen counts running jobs (`1 job ↓`), `Down` in an empty prompt (or
`/jobs`) lists them with their `wake` flag, whole command and log tail, and leaving collar says
what is still running.

## Sessions

When you leave fullscreen, collar prints the path to the last saved `transcript.json`
and the command to continue that session, `collar -c <id>`. It does not print the
conversation. If you used `--session` outside the session list, the command uses the
absolute directory path instead of an ID.

The first prompt supplies the session name until the model gives one with `collar name <words>`, which the system prompt asks it to do, or you set it with `/name`, which the model then does not change.
In `/resume`, press `Tab` to switch between **Here** (this directory) and **All** (every directory) without losing your filter, press `Ctrl+N` to toggle explicitly named vs. unnamed sessions, and type to match either name or path. Resuming a session from another directory lets you either `cd` into the session's directory or fork it into a new session in the current directory (keeping the original untouched).
Press `Esc` twice on an empty idle prompt (or run `/tree`) to browse turns and branches stored in sidecar `tree.jsonl` (keeping `transcript.json` flat and provider-native): `Tab` filters `All` / `Prompts` / `Branches`, `Enter` rewinds or switches branches non-destructively (reloading user prompts into the editor), and `Ctrl+F` forks from that turn into a new standalone session.
`collar -c` continues the latest one started in this directory, `collar -c <id>` a
particular one (an id, the tail of an id, or a name), and `collar --resume` asks which.
If a shell command runs `collar -p`, the child gets its own transcript and meter by default (add `--ephemeral --no-tools` for fast RLM fan-out workers); its USD spend rolls up into the parent session's cost total and budget guard via `COLLAR_COST_FILE`.

## Build

```sh
nix build path:.                     # the package: result/bin/collar (also cl and lsh) and its man page
nix flake check -L path:.            # unit and mock-API tests, PTY smoke test, time to first frame
nix develop path:. -c make test      # the same tests in a shell with the compiler
```

Nothing is built beside the sources: `make` writes to `build/`, nix to its store. The
package is built from `Makefile`, `src/` and `man/` only, so editing anything else does not
build it again.

## References

- [Freehand: The Bitter Lesson Comes to Agent Harnesses](https://arxiv.org/abs/2612.02442)
- [An Empirical Study of Harness Design for Coding Agents](https://arxiv.org/abs/2609.20804)
- [Harness Engineering: Anatomy, Architecture, and Evolution of Coding Agents](https://arxiv.org/abs/2609.00006)
- [Recursive Language Models](https://arxiv.org/abs/2512.24601)
