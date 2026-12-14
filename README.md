<p align="center"><img src="assets/collar.png" width="168" alt=""></p>
<h1 align="center">collar</h1>
<p align="center"><em>Put your agent on a leash.</em></p>

A harness: one shell, the model's own memory, and a meter
([Freehand, arXiv:2612.02442](https://arxiv.org/html/2612.02442v1)).
CHICKEN Scheme 5, one native binary, no eggs. Formerly `scsh`.

## What it does

- gives the model exactly one tool, `shell(command, timeout_s?)`: the shell you started
  collar from, with the environment it has (`--shell <name>` names another)
- keeps the conversation in `transcript.json`, which the model may edit. So may you.
- appends one meter line per turn: turn, context, tokens in and out, cost, minutes
- decides nothing else

The same system prompt describes the runtime in the terminal and in a pipe. Put personal
preferences in `~/.config/collar/AGENTS.md` and project instructions in the repository's
`AGENTS.md`. Set `COLLAR_NO_AGENTS_MD=1` to skip both.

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
collar -p 'fix the tests' --json | jq -c 'select(.type == "sh") | {command, exit}'
collar -c -p 'now run them again'              # continue this directory's last session
collar goal -n 6 'make test' -p 'make the tests pass'   # until the check passes, six times at most

collar sessions                                # id, age, turns, name, cwd; tab-separated
collar sessions --json | jq -r 'select(.usd > 1) | .id'

n=$(collar bg make test)                       # start it, get its number, return at once
collar jobs                                    # number, state, time, command
collar wait -t 600 $n && echo passed           # waiting is a command; so is its timeout
collar kill $n                                 # the job and everything it started
```

- stdout is the answer, or one JSON object per line with `--json`. Diagnostics go to stderr.
- exit status: 0 answered, 1 failed.
- everything is a file:
  `~/.config/collar/config.sexp`,
  `~/.local/state/collar/sessions/<id>/{transcript,meta}.json`,
  `~/.local/state/collar/jobs/<n>/{cmd,session,pid,log,rc}`.

`man/collar.1` is the reference: `man -l man/collar.1`.

## On screen

After [lazydsh](https://github.com/nuskey8/lazydsh): one column, no frames. The first character of a row says what the row is. An empty session shows the mark, a collar in braille, and nothing else; your first message takes its place.

Successful commands fold into one row. Failures stay visible with their exit status and the end of their output. Click the count to see each command. Click a file to see its patch.

| you see | it answers |
|---|---|
| `┃ text` | what you said, and where you type |
| `▸ 7 commands · 1 failed · 12s · 2 files` | command count, failures, time spent running commands and number of changed files |
| `▸ + file`, `▸ - file`, `▸ ± file` | a file added, deleted or changed during the run |
| `· command`, `12s / 120s` | what has been running for a second or more, for how long, against its timeout |
| `✓ command`, and a time at the right | in an unfolded run: what it ran, that it worked, how long it took if that was long |
| `✗ command`, `exit 2` | what failed, and how |
| three lines under a command | the end of what it printed; the reason, in red, if it failed. Click the command for all of it |
| `! command` and its output | what you ran yourself, and the model will see |
| `!! command` and its output | what you ran yourself, and the model will not |
| a dim `┃ text` | a note from collar itself |
| a spinner, a label, `(12s · ↑14.2K ↓40 · ~85 tok/s)` | that it is working: for how long, on how many tokens, how fast |
| a few words at the bottom right | that a key or the mouse did something (`copied`); they go away by themselves |
| the last line | path, context, cost, running jobs, model and thinking level |
| the terminal title | `path: session name` |

| key | does |
|---|---|
| `Enter` | send. While it works: steer, delivered after the running command |
| `Alt+Enter` | queue for when the run is over |
| `Up`, `Alt+Up` | take queued messages back into the prompt |
| `Esc` | cancel the run |
| `Tab` | complete the command being typed; in shell mode, from the commands you ran before |
| `Ctrl+G` | write the prompt in `$VISUAL` or `$EDITOR` |
| `Ctrl+V` | attach the image on the clipboard |
| `Down` | in an empty prompt: the session's jobs, and the end of the picked one's log |
| `Ctrl+O` | more of the work: each command with the end of its output, then with forty lines of it, then the count again |
| `Alt+O` | all that the last command printed, in `$PAGER`; the run goes on behind it |
| `Ctrl+T` | show or hide reasoning, hidden by default |
| a click | expand or fold a run, command, file or visible thought |
| `Ctrl+L` | model picker: `Ctrl+F` stars a favourite, `Alt+↑↓` orders them, `Tab` sorts (yours, recent, name), `Ctrl+S` saves the default, `Alt+R` refetches the list |
| `Alt+T` | cycle effort |
| `Ctrl+C` | clear the prompt; twice to leave. `Ctrl+D` leaves |

**Your shell.** `!` at the start of the prompt turns it into your shell: `! git status` (the
blank is optional) runs in the session's shell and shows the output, and the model gets both
with your next message. `!!` keeps them from the model. Neither starts a turn. Backspace at
the start of the line leaves the mode.

**Commands.** Type `/` and the commands are listed above the prompt with what each does;
`Tab` completes, and `Enter` runs the one the list points at, so `/lo` and `Enter` is
`/login`: `/models`, `/thinking`, `/login`, `/logout`, `/resume [id]`, `/name [text]`,
`/clear`, `/jobs`, `/settings`, `/transcript`, `/help`, `/quit`.

**Changes.** Collar compares the working copy before the first command with the latest
snapshot from jj or Git. Each file appears once. Reverted edits disappear. Click a file
to load its patch for that run, even after a later run changes it again.
If `difft` is on `PATH`, select [Difftastic](https://difftastic.wilfred.me.uk/) in
`/settings` to draw patches. The Nix package includes it. The model receives none of this.

**Images.** `Ctrl+V` attaches the image on the clipboard; a pasted or dropped path of an
image file attaches the file. Either leaves `[Image #1]` in the prompt and a row above it
with the name, size and dimensions. It enters the transcript as a native image block, so
the model can remove it again.

**Secrets.** `collar secret NAME [why]`, run by the model, makes collar ask you with a
masked prompt. What you type is in the environment of later commands as `$NAME` and is
replaced by `[secret NAME]` in whatever they print before the model sees it. It keeps a
value out of the conversation, not out of reach: see the man page's caveats.

**Pastes.** Ten lines or a thousand characters pasted at once stand in the prompt as one
note, `[pasted #1 · 212 lines]`. The model gets the text.

**Context.** Nothing compacts the conversation but the model: it is told the size of its
context after every turn and may edit `transcript.json`. Tell it to trim, or edit the file
yourself (`/transcript` prints where it is); your version is taken up with your next message.
When a provider refuses the conversation because it no longer fits the model's window, collar
does not summarise it and does not cut it: the transcript is kept as a file beside the live
one, and the conversation starts over with one message that says where that file is. What to
take from the record is the model's to decide, with the shell it already has.

**Questions.** There is no ask-the-user tool. A reply without a command ends the run, so
the model asks and stops, and you answer.

**Style.** The `rail` layout uses glyphs. The `tags` layout uses `USR`, `OK`, `ERR`,
`RUN` and `SYS`. In `/settings`, use Left and Right on `palette` to choose the layout
default, your terminal’s 16 ANSI colors, Nord, Gruvbox Dark, Catppuccin Mocha or
Solarized Light. Changing the layout keeps your palette selection.

**Settings.** Open `/settings` to preview and select a spinner or label. You can also
set command detail, show reasoning and limit text to 80, 100 or 120 columns.

A model list is refetched at most once every five minutes and only while the picker is
open; a provider that has no list yet is asked when the picker opens.

## Background jobs

`collar bg <command>` starts a command that outlives the call that started it, the session
and collar itself. One word is a command line for the shell; several words are a program
and its arguments, run as they are, so `collar bg sh -c 'a && b'` keeps its quotes. There is no daemon and nothing is pushed to the model: a job is a
directory, its output is a file, and waiting is a command the model runs with a timeout it
chooses. The meter line states how many of the session's jobs run and which have just
ended. The last line of the screen counts them (`1 job ↓`), `Down` in an empty prompt (or `/jobs`)
lists them with the end of the picked one's log, and leaving collar says what is still
running.

## Sessions

When you leave fullscreen, collar prints the path to the last saved `transcript.json`
and the command to continue that session, `collar -c <id>`. It does not print the
conversation. If you used `--session` outside the session list, the command uses the
absolute directory path instead of an ID.

The first prompt supplies the session name unless you set it with `/name`.
In `/resume`, press `Tab` to switch between **Named** and **Automatic** without losing
your filter. Older sessions without a recorded naming method appear under **Automatic**.
`collar -c` continues the latest one started in this directory, `collar -c <id>` a
particular one (an id, the tail of an id, or a name), and `collar --resume` asks which.
If a shell command runs `collar -p`, the child gets its own transcript and meter by default.
The parent does not count the child's tokens or cost.

## Build

```sh
nix build path:.                     # the package: result/bin/collar and its man page
nix flake check -L path:.            # unit and mock-API tests, PTY smoke test, time to first frame
nix develop path:. -c make test      # the same tests in a shell with the compiler
```

Nothing is built beside the sources: `make` writes to `build/`, nix to its store. The
package is built from `Makefile`, `src/` and `man/` only, so editing anything else does not
build it again.

## Not here yet

A bell when a run ends, a cost budget.
