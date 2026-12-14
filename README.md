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

A few programs ride on that shell, so the tool count stays at one:

- `collar kb`: symbolic memory. Facts, Horn/Datalog rules, `why` proofs.
- `collar rlm`: recursive calls over data that stays on disk.
- `collar bg`, `jobs`, `wait`, `kill`: commands that outlive the call that started them.

And one stands around it: `collar goal <check> -p <prompt>` runs collar until the check
passes, a stated number of times at most. The loop itself keeps one rule: a turn without
a command ends the run.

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
- success is quiet. `collar kb assert` prints the new fact id and nothing else.
- everything is a file:
  `~/.config/collar/config.sexp`,
  `~/.local/state/collar/sessions/<id>/{transcript,meta,meter}.json`,
  `~/.local/state/collar/jobs/<n>/{cmd,session,pid,log,rc}`,
  `.collar/kb.sexp`.

`man/collar.1` is the reference: `man -l man/collar.1`.

## On screen

After [lazydsh](https://github.com/nuskey8/lazydsh): one column, no frames. The first character of a row says what the row is. An empty session shows the mark, a collar in braille, and nothing else; your first message takes its place.

What the model does before it answers is counted, not shown: a run of commands and thoughts is one row, and under it only what those commands changed. A click on a row that can show more unfolds it; a second click folds it again.

| you see | it answers |
|---|---|
| `┃ text` | what you said, and where you type |
| `▸ 7 commands, 1 failed · 2 thoughts` | what it did to get to its answer; click it, or `Ctrl+O`, to see |
| `+ file`, `- file`, `± file` and a diff | the file a command added, deleted or changed in the working copy; always in view |
| `· command`, `12s / 120s` | what has been running for a second or more, for how long, against its timeout |
| `✓ command`, and a time at the right | in an unfolded run: what it ran, that it worked, how long it took if that was long |
| `✗ command`, `exit 2` | what failed, and how |
| three lines under a command | the end of what it printed; the reason, in red, if it failed. Click the command for all of it |
| `▸ thought, 12 lines` | its reasoning; click it, or `Ctrl+T` for all thoughts |
| `! command` and its output | what you ran yourself, and the model will see |
| `!! command` and its output | what you ran yourself, and the model will not |
| a dim `┃ text` | a note from collar itself |
| a spinner, a label, `(12s · ↑14.2K ↓40 · ~85 tok/s)` | that it is working: for how long, on how many tokens, how fast |
| `6s · ↑29.1K ↓623 · 48 tok/s` | that the run is over, and what it took |
| a few words at the bottom right | that a key or the mouse did something (`copied`); they go away by themselves |
| the last line | where you are, the session, context, cost, jobs that run; and who answers |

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
| `Ctrl+T` | show thoughts in full where they occur, or fold them again |
| a click | on the row of a count, a command or a thought: unfold it, or fold it again |
| `Ctrl+L` | model picker: `Ctrl+F` stars a favourite, `Alt+↑↓` orders them, `Tab` sorts (yours, recent, name), `Ctrl+S` saves the default, `Alt+R` refetches the list |
| `Alt+1` … `Alt+9` | use the favourite in that place, from anywhere |
| `Alt+T` | cycle effort |
| `Ctrl+C` | clear the prompt; twice to leave. `Ctrl+D` leaves |

**Your shell.** `!` at the start of the prompt turns it into your shell: `! git status` (the
blank is optional) runs in the session's shell and shows the output, and the model gets both
with your next message. `!!` keeps them from the model. Neither starts a turn. Backspace at
the start of the line leaves the mode.

**Commands.** Type `/` and the commands are listed above the prompt with what each does;
`Tab` completes, and `Enter` runs the one the list points at, so `/lo` and `Enter` is
`/login`: `/models`, `/thinking`, `/login`, `/logout`, `/resume [id]`, `/name [text]`,
`/clear`, `/jobs`, `/settings`, `/transcript`, `/spinner`, `/label`, `/kb`, `/help`, `/quit`.

**Changes.** In a jj or git working copy collar snapshots before and after each command the
model runs. A command that changed files shows them, each after `+` (new), `-` (gone) or
`±` (changed), and their diff as jj or git draws it. `/settings` has it drawn by
[difftastic](https://difftastic.wilfred.me.uk/) instead when `difft` is on `PATH`; the
package nix builds puts it there. Nothing of this is sent to the model.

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

**Style.** The glyphs above are the rail style in the snqn palette, the default. `/settings`
switches to the tags style, which marks the same rows with words of three letters (`USR`,
`OK`, `ERR`, `RUN`, `MOD`, `SYS`) in black, white and four signal colours. A style is a
palette and one table of what stands in the gutter.

**Settings.** `/settings` also keeps how collar starts: commands counted, shown, or shown
with their output; thoughts folded or shown; text as wide as the terminal or at most 80,
100 or 120 columns.

All 109 spinners and 573 labels are here (`/spinner`, `/label`).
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

A session is a directory. It names itself after its first prompt; `/name` renames it.
`collar -c` continues the latest one started in this directory, `collar -c <id>` a
particular one (an id, the tail of an id, or a name), and `collar --resume` asks which.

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

A bell when a run ends, a cost budget. Mermaid diagrams drawn in the terminal.
