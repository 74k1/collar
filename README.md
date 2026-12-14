<p align="center"><img src="assets/collar.png" width="168" alt=""></p>
<h1 align="center">collar</h1>
<p align="center"><em>Put your agent on a leash.</em></p>

A harness: one shell, the model's own memory, and a meter
([Freehand, arXiv:2612.02442](https://arxiv.org/html/2612.02442v1)).
CHICKEN Scheme 5, one native binary, no eggs. Formerly `scsh`.

## What it does

- gives the model exactly one tool, `bash(command, timeout_s?)` (`--shell nu|zsh|sh` swaps it)
- keeps the conversation in `transcript.json`, which the model may edit. So may you.
- appends one meter line per turn: turn, context, tokens in and out, cost, minutes
- decides nothing else

Two programs ride on that shell, so the tool count stays at one:

- `collar kb`: symbolic memory. Facts, Horn/Datalog rules, `why` proofs.
- `collar rlm`: recursive calls over data that stays on disk.

## As a Unix program

With a prompt `collar` is a filter. Without one it is a screen.

```sh
collar -p 'why does the build fail'            # the answer on stdout, nothing else
git diff | collar -p 'review this'             # stdin is appended to the prompt
echo 'summarise README.md' | collar            # stdin is the prompt
collar -p 'fix the tests' --json | jq -c 'select(.type == "sh") | {command, exit}'
collar -c -p 'now run them again'              # continue this directory's last session
until make test; do collar -c -p "still failing: $(make test 2>&1 | tail -20)"; done

collar sessions                                # id, age, turns, name, cwd; tab-separated
collar sessions --json | jq -r 'select(.usd > 1) | .id'
```

- stdout is the answer, or one JSON object per line with `--json`. Diagnostics go to stderr.
- exit status: 0 answered, 1 failed.
- success is quiet. `collar kb assert` prints the new fact id and nothing else.
- everything is a file:
  `~/.config/collar/config.sexp`,
  `~/.local/state/collar/sessions/<id>/{transcript,meta,meter}.json`,
  `.collar/kb.sexp`.

`man/collar.1` is the reference: `man -l man/collar.1`.

## On screen

After [lazydsh](https://github.com/nuskey8/lazydsh): one column, no frames. An empty session shows the mark, a collar in braille, and nothing else.

| you see | it answers |
|---|---|
| `┃ text` | what you said, and where you type |
| `✓ command` | what it ran, and that it worked |
| `✗ command` and one red line | what failed, and the last thing it printed |
| `! command` and its output | what you ran yourself |
| `· thought, 12 lines` | that it reasoned here (`Ctrl+T` shows it) |
| a spinner, a label, seconds | that it is working, and for how long |
| the last line | where you are, the session, context, tokens, cost; and who answers |

| key | does |
|---|---|
| `Enter` | send. While it works: steer, delivered after the running command |
| `Alt+Enter` | queue for when the run is over |
| `Up`, `Alt+Up` | take queued messages back into the prompt |
| `Esc` | cancel the run |
| `Ctrl+O` | unfold commands and their output |
| `Ctrl+T` | unfold thinking |
| `Alt+M` | model picker. `Ctrl+S` saves the default, `Alt+R` refetches the list |
| `Alt+T` | cycle effort |
| `Ctrl+L` | redraw, and back to the live line |
| `Ctrl+C` | clear the prompt; twice to leave. `Ctrl+D` leaves |

`!command` runs a command yourself and shows the output; the model gets it with your next
message. `!!command` keeps the output to yourself. Neither starts a turn.

Commands: `/models`, `/thinking`, `/login`, `/logout`, `/resume [id]`, `/name [text]`, `/clear`,
`/transcript`, `/spinner`, `/label`, `/shell`, `/kb`, `/plan`, `/goal`, `/quit`.

All 109 spinners and 573 labels are here (`/spinner`, `/label`).
Model lists are cached and refetched at most once every five minutes, and only while the
picker is open.

## Sessions

A session is a directory. It names itself after its first prompt; `/name` renames it.
`collar -c` continues the latest one started in this directory, `collar -c <id>` a
particular one (an id, the tail of an id, or a name), and `collar --resume` asks which.

## Build

```sh
nix develop path:. -c make build     # ./collar
nix develop path:. -c make test      # unit and mock-API end-to-end tests
nix develop path:. -c make smoke     # PTY smoke test
nix develop path:. -c make bench     # time to first frame
make install PREFIX=~/.local          # binary and man page
```

## Not here yet

Pasting images, a prompt for the model to ask you something, a secret prompt, a settings
panel, favourite models with a custom order.
