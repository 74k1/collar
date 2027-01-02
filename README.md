<p align="center"><img src="assets/collar.png" width="168" alt=""></p>
<h1 align="center">collar</h1>

A terminal coding agent. The model gets one tool: your shell.
You and the model can edit `transcript.json`. Each turn shows token use,
cost and elapsed time.

![Empty session](assets/start.png)

## Use

The Nix packages target Linux on `x86_64` and `aarch64`.

```sh
nix run github:74k1/collar       # /login, then /help
nix run github:74k1/collar -- -c # latest session here, or an empty one
git diff | nix run github:74k1/collar -- -p 'review this change'
```

In a pipe, the answer goes to stdout and diagnostics go to stderr.
Commands run with your permissions. On Linux, `--leash workspace` restricts
writes. See [collar(1)](man/collar.1) for the exceptions.

![Checking a write error with /dev/full](assets/run.png)

## Local dictation

On Linux with PipeWire, the default package includes `collar-voice`: the
recorder, the recognizers and four English models (840 MB). To leave it out,
use `github:74k1/collar#collar`. `#collar-voice` is that package alone.

Press **Ctrl+R** to record up to 30 seconds. Press **Ctrl+R** again to insert
at the cursor, or **Esc** to discard. To send the whole prompt, end with
**“send tweet”** and pause. Collar removes the phrase before sending. Say
just the phrase to send an existing draft.

**Alt+R** toggles sending after silence without the phrase. It works at the
prompt and while recording. The choice persists and starts off. In
`/settings` → **Speech**, set the silence delay (1–15 seconds, default 2)
and edit the send phrase. Clear the phrase to disable it. Shell commands,
slash commands and login prompts still require manual submission.
Recognition runs locally. Audio stays in memory.

In `/settings`, open **Speech** to choose Peel (default), Parakeet, Moonshine or
Whisper. In the microphone list, **Ctrl+R** tests the selected input.
With contextual vocabulary on, Peel and Parakeet take hints from the send phrase,
draft, backticked names in the latest reply and `AGENTS.md`, and filenames
in the working directory. It refreshes the list when recording starts.
Under **Appearance**, open **voice animation** to preview the eleven styles
without opening the microphone. Shuffle picks once per recording.

## Measurements

| Operation | collar |
|:--|--:|
| Start to first echoed input | 4.0 ms |
| Write 400 KiB in one tool call | 0.28 s |
| CPU, stream 60,000 characters | 2.17 s |
| CPU per prompt, prompts 31 to 40 | 79 ms |
| Resident memory after 40 prompts | 80 MiB |
| Resume a 155 MiB history to first echoed input | 131 ms |

Medians on a _low-end_ Linux device.

## FrontierHarness

With DeepSeek-V4.1-Flash-1214, two builds of Collar each passed
**[44 of 58 tasks](assets/frontierharness.tsv) (75.9%)**. The highest count
among the [22 published configurations](https://frontierharness.org/api/live)
was 42 on the same tasks (KimiCode and Oh My Pi). We ran each task once per
build on Baseten via OpenRouter. The published runs used MiniMax. These are
raw verifier counts, not an official [ranking](https://frontierharness.org/leaderboard/v1.1/deepseek-v4.1-flash-1214/).

## Build and test

CHICKEN Scheme 5, no eggs. Requires `curl` at run time.
On Linux, the private helper `libexec/collar/collar-ws` uses libcurl with WebSocket support for live steering.
Without the helper, collar uses HTTPS and queues updates for the next request.

```sh
nix develop path:. -c make test smoke bench
man -l man/collar.1
```
