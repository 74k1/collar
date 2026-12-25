<p align="center"><img src="assets/collar.png" width="168" alt=""></p>
<h1 align="center">collar</h1>

A terminal coding agent. The model gets one tool: your shell.
You and the model can edit `transcript.json`. Each turn shows token use,
cost and elapsed time.

![Empty session](assets/start.png)

## Use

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

On Linux with PipeWire, run from the checkout:

```sh
bash voice/models
nix shell path:.#collar-voice path:.#collar -c collar
```

The first command downloads the three English models to `$XDG_CACHE_HOME/voice`
(default `~/.cache/voice`). The second puts the optional helper on `PATH`.
The main package does not include the helper or the models.

Press **Ctrl+R** to record up to 30 seconds. Press **Ctrl+R** again to insert
at the cursor, or **Esc** to discard. Review the text before you send it.
Recognition runs locally. Audio stays in memory.

In `/settings`, open **Speech** to choose Parakeet (default), Moonshine or
Whisper. In the microphone list, **Ctrl+R** tests the selected input.
Parakeet can use words from the prompt and working directory as hints.
Under **Appearance**, open **voice animation** to preview the six styles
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

## Build and test

CHICKEN Scheme 5, no eggs. Requires `curl` at run time.

```sh
nix develop path:. -c make test smoke bench
man -l man/collar.1
```
