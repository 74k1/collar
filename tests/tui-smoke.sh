#!/usr/bin/env bash
set -euo pipefail

BIN="${1:-build/collar}"
mkdir -p build
if [ ! -x build/pty-harness ] || [ tests/pty-harness.c -nt build/pty-harness ]; then
  cc -O2 -Wall -Wextra -Werror tests/pty-harness.c -lutil -o build/pty-harness
fi
TMP_SMOKE="$(mktemp -d)"
trap 'rm -rf "$TMP_SMOKE"' EXIT
for cmd in collar-voice collar-voice-inputs; do
  printf '#!%s\n' "$BASH" >"$TMP_SMOKE/$cmd"
done
cat >>"$TMP_SMOKE/collar-voice" <<'VOICE'
read -r hints || exit 1
printf 'M72 10\n'
if [[ $1 == meter ]]; then read -r -n 1; exit; fi
printf 'Ppartial speech\n'
read -r -n 1 end && [[ $end == . ]] && printf 'Tfinal speech\n'
VOICE
cat >>"$TMP_SMOKE/collar-voice-inputs" <<'INPUTS'
echo '[{"info":{"props":{"node.name":"usb","node.description":"Desk mic","media.class":"Audio/Source"}}}]'
INPUTS
chmod 700 "$TMP_SMOKE"/collar-voice*
export PATH="$TMP_SMOKE:$PATH"
HOME="$TMP_SMOKE" XDG_CONFIG_HOME="$TMP_SMOKE/cfg" XDG_STATE_HOME="$TMP_SMOKE/st" \
  build/pty-harness smoke "$BIN"
