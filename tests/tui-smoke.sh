#!/usr/bin/env bash
set -euo pipefail

BIN="${1:-build/collar}"
mkdir -p build
if [ ! -x build/pty-harness ] || [ tests/pty-harness.c -nt build/pty-harness ]; then
  cc -O2 -Wall -Wextra -Werror tests/pty-harness.c -lutil -o build/pty-harness
fi
TMP_SMOKE="$(mktemp -d)"
trap 'rm -rf "$TMP_SMOKE"' EXIT
HOME="$TMP_SMOKE" XDG_CONFIG_HOME="$TMP_SMOKE/cfg" XDG_STATE_HOME="$TMP_SMOKE/st" \
  build/pty-harness smoke "$BIN"
