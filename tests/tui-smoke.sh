#!/usr/bin/env bash
set -euo pipefail

BIN="${1:-build/collar}"
mkdir -p build
if [ ! -x build/pty-harness ] || [ tests/pty-harness.c -nt build/pty-harness ]; then
  cc -O2 -Wall -Wextra -Werror tests/pty-harness.c -lutil -o build/pty-harness
fi
exec build/pty-harness smoke "$BIN"
