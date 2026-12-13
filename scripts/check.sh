#!/usr/bin/env bash
set -euo pipefail

make build
make test
bash tests/tui-smoke.sh ./scsh
bash tests/startup-bench.sh ./scsh 20
