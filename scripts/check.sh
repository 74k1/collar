#!/usr/bin/env bash
set -euo pipefail

make build
make test
bash tests/tui-smoke.sh ./collar
bash tests/startup-bench.sh ./collar 20
