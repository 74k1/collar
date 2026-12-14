#!/usr/bin/env bash
# In the dev shell (nix develop path:.): build, test, smoke and bench from build/.
# The package and the same checks in the sandbox: nix build path:. ; nix flake check -L path:.
set -euo pipefail

make build
make test
bash tests/tui-smoke.sh build/collar
bash tests/startup-bench.sh build/collar 20
