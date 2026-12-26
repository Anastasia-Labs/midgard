#!/usr/bin/env bash
# run-capture.sh <test files...>: one vitest run of the fault-proof suite with
# the capture hook, in the private copy W/repo, where this directory is W/tools.
set -euo pipefail
W="$(cd "$(dirname "$0")/.." && pwd)"
export CAPTURE_OUT_DIR="${CAPTURE_OUT_DIR:-$W/out}"
export CAPTURE_REPO_ROOT="$W/repo"
export MIDGARD_FAULT_PROOF_FORKS="${MIDGARD_FAULT_PROOF_FORKS:-2}"
cd "$W/repo/demo/midgard-fault-proofs"
exec node_modules/.bin/vitest run "$@" --config "$W/tools/vitest.capture.config.mts" --root .
