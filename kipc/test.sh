#!/usr/bin/env bash
# The test harness and reference interpreter are external to the compiler.
set -euo pipefail
cd "$(dirname "$0")/.."
export KIP_BIN="$PWD/kipc/kipc"
jobs="${JOBS:-6}"
env -i PATH= "$KIP_BIN" --exec kipc/tests/sabit.kip | diff -u <(printf '%s\n' 13 örnek 1.5) -
for suite in succeed fail; do
    cargo test --locked --test integration -- --test-threads="$jobs" "$suite::"
done
