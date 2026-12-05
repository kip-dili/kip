#!/usr/bin/env bash
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"

if ! command -v cargo >/dev/null 2>&1; then
  printf 'Install Rust and Cargo from https://rustup.rs/ before running this script.\n' >&2
  exit 1
fi

exec cargo install --path "$ROOT_DIR" --locked "$@"
