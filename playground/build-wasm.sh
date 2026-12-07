#!/usr/bin/env bash
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
DIST_DIR="${ROOT_DIR}/playground/dist"
WASM_OPT="${WASM_OPT:-wasm-opt}"

mkdir -p "${DIST_DIR}"

cargo build --manifest-path "${ROOT_DIR}/Cargo.toml" \
  --locked --release --target wasm32-wasip1 --bin kip-playground \
  --target-dir "${ROOT_DIR}/target"
cp "${ROOT_DIR}/target/wasm32-wasip1/release/kip-playground.wasm" \
  "${DIST_DIR}/kip-playground.wasm"

for asset in index.html playground.js style.css logo.png kip-worker.js coi-serviceworker.js; do
  cp "${ROOT_DIR}/playground/${asset}" "${DIST_DIR}/${asset}"
done

mkdir -p "${DIST_DIR}/quiz"
cp "${ROOT_DIR}/playground/quiz/index.html" "${DIST_DIR}/quiz/index.html"

if command -v "${WASM_OPT}" >/dev/null 2>&1; then
  "${WASM_OPT}" -O3 -o "${DIST_DIR}/kip-playground.wasm" "${DIST_DIR}/kip-playground.wasm"
fi

"${ROOT_DIR}/playground/build-assets.sh"
printf 'WASM build complete at %s\n' "${DIST_DIR}/kip-playground.wasm"
