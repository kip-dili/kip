#!/usr/bin/env bash
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
DIST_DIR="${ROOT_DIR}/playground/dist"
ASSET_DIR="${DIST_DIR}/assets"
EXAMPLES_DIR="${ASSET_DIR}/examples"

# Remove copies from older builds. The WASM binary embeds both inputs.
rm -rf "${ASSET_DIR}/lib" "${ASSET_DIR}/vendor" "${EXAMPLES_DIR}"
mkdir -p "${EXAMPLES_DIR}"

cp "${ROOT_DIR}/tests/succeed/"*.kip "${EXAMPLES_DIR}/"
cp "${ROOT_DIR}/tests/succeed/"*.in "${EXAMPLES_DIR}/"
cp "${ROOT_DIR}/playground/kip-syntax.js" "${DIST_DIR}/kip-syntax.js"

"${ROOT_DIR}/playground/generate-lib-pages.sh"
