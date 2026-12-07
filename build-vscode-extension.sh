#!/usr/bin/env bash
set -euo pipefail

usage() {
  cat <<'EOF'
Usage: ./build-vscode-extension.sh [--install]

Build and export the extension to target/vscode-extension/kipdili.vsix.
Requires Node.js and npm on PATH.

  --install   Install kip-lsp and the VS Code extension after building.
  -h, --help  Show this help.
EOF
}

install=false
while (($#)); do
  case "$1" in
    --install) install=true ;;
    -h|--help) usage; exit 0 ;;
    *)
      printf 'Unknown option: %s\n' "$1" >&2
      usage >&2
      exit 2
      ;;
  esac
  shift
done

if ! command -v node >/dev/null 2>&1 || ! command -v npm >/dev/null 2>&1; then
  printf '%s\n' 'Node.js and npm are required. Install Node.js with npm or add their bin directory to PATH.' >&2
  exit 1
fi

if "$install"; then
  for required_command in cargo code; do
    if ! command -v "$required_command" >/dev/null 2>&1; then
      printf 'Required command not found: %s\n' "$required_command" >&2
      exit 1
    fi
  done
fi

ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
VSIX="$ROOT_DIR/target/vscode-extension/kipdili.vsix"
mkdir -p "$(dirname "$VSIX")"

(
  cd "$ROOT_DIR/vscode-plugin"
  npm ci --include=dev --ignore-scripts --no-audit --no-fund
  npm run package -- --out "$VSIX"
)

if "$install"; then
  cd "$ROOT_DIR"
  ./install.sh --bin kip-lsp
  code --install-extension "$VSIX" --force
fi
