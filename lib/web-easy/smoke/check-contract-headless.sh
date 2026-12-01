#!/usr/bin/env bash
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
ROOT_DIR="$(cd "$SCRIPT_DIR/../../.." && pwd)"
PORT="${SMOKE_PORT:-8765}"
HOST="${SMOKE_HOST:-127.0.0.1}"
BASE_URL="http://${HOST}:${PORT}"
LOCAL_TOOLS_DIR="${SMOKE_LOCAL_TOOLS_DIR:-$ROOT_DIR/.local-tools}"

if [ "${SMOKE_SKIP_COMPILE:-0}" = "1" ]; then
  echo "Skipping contract compile (SMOKE_SKIP_COMPILE=1)."
else
  "$SCRIPT_DIR/run-browser-smoke-all-compile.sh"
  "$SCRIPT_DIR/run-browser-parity-all-compile.sh"
  "$SCRIPT_DIR/run-browser-solar-showcase-compile.sh"
  "$SCRIPT_DIR/run-browser-theme-showcase-compile.sh"
fi

if ! command -v raco >/dev/null 2>&1; then
  echo "raco is required to serve smoke files via static-web."
  exit 2
fi

if ! command -v node >/dev/null 2>&1; then
  echo "node is required for headless contract runner."
  exit 2
fi

if ! raco static-web --help >/dev/null 2>&1; then
  echo "raco static-web is required to serve smoke files."
  exit 2
fi

. "$SCRIPT_DIR/smoke-server.sh"
start_smoke_server "test-browser-contract-dashboard-core.html" "/tmp/web-easy-contract-headless.log"

SMOKE_BASE_URL="$BASE_URL" \
SMOKE_BROWSER_CHANNEL="${SMOKE_BROWSER_CHANNEL:-}" \
SMOKE_BROWSER_EXECUTABLE_PATH="${SMOKE_BROWSER_EXECUTABLE_PATH:-}" \
SMOKE_NODE_MODULES="$LOCAL_TOOLS_DIR/node_modules" \
node "$SCRIPT_DIR/check-contract-headless.mjs"
