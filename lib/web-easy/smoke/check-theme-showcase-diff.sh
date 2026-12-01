#!/bin/sh
set -eu

SCRIPT_DIR=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
PORT="${SMOKE_PORT:-8765}"
BASE_URL="${SMOKE_BASE_URL:-http://127.0.0.1:${PORT}}"
DEFAULT_NODE_MODULES="${SCRIPT_DIR}/../../../.local-tools/node_modules"

if [ "${SMOKE_SKIP_COMPILE:-0}" != "1" ]; then
  "$SCRIPT_DIR/run-browser-theme-showcase-compile.sh"
else
  echo "Skipping showcase compile (SMOKE_SKIP_COMPILE=1)."
fi

if ! command -v node >/dev/null 2>&1; then
  echo "node is required for theme showcase diff runner."
  exit 2
fi

. "$SCRIPT_DIR/smoke-server.sh"
start_smoke_server "demo-theme-showcase.html" "/tmp/web-easy-theme-showcase-diff.log"

if [ -z "${SMOKE_NODE_MODULES:-}" ] && [ -d "$DEFAULT_NODE_MODULES" ]; then
  export SMOKE_NODE_MODULES="$DEFAULT_NODE_MODULES"
fi
SMOKE_BASE_URL="$BASE_URL" \
SMOKE_BROWSER_CHANNEL="${SMOKE_BROWSER_CHANNEL:-}" \
SMOKE_BROWSER_EXECUTABLE_PATH="${SMOKE_BROWSER_EXECUTABLE_PATH:-}" \
node "$SCRIPT_DIR/check-theme-showcase-diff.mjs"
