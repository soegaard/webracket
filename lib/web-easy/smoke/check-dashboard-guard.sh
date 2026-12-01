#!/usr/bin/env bash
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
ROOT_DIR="$(cd "$SCRIPT_DIR/../../.." && pwd)"
PORT="${SMOKE_PORT:-8766}"
HOST="${SMOKE_HOST:-127.0.0.1}"
BASE_URL="http://${HOST}:${PORT}"
LOCAL_TOOLS_DIR="${SMOKE_LOCAL_TOOLS_DIR:-$ROOT_DIR/.local-tools}"

if ! command -v raco >/dev/null 2>&1; then
  echo "raco is required to run dashboard guard self-test."
  exit 2
fi

if ! command -v node >/dev/null 2>&1; then
  echo "node is required to run dashboard guard self-test."
  exit 2
fi

. "$SCRIPT_DIR/smoke-server.sh"
start_smoke_server "test-browser-dashboard-guard.html" "/tmp/web-easy-dashboard-guard.log"

SMOKE_BASE_URL="$BASE_URL" \
SMOKE_BROWSER_CHANNEL="${SMOKE_BROWSER_CHANNEL:-}" \
SMOKE_BROWSER_EXECUTABLE_PATH="${SMOKE_BROWSER_EXECUTABLE_PATH:-}" \
SMOKE_NODE_MODULES="$LOCAL_TOOLS_DIR/node_modules" \
node "$SCRIPT_DIR/check-dashboard-guard.mjs"
