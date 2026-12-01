#!/bin/sh
# Shared lifecycle for the smoke runners' private static-web process.
# Requires SCRIPT_DIR, PORT, and BASE_URL from the calling runner.

# stop_smoke_server : -> void
#   Reap only the server launched by this runner, including on readiness failure.
stop_smoke_server() {
  kill "$SERVER_PID" >/dev/null 2>&1 || true
  wait "$SERVER_PID" 2>/dev/null || true
}

# start_smoke_server : page log-file -> exit-status
#   Check port ownership, launch the server, and wait with a bounded HTTP probe.
start_smoke_server() {
  node "$SCRIPT_DIR/smoke-server.mjs" check-port "$BASE_URL" "${SMOKE_SERVER_START_TIMEOUT_SEC:-120}" || return 1
  raco static-web --port "$PORT" --dir "$SCRIPT_DIR" >"$2" 2>&1 &
  SERVER_PID=$!
  trap stop_smoke_server EXIT
  trap 'exit 130' INT
  trap 'exit 143' TERM
  if ! node "$SCRIPT_DIR/smoke-server.mjs" wait "$BASE_URL/$1" "${SMOKE_SERVER_START_TIMEOUT_SEC:-120}" "$SERVER_PID"; then
    echo "Smoke server log: $2" >&2
    return 1
  fi
}
