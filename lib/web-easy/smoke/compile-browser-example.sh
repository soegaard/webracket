#!/usr/bin/env bash
set -euo pipefail
shopt -s nullglob

# Compile a browser smoke/parity example and move generated artifacts to ./generated.
if [ "$#" -ne 2 ]; then
  echo "Usage: $0 <example-rkt-file> <success-message>"
  exit 2
fi

SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
ROOT_DIR="$(cd "$SCRIPT_DIR/../../.." && pwd)"
WEB_EASY_DIR="$ROOT_DIR/lib/web-easy"
EXAMPLE_RKT="$1"
SUCCESS_MESSAGE="$2"

cd "$WEB_EASY_DIR/smoke"
mkdir -p generated

BASENAME="${EXAMPLE_RKT%.rkt}"

# Serialize repeated builds of one target; different targets compile independently.
LOCK_DIR=".compile-lock-${BASENAME}"
BUILD_DIR=""
LOCK_WAIT_SECONDS=60
lock_start="$(date +%s)"
while ! mkdir "$LOCK_DIR" 2>/dev/null; do
  now="$(date +%s)"
  if [ $((now - lock_start)) -ge "$LOCK_WAIT_SECONDS" ]; then
    echo "Timed out waiting for compile lock: $LOCK_DIR"
    exit 1
  fi
  sleep 0.05
done
cleanup_build() {
  if [ -n "$BUILD_DIR" ]; then
    rm -rf -- "$BUILD_DIR"
  fi
  rmdir "$LOCK_DIR" >/dev/null 2>&1 || true
}
trap cleanup_build EXIT

mtime_seconds() {
  local path="$1"
  if stat -f "%m" "$path" >/dev/null 2>&1; then
    stat -f "%m" "$path"
  else
    stat -c "%Y" "$path"
  fi
}

# Fast path: if key generated outputs already exist, skip recompilation.
if [ "${SMOKE_FORCE_COMPILE:-0}" != "1" ]; then
  if [ -f "generated/$BASENAME.html" ] \
    && [ -f "generated/$BASENAME.wasm" ] \
    && compgen -G "generated/webracket-runtime-*.wasm" >/dev/null \
    && [ -f "generated/$BASENAME.wat" ]; then
    newest_source=0
    for src in "$WEB_EASY_DIR"/*.rkt "$WEB_EASY_DIR/smoke"/*.rkt \
               "$ROOT_DIR/pkgs/web-easy"/*.rkt \
               "$ROOT_DIR/pkgs/webracket"/*.rkt \
               "$ROOT_DIR/pkgs/webracket/private"/*.rkt \
               "$ROOT_DIR/pkgs/webracket/unsafe"/*.rkt \
               "$ROOT_DIR/pkgs/browser"/*.rkt \
               "$ROOT_DIR/lib/libs/define.rkt"; do
      src_mtime="$(mtime_seconds "$src")"
      if [ "$src_mtime" -gt "$newest_source" ]; then
        newest_source="$src_mtime"
      fi
    done

    # A target can provide module-backed sources that affect its generated
    # browser program but do not live beside the smoke example itself.
    missing_declared_source=0
    if [ -n "${SMOKE_COMPILE_SOURCE_PATHS:-}" ]; then
      while IFS= read -r src; do
        if [ -z "$src" ]; then
          continue
        elif [ ! -f "$src" ]; then
          # A deleted dependency must reach the compiler instead of accepting
          # stale output. Failed compilation preserves the published files.
          missing_declared_source=1
        else
          src_mtime="$(mtime_seconds "$src")"
          if [ "$src_mtime" -gt "$newest_source" ]; then
            newest_source="$src_mtime"
          fi
        fi
      done <<< "$SMOKE_COMPILE_SOURCE_PATHS"
    fi

    artifact_mtime="$(mtime_seconds "generated/$BASENAME.wasm")"
    if [ "$missing_declared_source" -eq 0 ] && [ "$artifact_mtime" -ge "$newest_source" ]; then
      echo "$SUCCESS_MESSAGE (cached)"
      exit 0
    fi
  fi
fi

# Module dependencies select their FFI bundles; do not require a legacy --ffi flag.
BUILD_DIR="$(mktemp -d "$WEB_EASY_DIR/smoke/generated/.compile-${BASENAME}.XXXXXX")"
racket ../../../webracket.rkt --browser --dest "$BUILD_DIR" "$EXAMPLE_RKT"

# Keep compiler outputs private until compilation succeeds. Moving shared files
# out of the working directory used to race with other targets' final checks.
# Renames within generated/ publish complete sidecars before their HTML loader.
for SRC in "$BUILD_DIR"/webracket-runtime-*.wasm "$BUILD_DIR"/webracket-runtime-*.wat \
           "$BUILD_DIR"/webracket-ffi-*.wasm "$BUILD_DIR"/webracket-ffi-*.wat; do
  if [ -f "$SRC" ]; then
    mv -f "$SRC" "generated/$(basename "$SRC")"
  fi
done
for ext in js wasm wasm.map.sexp wat html; do
  SRC="$BUILD_DIR/$BASENAME.$ext"
  if [ -f "$SRC" ]; then
    mv -f "$SRC" "generated/$BASENAME.$ext"
  fi
done

echo "$SUCCESS_MESSAGE"
