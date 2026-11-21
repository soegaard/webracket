#!/usr/bin/env bash
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
ROOT_DIR="$(cd "$SCRIPT_DIR/../../.." && pwd)"
HEADLESS=0
CONTRACT_FIRST=0
FAST_THEME=0

for arg in "$@"; do
  case "$arg" in
    --headless) HEADLESS=1 ;;
    --contract-first) CONTRACT_FIRST=1 ;;
    --fast-theme) FAST_THEME=1 ;;
    *)
      echo "Unknown argument: $arg"
      echo "Usage: $0 [--headless] [--contract-first] [--fast-theme]"
      exit 2
      ;;
  esac
done

if [ "$CONTRACT_FIRST" -eq 1 ] && [ "$HEADLESS" -eq 0 ]; then
  echo "--contract-first requires --headless."
  echo "Usage: $0 [--headless] [--contract-first] [--fast-theme]"
  exit 2
fi

if [ "$FAST_THEME" -eq 1 ] && [ "$HEADLESS" -eq 0 ]; then
  echo "--fast-theme requires --headless."
  echo "Usage: $0 [--headless] [--contract-first] [--fast-theme]"
  exit 2
fi

if [ "$HEADLESS" -eq 0 ]; then
  echo "Headless step skipped. Use --headless to run browser dashboard automation."
  echo
fi

if [ "$CONTRACT_FIRST" -eq 1 ] && [ "$FAST_THEME" -eq 0 ]; then
  echo "[0/4] contract headless"
  "$SCRIPT_DIR/headless.sh" contract
  echo
fi

echo "[1/4] core tests (real Racket)"
racket "$ROOT_DIR/lib/web-easy/test/test-web-easy.rkt"

echo "[2/4] keyword negative tests"
(cd "$ROOT_DIR/lib/web-easy/test" && ./test-define-key-negative.sh)

echo "[3/4] core tests (webracket -r)"
WEBRACKET_OUT="$(cd "$ROOT_DIR/lib/web-easy/test" && racket ../../../webracket.rkt -r test-web-easy-run.rkt)"
printf '%s\n' "$WEBRACKET_OUT"
if [[ "$WEBRACKET_OUT" != *"web-easy tests passed"* ]] \
  || [[ "$WEBRACKET_OUT" != *"web-easy HTML element tests passed"* ]]; then
  echo "FAIL: missing web-easy assertion completion markers"
  exit 1
fi
echo "web-easy webracket tests passed"

echo "[4/4] smoke compile"
"$SCRIPT_DIR/check-smoke.sh"

if [ "$HEADLESS" -eq 1 ]; then
  if [ "$FAST_THEME" -eq 1 ]; then
    echo "[4/7] contract headless"
    SMOKE_SKIP_COMPILE=1 "$SCRIPT_DIR/check-contract-headless.sh"
    echo
    echo "[5/7] theme headless"
    SMOKE_SKIP_COMPILE=1 "$SCRIPT_DIR/check-theme-headless.sh"
    echo
    echo "[6/7] style headless"
    SMOKE_SKIP_COMPILE=1 "$SCRIPT_DIR/check-style-headless.sh"
    echo
    echo "[7/7] guard self-test"
    "$SCRIPT_DIR/check-dashboard-guard.sh"
  else
    echo "[4/4] smoke headless"
    SMOKE_SKIP_COMPILE=1 "$SCRIPT_DIR/check-smoke-headless.sh"
  fi
fi
