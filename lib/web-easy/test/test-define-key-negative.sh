#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "$0")"

files=(
  "define-key-negative/include-lib-not-top-level.rkt"
  "define-key-negative/call-key-missing-value.rkt"
  "define-key-negative/unknown-keyword.rkt"
  "define-key-negative/duplicate-keyword.rkt"
  "define-key-negative/constructor-unknown-keyword.rkt"
  "define-key-negative/constructor-duplicate-keyword.rkt"
  "define-key-negative/missing-keyword-value.rkt"
  "define-key-negative/missing-required-keyword.rkt"
  "define-key-negative/wrong-positional-arity.rkt"
  "define-key-negative/removed-wrapper-api.rkt"
)

messages=(
  "require-lib: may only be used at top level"
  "call/key: expected keyword/value pairs after positional arguments"
  "bad-unknown: unknown keyword"
  "bad-dup: duplicate keyword argument"
  "text: unknown keyword argument: #:unknown"
  "duplicate keyword in application"
  "bad-missing: expected keyword/value pairs after positional arguments"
  "bad-required: missing required keyword argument"
  "bad-arity: wrong number of positional arguments"
  "with-class: unbound identifier"
)

for i in "${!files[@]}"; do
  f="${files[$i]}"
  if output="$(racket "$f" 2>&1)"; then
    echo "FAIL (unexpected success): $f"
    exit 1
  fi
  if [[ "$output" != *"${messages[$i]}"* ]]; then
    echo "FAIL (unexpected diagnostic): $f"
    printf '%s\n' "$output"
    exit 1
  fi
  echo "PASS (expected diagnostic): $f: ${messages[$i]}"
done

echo "PASS define/key negative cases"
