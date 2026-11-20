#lang racket/base

;; Host-side repro for the standalone core's missing custom-hash dependency.

(require racket/match
         rackunit
         "../pkgs/webracket-lib/compiler/runtime-wasm/core-dependencies.rkt"
         "../pkgs/webracket-lib/compiler/runtime-wasm/core-helper.rkt"
         "../pkgs/webracket-lib/compiler/runtime-wasm/core-runtime.rkt")

(module+ test
  (define shared-type-names (shared-type-name-set))

  (test-case "repro: custom structure hashing has no missing core dependencies"
    (check-equal?
     (core-runtime-helper-dependency-problems
      (core-runtime-helper-form core-runtime-helper-index '$struct-equal+hash-hash)
      core-runtime-callable-name-set
      shared-type-names
      core-runtime-global-name-set)
     '()))

  (test-case "hash conversion helper is callable in the standalone core"
    (check-true (hash-has-key? core-runtime-callable-name-set '$hash-code-result->i32)))

  (test-case "hash conversion helper has no missing core dependencies"
    (check-equal?
     (core-runtime-helper-dependency-problems
      (core-runtime-helper-form core-runtime-helper-index '$hash-code-result->i32)
      core-runtime-callable-name-set
      shared-type-names
      core-runtime-global-name-set)
     '()))

  (define hash-helper-forms
    (for/list ([form (in-list (cdr (generate-core-runtime)))]
               #:when (match form
                        [`(func $hash-code-result->i32 . ,_) #t]
                        [_ #f]))
      form))

  (test-case "standalone core defines the hash conversion helper exactly once"
    (check-equal? (length hash-helper-forms) 1))

  (test-case "standalone core exports the hash conversion helper exactly once"
    (check-equal?
     (for*/sum ([form (in-list hash-helper-forms)]
                [part (in-list (cddr form))]
                #:when (equal? part '(export "$hash-code-result->i32")))
       1)
     1)))
