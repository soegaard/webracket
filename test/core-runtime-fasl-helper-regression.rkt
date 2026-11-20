#lang racket/base

;; Host-side repro for the standalone core's missing FASL bignum dependency.

(require racket/match
         rackunit
         "../pkgs/webracket-lib/compiler/runtime-wasm/core-dependencies.rkt"
         "../pkgs/webracket-lib/compiler/runtime-wasm/core-helper.rkt"
         "../pkgs/webracket-lib/compiler/runtime-wasm/core-runtime.rkt")

(module+ test
  (define shared-type-names (shared-type-name-set))

  (test-case "repro: FASL encoding has no missing core dependencies"
    (check-equal?
     (core-runtime-helper-dependency-problems
      (core-runtime-helper-form core-runtime-helper-index '$fasl:write-value)
      core-runtime-callable-name-set
      shared-type-names
      core-runtime-global-name-set)
     '()))

  (test-case "FASL bignum writer is callable in the standalone core"
    (check-true (hash-has-key? core-runtime-callable-name-set '$fasl:write-bignum)))

  (test-case "FASL bignum writer has no missing core dependencies"
    (check-equal?
     (core-runtime-helper-dependency-problems
      (core-runtime-helper-form core-runtime-helper-index '$fasl:write-bignum)
      core-runtime-callable-name-set
      shared-type-names
      core-runtime-global-name-set)
     '()))

  (define bignum-writer-forms
    (for/list ([form (in-list (cdr (generate-core-runtime)))]
               #:when (match form
                        [`(func $fasl:write-bignum . ,_) #t]
                        [_ #f]))
      form))

  (test-case "standalone core defines the FASL bignum writer exactly once"
    (check-equal? (length bignum-writer-forms) 1))

  (test-case "standalone core exports the FASL bignum writer exactly once"
    (check-equal?
     (for*/sum ([form (in-list bignum-writer-forms)]
                [part (in-list (cddr form))]
                #:when (equal? part '(export "$fasl:write-bignum")))
       1)
     1)))
