#lang racket/base

;; Host-side repro for the omitted core character helper in formatter selection.

(require racket/list
         racket/match
         rackunit
         "../pkgs/webracket-lib/compiler/runtime-wasm/core-helper.rkt"
         "../pkgs/webracket-lib/compiler/runtime-wasm/core-runtime.rkt"
         "../pkgs/webracket-lib/compiler/runtime-wasm/core/formatter-error-closure.rkt")

(module+ test
  (define selected-names
    (map core-runtime-helper-name formatter-error-closure-core-runtime-helpers))

  (test-case "repro: formatter selection includes every requested helper"
    (check-equal?
     (remove* selected-names formatter-error-closure-core-runtime-helper-names eq?)
     '()))

  (test-case "formatter selection includes the character error helper exactly once"
    (check-equal?
     (count (lambda (name) (eq? name '$raise-char-expected/who)) selected-names)
     1))

  (define character-error-forms
    (for/list ([form (in-list (cdr (generate-core-runtime)))]
               #:when (match form
                        [`(func $raise-char-expected/who . ,_) #t]
                        [_ #f]))
      form))

  (test-case "standalone core defines the character error helper exactly once"
    (check-equal? (length character-error-forms) 1))

  (test-case "standalone core exports the character error helper exactly once"
    (check-equal?
     (for*/sum ([form (in-list character-error-forms)]
                [part (in-list (cddr form))]
                #:when (equal? part '(export "$raise-char-expected/who")))
       1)
     1)))
