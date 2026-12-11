#lang racket/base

(require (only-in "support/primitive-reflection-reference.rkt"
                  enable-primitive-reflection-reference!))
(enable-primitive-reflection-reference!)

(require rackunit racket/list racket/set
         (only-in racket/base [odd? renamed-odd?] [double-flonum? renamed-double-flonum?])
         (only-in racket/math [positive-integer? renamed-positive-integer?])
         "support/primitive-numeric-predicate-cases.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-arity.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-single-result.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-boolean-result.rkt"
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-ffi-foreigns current-provider-owned-primitive-aliases)
         (only-in "../pkgs/webracket-lib/compiler/private/structs.rkt" foreign variable)
         (prefix-in compiler: (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                                      parse unexpand simplify-LFE unparse-all unparse-LFE reset-counter!
                                      primitive-arity primitive-arity/legacy
                                      single-valued-primitive? single-valued-primitive?/legacy boolean-valued-primitive?
                                      foldable? foldable?/legacy discardable-primitive-call?
                                      repeatable-comparison-primitive? reset-ffi-primitives))
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand))

;; simplify : datum? positive-integer? symbol? symbol? symbol? -> datum?
;;   Capture the simplifier result with independently selected migration modes.
(define (simplify source passes arity-mode result-mode boolean-mode)
  (parameterize ([current-primitive-arity-mode arity-mode]
                 [current-primitive-single-result-mode result-mode]
                 [current-primitive-boolean-result-mode boolean-mode])
    (compiler:reset-counter!)
    (define input (compiler:parse (compiler:unexpand (topexpand (datum->syntax #f source)))))
    (compiler:unparse-all
     (compiler:unparse-LFE
      (for/fold ([tree input]) ([_ (in-range passes)]) (compiler:simplify-LFE tree))))))

(define let-contexts
  (for/list ([name (in-list numeric-predicate-refinements)])
    (list name `(lambda (operand) (let ([result (,name operand)]) result)))))

(define effect-contexts
  '((discarded-sign (lambda (x) (begin (positive? x) 'done)))
    (discarded-parity (lambda (x) (begin (odd? x) 'done)))
    (repeat-sign (lambda (x) (boolean=? (negative? x) (negative? x))))
    (existing-folds (lambda () (list (complex? 1+2i) (flonum? -0.0) (positive? 1/2) (negative? -1/2))))))

(test-case "record independent arities and results for all nineteen numeric predicates"
  (check-equal? (length numeric-predicate-arities) 19)
  (parameterize ([current-primitive-boolean-result-mode 'legacy])
    (for ([entry (in-list numeric-predicate-arities)])
      (define name (car entry))
      (define arity (compiler:primitive-arity/legacy name))
      (define single? (compiler:single-valued-primitive?/legacy name))
      (define boolean? (compiler:boolean-valued-primitive? name))
      (define fold? (and (compiler:foldable?/legacy name) #t))
      (check-equal? arity (cdr entry) (symbol->string name))
      (check-equal? single? (not (memq name numeric-predicate-refinements)))
      (check-false boolean?)
      (check-equal? fold? (and (memq name '(complex? flonum? positive? negative?)) #t))
      (printf "numeric baseline ~s: arity ~s, one result ~s, boolean ~s, fold ~s\n"
              name arity single? boolean? fold?))))

(test-case "record the independent value-count and effect contexts"
  (for ([entry (in-list let-contexts)])
    (define before (simplify (cadr entry) 1 'legacy 'legacy 'legacy))
    (check-not-false (memq 'let-values (flatten before)) (symbol->string (car entry)))
    (printf "numeric IR baseline ~s: ~s\n" (car entry) before))
  (for ([entry (in-list effect-contexts)])
    (printf "numeric IR baseline ~s: ~s\n" (car entry) (simplify (cadr entry) 2 'legacy 'legacy 'legacy))))

(test-case "numeric result refinements remove forwarding bindings while retaining the calls"
  (for ([name (in-list numeric-predicate-primitives)])
    (define key (list 'core name))
    (define legacy (compiler:single-valued-primitive?/legacy name))
    (parameterize ([current-primitive-single-result-mode 'compare])
      (check-equal? (compiler:single-valued-primitive? name) legacy (symbol->string name)))
    (parameterize ([current-primitive-single-result-mode 'metadata])
      (check-true (compiler:single-valued-primitive? name) (symbol->string name))
      (check-true (primitive-single-result-ref key (lambda () (error 'numeric-predicate "unexpected legacy lookup"))))))
  (for* ([entry (in-list let-contexts)] [passes '(1 2)])
    (define name (car entry))
    (define source (cadr entry))
    (define before (simplify source passes 'legacy 'legacy 'legacy))
    (define compared (simplify source passes 'compare 'compare 'legacy))
    (define after (simplify source passes 'metadata 'metadata 'legacy))
    (check-equal? compared before (symbol->string name))
    (check-equal? after `(#%expression (λ (operand) (,name operand))) (symbol->string name))
    (when (= passes 1) (printf "numeric forwarding ~s: legacy ~s, metadata ~s\n" name before after))))

(test-case "numeric boolean results grant no new folding, repeatability or deletion permissions"
  (for ([entry (in-list numeric-predicate-arities)])
    (define name (car entry))
    (define key (list 'core name))
    (parameterize ([current-primitive-boolean-result-mode 'compare])
      (check-false (compiler:boolean-valued-primitive? name) (symbol->string name)))
    (parameterize ([current-primitive-boolean-result-mode 'metadata])
      (check-true (compiler:boolean-valued-primitive? name) (symbol->string name))
      (check-true (primitive-boolean-result-ref key (lambda () (error 'numeric-predicate "unexpected legacy lookup"))))
      (check-equal? (compiler:foldable? name) (and (compiler:foldable?/legacy name) #t))
      (check-false (compiler:repeatable-comparison-primitive? name))
      (check-false (compiler:discardable-primitive-call? name (cdr entry)))))
  (for* ([entry (in-list effect-contexts)] [passes '(1 2)])
    (define source (cadr entry))
    (define before (simplify source passes 'legacy 'legacy 'legacy))
    (check-equal? (simplify source passes 'compare 'compare 'compare) before)
    (check-equal? (simplify source passes 'metadata 'metadata 'metadata) before)))

(test-case "verified renames keep all three proofs; provider aliases and FFI calls do not"
  (for ([id (list #'renamed-odd? #'renamed-double-flonum? #'renamed-positive-integer?)])
    (define ref (variable id))
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-arity-mode mode]
                     [current-primitive-single-result-mode mode]
                     [current-primitive-boolean-result-mode mode])
        (check-equal? (compiler:primitive-arity id) 1)
        (check-equal? (compiler:single-valued-primitive? ref) (eq? mode 'metadata))
        (check-equal? (compiler:boolean-valued-primitive? ref) (eq? mode 'metadata)))))
  (parameterize ([current-provider-owned-primitive-aliases (seteq 'odd?)])
    (check-false (compiler:primitive-arity #'renamed-odd?))
    (check-false (compiler:single-valued-primitive? #'renamed-odd?))
    (check-false (compiler:boolean-valued-primitive? #'renamed-odd?)))
  (dynamic-wind
    void
    (lambda ()
      (parameterize ([current-ffi-foreigns (list (foreign 'odd? "probe" "foreignOdd" '(value value) '(value)))])
        (compiler:reset-ffi-primitives)
        (check-equal? (compiler:primitive-arity 'odd?) 2)
        (check-false (compiler:primitive-arity #'renamed-odd?))
        (check-false (compiler:single-valued-primitive? #'renamed-odd?))
        (check-false (compiler:boolean-valued-primitive? #'renamed-odd?))))
    compiler:reset-ffi-primitives))
