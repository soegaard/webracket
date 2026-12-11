#lang racket/base

(require (only-in "support/primitive-reflection-reference.rkt"
                  enable-primitive-reflection-reference!))
(enable-primitive-reflection-reference!)

(require rackunit racket/list racket/match racket/set
         (only-in racket/base [quotient renamed-quotient] [floor renamed-floor]
                  [quotient/remainder renamed-quotient/remainder] [bitwise-bit-set? renamed-bitwise-bit-set?])
         (only-in racket/math [exact-round renamed-exact-round])
         "support/primitive-numeric-operation-cases.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-arity.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-single-result.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-boolean-result.rkt"
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-ffi-foreigns current-provider-owned-primitive-aliases)
         (only-in "../pkgs/webracket-lib/compiler/private/structs.rkt" foreign variable)
         (prefix-in compiler: (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                                      parse unexpand simplify-LFE unparse-all unparse-LFE reset-counter!
                                      primitive-arity primitive-arity/legacy
                                      single-valued-primitive? single-valued-primitive?/legacy
                                      boolean-valued-primitive? foldable? foldable?/legacy
                                      discardable-primitive-call? repeatable-comparison-primitive?
                                      reset-ffi-primitives))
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
  (for/list ([name (in-list numeric-operation-single-refinements)])
    (define argc (cdr (assq name numeric-operation-arities)))
    (define args (take '(x y z) argc))
    (list name `(lambda ,args (let ([result (,name ,@args)]) result))
          `(#%expression (λ ,args (,name ,@args))))))

(define retained-contexts
  '((division-two-values (lambda (x y) (let ([result (quotient/remainder x y)]) result)))
    (root-two-values (lambda (x) (let ([result (integer-sqrt/remainder x)]) result)))
    (unused-division (lambda (x y) (begin (quotient x y) 'done)))
    (repeated-bit-test (lambda (x y) (boolean=? (bitwise-bit-set? x y) (bitwise-bit-set? x y))))))

(test-case "capture legacy arities, result facts and folding permissions"
  (check-equal? (length numeric-operation-arities) 24)
  (parameterize ([current-primitive-boolean-result-mode 'legacy])
    (for ([entry (in-list numeric-operation-arities)])
      (define name (car entry))
      (define arity (compiler:primitive-arity/legacy name))
      (define single? (compiler:single-valued-primitive?/legacy name))
      (define boolean? (compiler:boolean-valued-primitive? name))
      (define fold? (and (compiler:foldable?/legacy name) #t))
      (check-equal? arity (cdr entry) (symbol->string name))
      (check-equal? single? (not (or (memq name numeric-operation-single-refinements)
                                    (memq name numeric-operation-multiple-results)))
                    (symbol->string name))
      (check-false boolean?)
      (check-false fold?)
      (printf "numeric operation baseline ~s: arity ~s, one result ~s, boolean ~s, fold ~s\n"
              name arity single? boolean? fold?))))

(test-case "capture forwarding, multiple-result and exceptional contexts"
  (for ([entry (in-list let-contexts)])
    (define before (simplify (cadr entry) 1 'legacy 'legacy 'legacy))
    (check-not-false (memq 'let-values (flatten before)) (symbol->string (car entry)))
    (printf "numeric operation IR baseline ~s: ~s\n" (car entry) before))
  (for ([entry (in-list retained-contexts)])
    (printf "numeric operation IR baseline ~s: ~s\n" (car entry)
            (simplify (cadr entry) 2 'legacy 'legacy 'legacy))))

(test-case "single-result proofs remove forwarding bindings while retaining the calls"
  (for ([name (in-list numeric-operation-primitives)])
    (define key (list 'core name))
    (define legacy (compiler:single-valued-primitive?/legacy name))
    (parameterize ([current-primitive-single-result-mode 'compare])
      (check-equal? (compiler:single-valued-primitive? name) legacy (symbol->string name)))
    (parameterize ([current-primitive-single-result-mode 'metadata])
      (cond
        [(memq name numeric-operation-multiple-results)
         (check-false (compiler:single-valued-primitive? name) (symbol->string name))
         (check-false (memq name primitive-single-result-pilot-names))]
        [else
         (check-true (compiler:single-valued-primitive? name) (symbol->string name))
         (check-true (primitive-single-result-ref key
                       (lambda () (error 'numeric-operation "unexpected legacy lookup"))))])))
  (for* ([entry (in-list let-contexts)] [passes '(1 2)])
    (match-define (list name source expected) entry)
    (define before (simplify source passes 'legacy 'legacy 'legacy))
    (define compared (simplify source passes 'compare 'compare 'legacy))
    (define after (simplify source passes 'metadata 'metadata 'legacy))
    (check-equal? compared before (symbol->string name))
    (check-equal? after expected (symbol->string name))
    (when (= passes 1) (printf "numeric operation forwarding ~s: legacy ~s, metadata ~s\n" name before after))))

(test-case "the boolean-result proof preserves evaluation and multi-value checks"
  (parameterize ([current-primitive-boolean-result-mode 'compare])
    (check-false (compiler:boolean-valued-primitive? 'bitwise-bit-set?)))
  (parameterize ([current-primitive-boolean-result-mode 'metadata])
    (for ([entry (in-list numeric-operation-arities)])
      (define name (car entry))
      (check-equal? (compiler:boolean-valued-primitive? name) (eq? name 'bitwise-bit-set?))
      (check-false (compiler:foldable? name))
      (check-false (compiler:repeatable-comparison-primitive? name))
      (check-false (compiler:discardable-primitive-call? name (if (arity-at-least? (cdr entry)) 0 (cdr entry))))))
  (for* ([entry (in-list retained-contexts)] [passes '(1 2)])
    (define source (cadr entry))
    (define before (simplify source passes 'legacy 'legacy 'legacy))
    (check-equal? (simplify source passes 'compare 'compare 'compare) before)
    (check-equal? (simplify source passes 'metadata 'metadata 'metadata) before)))

(test-case "verified renames keep the applicable proofs and overrides keep their own bindings"
  (define aliases (list (cons #'renamed-quotient 'quotient)
                        (cons #'renamed-quotient/remainder 'quotient/remainder)
                        (cons #'renamed-floor 'floor)
                        (cons #'renamed-exact-round 'exact-round)
                        (cons #'renamed-bitwise-bit-set? 'bitwise-bit-set?)))
  (for* ([mode '(legacy compare metadata)] [alias (in-list aliases)])
    (define name (cdr alias))
    (define id (car alias))
    (parameterize ([current-primitive-arity-mode mode]
                   [current-primitive-single-result-mode mode]
                   [current-primitive-boolean-result-mode mode])
      (check-equal? (compiler:primitive-arity id) (cdr (assq name numeric-operation-arities)))
      (check-equal? (compiler:single-valued-primitive? (variable id))
                    (and (not (memq name numeric-operation-multiple-results))
                         (or (eq? mode 'metadata) (compiler:single-valued-primitive?/legacy name))))
      (check-equal? (compiler:boolean-valued-primitive? (variable id))
                    (and (eq? name 'bitwise-bit-set?) (eq? mode 'metadata)))))
  (define bit-test #'renamed-bitwise-bit-set?)
  (parameterize ([current-provider-owned-primitive-aliases (seteq 'bitwise-bit-set?)])
    (check-false (compiler:primitive-arity bit-test))
    (check-false (compiler:single-valued-primitive? bit-test))
    (check-false (compiler:boolean-valued-primitive? bit-test)))
  (dynamic-wind
    void
    (lambda ()
      (parameterize ([current-ffi-foreigns (list (foreign 'bitwise-bit-set? "probe" "foreignBit" '(value) '(value)))])
        (compiler:reset-ffi-primitives)
        (check-equal? (compiler:primitive-arity 'bitwise-bit-set?) 1)
        (check-false (compiler:primitive-arity bit-test))
        (check-false (compiler:single-valued-primitive? bit-test))
        (check-false (compiler:boolean-valued-primitive? bit-test))))
    compiler:reset-ffi-primitives))
