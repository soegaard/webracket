#lang racket/base

(require (only-in "support/primitive-reflection-reference.rkt"
                  enable-primitive-reflection-reference!))
(enable-primitive-reflection-reference!)

(require rackunit racket/list racket/set
         (only-in racket/fixnum [fx- renamed-fx-] [fx< renamed-fx<]
                  [most-positive-fixnum native-most-positive-fixnum])
         (only-in webracket/primitives [most-positive-fixnum renamed-most-positive-fixnum])
         "support/primitive-fixnum-cases.rkt"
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
                                      repeatable-comparison-primitive? discardable-primitive-call?
                                      reset-ffi-primitives))
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand))

(module foreign-provider racket/base
  (provide foreign-fx-id)
  (define (fx< x) (values x 'extra))
  (define foreign-fx-id #'fx<))
(require (submod "." foreign-provider))

(test-case "24 arities, 24 one-result proofs and five boolean results use metadata"
  (check-equal? (length fixnum-arities) 24)
  (check-equal? (length fixnum-boolean-primitives) 5)
  (for ([spec (in-list fixnum-arities)])
    (define name (car spec))
    (define key (list 'core name))
    (define arity (cdr spec))
    (define legacy-single? (not (memq name fixnum-single-refinements)))
    (define boolean? (and (memq name fixnum-boolean-primitives) #t))
    (define label (symbol->string name))
    (check-equal? (compiler:primitive-arity/legacy name) arity label)
    (check-equal? (compiler:single-valued-primitive?/legacy name) legacy-single? label)
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-arity-mode mode]
                     [current-primitive-single-result-mode mode]
                     [current-primitive-boolean-result-mode mode])
        (check-equal? (compiler:primitive-arity name) arity label)
        (check-equal? (compiler:single-valued-primitive? name) (or (eq? mode 'metadata) legacy-single?) label)
        (check-equal? (compiler:boolean-valued-primitive? name) (and (eq? mode 'metadata) boolean?) label)))
    (check-false (compiler:foldable? name) label)
    (check-false (compiler:foldable?/legacy name) label)
    (check-false (compiler:repeatable-comparison-primitive? name) label)
    (for ([argc '(0 1 2 3 6)])
      (check-false (compiler:discardable-primitive-call? name argc) label))
    (define (unexpected-legacy) (error 'fixnum-migration "unexpected legacy lookup for ~s" key))
    (parameterize ([current-primitive-arity-mode 'metadata]
                   [current-primitive-single-result-mode 'metadata]
                   [current-primitive-boolean-result-mode 'metadata])
      (check-equal? (primitive-arity-ref key unexpected-legacy) arity label)
      (check-true (primitive-single-result-ref key unexpected-legacy) label)
      (when boolean? (check-true (primitive-boolean-result-ref key unexpected-legacy) label)))))

;; simplify : datum? symbol? -> datum?
;;   Observe one simplifier pass under a selected single-result policy.
(define (simplify source mode)
  (parameterize ([current-primitive-arity-mode 'compare]
                 [current-primitive-single-result-mode mode])
    (compiler:reset-counter!)
    (define input (compiler:parse (compiler:unexpand (topexpand (datum->syntax #f source)))))
    (compiler:unparse-all (compiler:unparse-LFE (compiler:simplify-LFE input)))))

(test-case "bound queries can be forwarded through a single-value let"
  (for ([name (in-list fixnum-single-refinements)])
    (define source `(lambda () (let ([bound (,name)]) bound)))
    (define before (simplify source 'legacy))
    (define after (simplify source 'metadata))
    (check-not-false (memq 'let-values (flatten before)))
    (check-equal? (simplify source 'compare) before)
    (check-equal? after `(#%expression (λ () (,name))))
    (printf "fixnum bound ~s: legacy ~s, metadata ~s\n" name before after)))

(test-case "canonical renames carry the proofs and unrelated or foreign bindings lack them"
  (for ([alias (list (cons #'renamed-fx- 'fx-) (cons #'renamed-fx< 'fx<)
                     (cons #'renamed-most-positive-fixnum 'most-positive-fixnum))])
    (define id (car alias))
    (define name (cdr alias))
    (check-equal? (compiler:primitive-arity id) (cdr (assq name fixnum-arities)))
    (check-true (compiler:single-valued-primitive? (variable id)))
    (check-equal? (compiler:boolean-valued-primitive? (variable id)) (eq? name 'fx<)))
  (check-false (compiler:primitive-arity foreign-fx-id))
  (check-false (compiler:single-valued-primitive? (variable foreign-fx-id)))
  (check-false (compiler:boolean-valued-primitive? (variable foreign-fx-id)))
  (check-false (compiler:primitive-arity #'native-most-positive-fixnum))
  (check-false (compiler:single-valued-primitive? (variable #'native-most-positive-fixnum)))
  (define aliased-comparison #'renamed-fx<)
  (parameterize ([current-provider-owned-primitive-aliases (seteq 'fx<)])
    (check-false (compiler:primitive-arity aliased-comparison))
    (check-false (compiler:single-valued-primitive? (variable aliased-comparison)))
    (check-false (compiler:boolean-valued-primitive? (variable aliased-comparison))))
  (dynamic-wind
    void
    (lambda ()
      (parameterize ([current-ffi-foreigns (list (foreign 'fx< "probe" "foreignFxLess" '(value value) '(value)))])
        (compiler:reset-ffi-primitives)
        (check-equal? (compiler:primitive-arity 'fx<) 2)
        (check-false (compiler:primitive-arity aliased-comparison))
        (check-false (compiler:single-valued-primitive? (variable aliased-comparison)))
        (check-false (compiler:boolean-valued-primitive? (variable aliased-comparison)))))
    compiler:reset-ffi-primitives))
