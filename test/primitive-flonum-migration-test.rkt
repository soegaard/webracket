#lang racket/base

(require (only-in "support/primitive-reflection-reference.rkt"
                  enable-primitive-reflection-reference!))
(enable-primitive-reflection-reference!)

(require rackunit racket/list racket/set
         (only-in racket/flonum [fl/ renamed-fl/] [fl< renamed-fl<]
                  [flfloor renamed-flfloor] [flbit-field native-flbit-field])
         (only-in webracket/primitives [flbit-field renamed-flbit-field])
         "support/primitive-flonum-cases.rkt"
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
  (provide foreign-fl-id)
  (define (fl< x) (values x 'extra))
  (define foreign-fl-id #'fl<))
(require (submod "." foreign-provider))

(test-case "30 arities, 30 single-result proofs and five boolean results use metadata"
  (check-equal? (length flonum-arities) 30)
  (check-equal? (length flonum-boolean-primitives) 5)
  (check-equal? (length flonum-single-refinements) 12)
  (for ([spec (in-list flonum-arities)])
    (define name (car spec))
    (define key (list 'core name))
    (define arity (cdr spec))
    (define legacy-single? (not (memq name flonum-single-refinements)))
    (define boolean? (and (memq name flonum-boolean-primitives) #t))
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
    (define (unexpected-legacy) (error 'flonum-migration "unexpected legacy lookup for ~s" key))
    (parameterize ([current-primitive-arity-mode 'metadata]
                   [current-primitive-single-result-mode 'metadata]
                   [current-primitive-boolean-result-mode 'metadata])
      (check-equal? (primitive-arity-ref key unexpected-legacy) arity label)
      (check-true (primitive-single-result-ref key unexpected-legacy) label)
      (when boolean? (check-true (primitive-boolean-result-ref key unexpected-legacy) label)))))

;; simplify : datum? symbol? -> datum?
;;   Observe one simplifier pass under the selected result policy.
(define (simplify source mode)
  (parameterize ([current-primitive-arity-mode 'compare]
                 [current-primitive-single-result-mode mode])
    (compiler:reset-counter!)
    (define input (compiler:parse (compiler:unexpand (topexpand (datum->syntax #f source)))))
    (compiler:unparse-all (compiler:unparse-LFE (compiler:simplify-LFE input)))))

(test-case "the twelve refinements forward the call through a single-value let"
  (for ([name (in-list flonum-single-refinements)])
    (define args (take '(x y z) (cdr (assq name flonum-arities))))
    (define source `(lambda ,args (let ([value (,name ,@args)]) value)))
    (define before (simplify source 'legacy))
    (define after (simplify source 'metadata))
    (define label (symbol->string name))
    (check-not-false (memq 'let-values (flatten before)) label)
    (check-equal? (simplify source 'compare) before label)
    (check-equal? after `(#%expression (λ ,args (,name ,@args))) label)
    (printf "flonum single-result ~s: legacy ~s, metadata ~s\n" name before after)))

(test-case "flbit-field fallback agrees with Racket on full-width and partial fields"
  (for ([v '(1.0 -0.0 1.5)])
    (for ([range '((0 64) (52 63) (63 64) (51 52) (64 64))])
      (check-equal? (apply renamed-flbit-field v range)
                    (apply native-flbit-field v range))))
  (check-exn #rx"flbit-field: ending index is smaller than starting index\n  ending index: 9"
             (lambda () (renamed-flbit-field 1.0 64 9))))

(test-case "renamed bindings carry their reviewed facts and unrelated bindings lack those facts"
  (for ([alias (list (cons #'renamed-fl/ 'fl/) (cons #'renamed-fl< 'fl<)
                     (cons #'renamed-flfloor 'flfloor) (cons #'renamed-flbit-field 'flbit-field))])
    (define id (car alias))
    (define name (cdr alias))
    (check-equal? (compiler:primitive-arity id) (cdr (assq name flonum-arities)))
    (check-true (compiler:single-valued-primitive? (variable id)))
    (check-equal? (compiler:boolean-valued-primitive? (variable id)) (eq? name 'fl<)))
  (check-false (compiler:primitive-arity foreign-fl-id))
  (check-false (compiler:single-valued-primitive? (variable foreign-fl-id)))
  (check-false (compiler:boolean-valued-primitive? (variable foreign-fl-id)))
  (check-false (compiler:primitive-arity #'native-flbit-field))
  (check-false (compiler:single-valued-primitive? (variable #'native-flbit-field)))
  (define aliased-comparison #'renamed-fl<)
  (parameterize ([current-provider-owned-primitive-aliases (seteq 'fl<)])
    (check-false (compiler:primitive-arity aliased-comparison))
    (check-false (compiler:single-valued-primitive? (variable aliased-comparison)))
    (check-false (compiler:boolean-valued-primitive? (variable aliased-comparison))))
  (dynamic-wind
    void
    (lambda ()
      (parameterize ([current-ffi-foreigns (list (foreign 'fl< "probe" "foreignFlLess" '(value value) '(value)))])
        (compiler:reset-ffi-primitives)
        (check-equal? (compiler:primitive-arity 'fl<) 2)
        (check-false (compiler:primitive-arity aliased-comparison))
        (check-false (compiler:single-valued-primitive? (variable aliased-comparison)))
        (check-false (compiler:boolean-valued-primitive? (variable aliased-comparison)))))
    compiler:reset-ffi-primitives))
