#lang racket/base

(require (only-in "support/primitive-reflection-reference.rkt"
                  enable-primitive-reflection-reference!))
(enable-primitive-reflection-reference!)

(require rackunit racket/list racket/set
         (only-in racket/base [string->bytes/utf-8 renamed-encode]
                  [keyword<? renamed-keyword<?] [string->uninterned-symbol renamed-uninterned])
         "support/primitive-text-cases.rkt"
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
                                      boolean-valued-primitive? foldable? discardable-primitive-call?
                                      repeatable-comparison-primitive? reset-ffi-primitives))
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand))

(module foreign-provider racket/base
  (provide foreign-keyword<?)
  (define (keyword<? x y) (values x y))
  (define foreign-keyword<? #'keyword<?))
(require (submod "." foreign-provider))

(test-case "twenty arities, twenty normal-result proofs and four boolean proofs use metadata"
  (check-equal? (length text-arities) 20)
  (check-equal? (length text-boolean-primitives) 4)
  (check-equal? (length text-single-refinements) 4)
  (for ([spec (in-list text-arities)])
    (define name (car spec))
    (define key (list 'core name))
    (define arity (cdr spec))
    (define legacy-single? (not (memq name text-single-refinements)))
    (define boolean? (and (memq name text-boolean-primitives) #t))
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
    (check-false (compiler:repeatable-comparison-primitive? name) label)
    (for ([count '(0 1 2 3 4 6)])
      (check-false (compiler:discardable-primitive-call? name count) label))
    (define (unexpected-legacy) (error 'text-migration "unexpected legacy lookup for ~s" key))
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

(test-case "the four refinements forward the call through a single-value let"
  (for ([name (in-list text-single-refinements)])
    (define source `(lambda (x) (let ([result (,name x)]) result)))
    (define prior (simplify source 'legacy))
    (define migrated (simplify source 'metadata))
    (define label (symbol->string name))
    (check-not-false (memq 'let-values (flatten prior)) label)
    (check-equal? (simplify source 'compare) prior label)
    (check-equal? migrated `(#%expression (λ (x) (,name x))) label)
    (printf "text single-result ~s: legacy ~s, metadata ~s\n" name prior migrated)))

(test-case "renamed core bindings are distinct from providers and FFI names"
  (for ([alias (list (cons #'renamed-encode 'string->bytes/utf-8)
                     (cons #'renamed-keyword<? 'keyword<?)
                     (cons #'renamed-uninterned 'string->uninterned-symbol))])
    (define id (car alias))
    (define name (cdr alias))
    (check-equal? (compiler:primitive-arity id) (cdr (assq name text-arities)))
    (check-true (compiler:single-valued-primitive? (variable id)))
    (check-equal? (compiler:boolean-valued-primitive? (variable id)) (eq? name 'keyword<?)))
  (define (check-ineligible id)
    (check-false (compiler:primitive-arity id))
    (check-false (compiler:single-valued-primitive? (variable id)))
    (check-false (compiler:boolean-valued-primitive? (variable id))))
  (check-ineligible foreign-keyword<?)
  (parameterize ([current-provider-owned-primitive-aliases (seteq 'keyword<?)])
    (check-ineligible #'renamed-keyword<?))
  (dynamic-wind
    void
    (lambda ()
      (parameterize ([current-ffi-foreigns (list (foreign 'keyword<? "probe" "foreignKeywordLess" '(value value) '(value)))])
        (compiler:reset-ffi-primitives)
        (check-equal? (compiler:primitive-arity 'keyword<?) 2)
        (check-ineligible #'renamed-keyword<?)))
    compiler:reset-ffi-primitives))
