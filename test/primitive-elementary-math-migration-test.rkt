#lang racket/base

(require (only-in "support/primitive-reflection-reference.rkt"
                  enable-primitive-reflection-reference!))
(enable-primitive-reflection-reference!)

(require rackunit racket/format racket/list racket/set
         (only-in racket/base [exact? renamed-exact?] [sqrt renamed-sqrt]
                  [rationalize renamed-rationalize] [log renamed-log] [atan renamed-atan])
         (only-in racket/math [nan? renamed-nan?])
         "support/primitive-elementary-math-cases.rkt"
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
                                      reset-ffi-primitives simplify-primitive-identifier))
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand))

(module foreign-provider racket/base
  (provide foreign-rationalize-id)
  (define (rationalize x) (values x 'extra))
  (define foreign-rationalize-id #'rationalize))
(require (submod "." foreign-provider))

;; simplify : datum? symbol? symbol? -> datum?
;;   Observe one simplifier pass under the selected proof policies.
(define (simplify source single-mode boolean-mode)
  (parameterize ([current-primitive-arity-mode 'compare]
                 [current-primitive-single-result-mode single-mode]
                 [current-primitive-boolean-result-mode boolean-mode])
    (compiler:reset-counter!)
    (define input (compiler:parse (compiler:unexpand (topexpand (datum->syntax #f source)))))
    (compiler:unparse-all (compiler:unparse-LFE (compiler:simplify-LFE input)))))

(test-case "legacy, comparison, and metadata modes expose the reviewed facts"
  (check-equal? (length elementary-math-arities) 26)
  (check-equal? (length elementary-math-single-refinements) 16)
  (check-equal? (length elementary-math-boolean-primitives) 5)
  (for ([spec (in-list elementary-math-arities)])
    (define name (car spec))
    (define key (list 'core name))
    (define arity (cdr spec))
    (define legacy-single? (not (memq name elementary-math-single-refinements)))
    (define boolean? (and (memq name elementary-math-boolean-primitives) #t))
    (check-equal? (compiler:primitive-arity/legacy name) arity (~a name))
    (check-equal? (compiler:single-valued-primitive?/legacy name) legacy-single? (~a name))
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-arity-mode mode]
                     [current-primitive-single-result-mode mode]
                     [current-primitive-boolean-result-mode mode])
        (check-equal? (compiler:primitive-arity name) arity (~a name))
        (check-equal? (compiler:single-valued-primitive? name) (or (eq? mode 'metadata) legacy-single?) (~a name))
        (check-equal? (compiler:boolean-valued-primitive? name) (and (eq? mode 'metadata) boolean?) (~a name))))
    (check-equal? (and (compiler:foldable? name) #t) (and (compiler:foldable?/legacy name) #t) (~a name))
    (check-false (compiler:repeatable-comparison-primitive? name) (~a name))
    (for ([argc (in-range 3)])
      (check-false (compiler:discardable-primitive-call? name argc) (~a name)))
    (parameterize ([current-primitive-arity-mode 'metadata]
                   [current-primitive-single-result-mode 'metadata]
                   [current-primitive-boolean-result-mode 'metadata])
      (define (unexpected-legacy) (error 'elementary-math "unexpected legacy lookup for ~s" key))
      (check-equal? (primitive-arity-ref key unexpected-legacy) arity (~a name))
      (check-true (primitive-single-result-ref key unexpected-legacy) (~a name))
      (when boolean? (check-true (primitive-boolean-result-ref key unexpected-legacy) (~a name))))))

(test-case "the single-result refinements preserve binding identity and retain each call"
  (define forwarded '())
  (for* ([name (in-list elementary-math-single-refinements)]
         [argc (in-list (let ([arity (cdr (assq name elementary-math-arities))])
                          (if (list? arity) arity (list arity))))])
    (define args (take '(x y) argc))
    (define source `(lambda ,args (let ([result (,name ,@args)]) result)))
    (define before (simplify source 'legacy 'legacy))
    (define after (simplify source 'metadata 'legacy))
    (check-not-false (memq 'let-values (flatten before)) (~a name))
    (check-equal? (simplify source 'compare 'compare) before (~a name))
    (cond
      [(compiler:simplify-primitive-identifier name)
       (check-equal? after `(#%expression (λ ,args (,name ,@args))) (~a name))
       (set! forwarded (cons (cons name argc) forwarded))]
      [else (check-equal? after before (~a name))])
    (printf "elementary math forwarding ~s/~a: legacy ~s, metadata ~s\n" name argc before after))
  (check-equal? (length forwarded) 15))

(test-case "comparison keeps the existing evaluation and shadowing decisions"
  (for ([source '((lambda (x) (boolean=? (exact? x) (exact? x)))
                  (lambda (x) (begin (nan? x) 'done))
                  (lambda (x) (let ([sqrt (lambda (_) (values 1 2))])
                                (let ([result (sqrt x)]) result)))
                  (lambda (x) (list (real-part (sqrt x)) (atan 0 x))))])
    (define before (simplify source 'legacy 'legacy))
    (check-equal? (simplify source 'compare 'compare) before)
    (check-equal? (simplify source 'metadata 'metadata) before)))

(test-case "arity and result proofs follow canonical renames and exclude provider and FFI names"
  (for ([alias (list (cons #'renamed-exact? 'exact?) (cons #'renamed-nan? 'nan?)
                     (cons #'renamed-sqrt 'sqrt) (cons #'renamed-rationalize 'rationalize)
                     (cons #'renamed-log 'log) (cons #'renamed-atan 'atan))])
    (define id (car alias))
    (define name (cdr alias))
    (check-equal? (compiler:primitive-arity id) (cdr (assq name elementary-math-arities)) (~a name))
    (check-true (compiler:single-valued-primitive? (variable id)) (~a name))
    (check-equal? (compiler:boolean-valued-primitive? (variable id))
                  (and (memq name elementary-math-boolean-primitives) #t) (~a name)))
  (check-false (compiler:primitive-arity foreign-rationalize-id))
  (check-false (compiler:single-valued-primitive? (variable foreign-rationalize-id)))
  (check-false (compiler:boolean-valued-primitive? (variable foreign-rationalize-id)))
  (define exactness #'renamed-exact?)
  (parameterize ([current-provider-owned-primitive-aliases (seteq 'exact?)])
    (check-false (compiler:primitive-arity exactness))
    (check-false (compiler:single-valued-primitive? (variable exactness)))
    (check-false (compiler:boolean-valued-primitive? (variable exactness))))
  (dynamic-wind
    void
    (lambda ()
      (parameterize ([current-ffi-foreigns (list (foreign 'exact? "probe" "foreignExact" '(value value) '(value)))])
        (compiler:reset-ffi-primitives)
        (check-equal? (compiler:primitive-arity 'exact?) 2)
        (check-false (compiler:primitive-arity exactness))
        (check-false (compiler:single-valued-primitive? (variable exactness)))
        (check-false (compiler:boolean-valued-primitive? (variable exactness)))))
    compiler:reset-ffi-primitives))
