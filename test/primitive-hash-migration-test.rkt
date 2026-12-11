#lang racket/base

(require (only-in "support/primitive-reflection-reference.rkt"
                  enable-primitive-reflection-reference!))
(enable-primitive-reflection-reference!)

(require rackunit racket/list racket/match racket/set
         (only-in racket/base [hash renamed-hash] [hash-empty? renamed-hash-empty?]
                  [hash-set! renamed-hash-set!] [hash-ref-key renamed-hash-ref-key])
         "support/primitive-hash-cases.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-arity.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-single-result.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-boolean-result.rkt"
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-ffi-foreigns current-provider-owned-primitive-aliases)
         (only-in "../pkgs/webracket-lib/compiler/private/structs.rkt" foreign)
         (prefix-in compiler: (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                                      parse unexpand simplify-LFE unparse-all unparse-LFE reset-counter!
                                      primitive-arity primitive-arity/legacy
                                      single-valued-primitive? single-valued-primitive?/legacy
                                      primitive-direct-call-args primitive-inline-spec-ref
                                      primitive-inline-spec-covers-arity? boolean-valued-primitive?
                                      discardable-primitive-call? repeatable-comparison-primitive?
                                      reset-ffi-primitives))
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand))

;; simplify : datum? positive-integer? symbol? symbol? symbol? -> datum?
;;   Observe one combination of arity and result policies in printable IR.
(define (simplify source passes arity-mode result-mode boolean-mode)
  (parameterize ([current-primitive-arity-mode arity-mode]
                 [current-primitive-single-result-mode result-mode]
                 [current-primitive-boolean-result-mode boolean-mode])
    (compiler:reset-counter!)
    (define input (compiler:parse (compiler:unexpand (topexpand (datum->syntax #f source)))))
    (compiler:unparse-all
     (compiler:unparse-LFE
      (for/fold ([tree input]) ([_ (in-range passes)]) (compiler:simplify-LFE tree))))))

;; one-value-context : symbol? list? -> datum?
;;   Put the application in a binding that checks its result count.
(define (one-value-context name args)
  `(lambda ,args (let ([result (,name ,@args)]) result)))

(define result-contexts
  (for/list ([name (in-list (append hash-single-result-refinements hash-lookup-primitives))])
    (define arity (cdr (assq name hash-operation-arities)))
    (cons name (one-value-context name (take '(table key value) (if (list? arity) (last arity) arity))))))

(define effect-contexts
  '((lambda (mark) (hash (mark 'key) (mark 'value) (mark 'unpaired)))
    (lambda (h key) (begin (hash-has-key? h key) 'done))
    (lambda (h key value) (begin (hash-set! h key value) 'done))
    (lambda (h) (boolean=? (hash-empty? h) (hash-empty? h)))))

(test-case "record the independent arity and result baseline for all twenty-four hash operations"
  (check-equal? (length hash-operation-arities) 24)
  (parameterize ([current-primitive-boolean-result-mode 'legacy])
    (for ([entry (in-list hash-operation-arities)])
      (define name (car entry))
      (define arity (compiler:primitive-arity/legacy name))
      (define single? (compiler:single-valued-primitive?/legacy name))
      (define boolean? (compiler:boolean-valued-primitive? name))
      (check-equal? arity (cdr entry) (symbol->string name))
      (check-equal? single? (not (memq name (append hash-single-result-refinements hash-lookup-primitives)))
                    (symbol->string name))
      (check-false boolean? (symbol->string name))
      (printf "hash baseline ~s: arity ~s, one result ~s, boolean ~s\n" name arity single? boolean?))))

(test-case "record the independent optional direct lowering"
  (parameterize ([current-primitive-arity-mode 'legacy])
    (for ([entry (in-list hash-operation-arities)] #:when (list? (cdr entry)))
      (define name (car entry))
      (define arity (cdr entry))
      (check-true (compiler:primitive-inline-spec-covers-arity? (compiler:primitive-inline-spec-ref name) arity))
      (for ([argc (in-list arity)])
        (define args (take '(a b c) argc))
        (define actual (compiler:primitive-direct-call-args name args))
        (check-equal? actual (append args (make-list (- (last arity) argc) '(global.get $missing))))
        (printf "hash optional baseline ~s/~a: ~s\n" name argc actual)))))

(test-case "all hash arities and optional direct lowering agree across modes"
  (for ([entry (in-list hash-operation-arities)])
    (define name (car entry))
    (define arity (cdr entry))
    (parameterize ([current-primitive-arity-mode 'metadata])
      (check-equal? (primitive-arity-ref (list 'core name) (lambda () (error 'legacy "unexpected fallback")))
                    arity (symbol->string name)))
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-arity-mode mode])
        (check-equal? (compiler:primitive-arity name) arity (symbol->string name))
        (when (list? arity)
          (for ([argc (in-list arity)])
            (define args (take '(a b c) argc))
            (check-equal? (compiler:primitive-direct-call-args name args)
                          (append args (make-list (- (last arity) argc) '(global.get $missing))))))))))

(test-case "record the independent single-value and effect contexts"
  (for ([entry (in-list result-contexts)])
    (define before (simplify (cdr entry) 1 'legacy 'legacy 'legacy))
    (check-not-false (memq 'let-values (flatten before)) (symbol->string (car entry)))
    (printf "hash result baseline ~s: ~s\n" (car entry) before))
  (for ([source (in-list effect-contexts)])
    (printf "hash effect baseline ~s: ~s\n" source (simplify source 2 'legacy 'legacy 'legacy))))

(test-case "arity adoption preserves the single-value and effect contexts"
  (for* ([source (in-list (append (map cdr result-contexts) effect-contexts))]
         [passes '(1 2)])
    (define before (simplify source passes 'legacy 'legacy 'legacy))
    (for ([mode '(compare metadata)])
      (check-equal? (simplify source passes mode 'legacy 'legacy) before))))

(test-case "single-result lookup adopts twenty-two reviewed calls and excludes both fallbacks"
  (for ([name (in-list hash-operation-primitives)])
    (define legacy (compiler:single-valued-primitive?/legacy name))
    (define known? (not (memq name hash-lookup-primitives)))
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-single-result-mode mode])
        (check-equal? (compiler:single-valued-primitive? name)
                      (if (eq? mode 'metadata) known? legacy) (symbol->string name))))
    (parameterize ([current-primitive-single-result-mode 'metadata])
      (define used-legacy? #f)
      (define (legacy-result)
        (set! used-legacy? #t)
        legacy)
      (check-equal? (primitive-single-result-ref (list 'core name) legacy-result) known?)
      (check-equal? used-legacy? (not known?)))))

(test-case "renamed hash imports use the same arity and result facts"
  (for ([id (in-list (list #'renamed-hash #'renamed-hash-empty? #'renamed-hash-set! #'renamed-hash-ref-key))]
        [name '(hash hash-empty? hash-set! hash-ref-key)])
    (check-equal? (compiler:primitive-arity id) (cdr (assq name hash-operation-arities)))
    (check-equal? (compiler:single-valued-primitive? id) (not (memq name hash-lookup-primitives)))))

(test-case "result proofs remove only trivial bindings after known single-valued operations"
  (for* ([entry (in-list result-contexts)] [passes '(1 2)])
    (define name (car entry))
    (define source (cdr entry))
    (define before (simplify source passes 'legacy 'legacy 'legacy))
    (check-equal? (simplify source passes 'compare 'compare 'legacy) before)
    (define after (simplify source passes 'metadata 'metadata 'legacy))
    (cond
      [(memq name hash-single-result-refinements)
       (match-define `(lambda ,args (let ([result ,call]) result)) source)
       (check-equal? after `(#%expression (λ ,args ,call)))]
      [else (check-equal? after before)]))
  (for ([source (in-list effect-contexts)])
    (check-equal? (simplify source 2 'metadata 'metadata 'legacy)
                  (simplify source 2 'legacy 'legacy 'legacy))))

(test-case "boolean results refine only the two checked predicates"
  (for ([entry (in-list hash-operation-arities)])
    (define name (car entry))
    (define arity (cdr entry))
    (define predicate? (and (memq name hash-boolean-result-primitives) #t))
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-boolean-result-mode mode])
        (check-equal? (compiler:boolean-valued-primitive? name) (and (eq? mode 'metadata) predicate?))
        (check-false (compiler:repeatable-comparison-primitive? name))
        (for ([argc (in-list (cond [(arity-at-least? arity) '(0 1 2 6)]
                                  [(list? arity) arity]
                                  [else (list arity)]))])
          (check-false (compiler:discardable-primitive-call? name argc))))))
  (check-true (compiler:boolean-valued-primitive? #'renamed-hash-empty?))
  (check-false (compiler:boolean-valued-primitive? #'renamed-hash-ref-key))
  (for ([source (in-list effect-contexts)])
    (check-equal? (simplify source 2 'metadata 'metadata 'metadata)
                  (simplify source 2 'legacy 'legacy 'legacy))))

(test-case "provider and FFI aliases use their own arity and result facts"
  (parameterize ([current-provider-owned-primitive-aliases (seteq 'hash-empty?)])
    (check-false (compiler:primitive-arity #'renamed-hash-empty?))
    (check-false (compiler:single-valued-primitive? 'hash-empty?))
    (check-false (compiler:boolean-valued-primitive? 'hash-empty?)))
  (dynamic-wind
    void
    (lambda ()
      (parameterize ([current-ffi-foreigns (list (foreign 'hash-empty? "probe" "foreignHashEmpty"
                                                         '(value value) '(value)))])
        (compiler:reset-ffi-primitives)
        (check-equal? (compiler:primitive-arity 'hash-empty?) 2)
        (check-false (compiler:single-valued-primitive? 'hash-empty?))
        (check-false (compiler:boolean-valued-primitive? 'hash-empty?))))
    compiler:reset-ffi-primitives))
