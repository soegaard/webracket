#lang racket/base

(require rackunit racket/list racket/match racket/set
         (only-in racket/mutability [mutable-box? renamed-mutable-box?] [immutable-hash? renamed-immutable-hash?])
         (only-in racket/base [hash-eq? renamed-hash-eq?])
         "support/primitive-mutability-predicate-cases.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-arity.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-boolean-result.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-single-result.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-fold.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-semantics.rkt"
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-ffi-foreigns current-provider-owned-primitive-aliases)
         (only-in "../pkgs/webracket-lib/compiler/private/structs.rkt" foreign)
         (prefix-in compiler: (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                                      parse unexpand simplify-LFE unparse-all unparse-LFE reset-counter!
                                      primitive-arity primitive-arity/legacy
                                      single-valued-primitive? single-valued-primitive?/legacy
                                      boolean-valued-primitive? foldable?/legacy partial-foldable?
                                      discardable-primitive-call? repeatable-comparison-primitive? reset-ffi-primitives))
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand))

;; simplify : datum? positive-integer? symbol? -> datum?
;;   Capture printable IR under the selected migration policies.
(define (simplify source passes mode)
  (parameterize ([current-primitive-arity-mode mode]
                 [current-primitive-single-result-mode mode]
                 [current-primitive-boolean-result-mode mode]
                 [current-primitive-fold-mode mode])
    (compiler:reset-counter!)
    (define input (compiler:parse (compiler:unexpand (topexpand (datum->syntax #f source)))))
    (compiler:unparse-all
     (compiler:unparse-LFE
      (for/fold ([tree input]) ([_ (in-range passes)]) (compiler:simplify-LFE tree))))))

(test-case "the independent baseline covers all sixteen predicates"
  (check-equal? (length mutability-predicate-primitives) 16)
  (for ([name (in-list mutability-predicate-primitives)])
    (define arity (compiler:primitive-arity/legacy name))
    (define single? (compiler:single-valued-primitive?/legacy name))
    (define boolean?
      (parameterize ([current-primitive-boolean-result-mode 'legacy])
        (compiler:boolean-valued-primitive? name)))
    (define partial? (and (compiler:partial-foldable? name) #t))
    (check-equal? arity 1 (symbol->string name))
    (check-true single? (symbol->string name))
    (check-false boolean? (symbol->string name))
    (check-false (compiler:foldable?/legacy name))
    (check-equal? partial? (and (assq name literal-mutability-examples) #t))
    (printf "mutability baseline ~s: arity ~s, one result ~s, boolean ~s, partial ~s\n"
            name arity single? boolean? partial?)))

(define renamed-predicates (list #'renamed-mutable-box? #'renamed-immutable-hash? #'renamed-hash-eq?))

(test-case "the arity and single-result adapters reproduce the independent legacy answers"
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-arity-mode mode]
                   [current-primitive-single-result-mode mode])
      (for ([name (in-list mutability-predicate-primitives)])
        (check-equal? (compiler:primitive-arity name) (compiler:primitive-arity/legacy name))
        (check-equal? (compiler:single-valued-primitive? name) (compiler:single-valued-primitive?/legacy name)))
      (for ([reference (in-list renamed-predicates)])
        (check-equal? (compiler:primitive-arity reference) 1)
        (check-true (compiler:single-valued-primitive? reference)))))
  (parameterize ([current-primitive-arity-mode 'metadata]
                 [current-primitive-single-result-mode 'metadata])
    (for ([name (in-list mutability-predicate-primitives)])
      (define key (list 'core name))
      (define (unexpected-fallback) (error 'legacy "unexpected fallback for ~s" key))
      (check-equal? (primitive-arity-ref key unexpected-fallback) 1)
      (check-true (primitive-single-result-ref key unexpected-fallback)))))

(define constructor-and-contract-controls
  '((immutable? (make-string -1))
    (immutable? (box (mark 'box)))
    (mutable-box? (box (mark 'box)))
    (immutable-box? (box-immutable (mark 'box)))
    (immutable-vector? (make-vector (mark 'size) (mark 'fill)))
    (mutable-vector? (vector (mark 'entry)))
    (mutable-string? (string-copy (mark 'source)))
    (immutable-string? (string->immutable-string (mark 'source)))
    (mutable-bytes? (bytes (mark 'byte)))
    (immutable-bytes? (bytes (mark 'byte)))
    (begin (hash-eq? #f) 'done)
    (immutable? (quote (1 2)))))

(test-case "record independent literal, constructor and contract IR"
  (check-equal? (length literal-mutability-examples) 9)
  (for ([row (in-list literal-mutability-examples)])
    (match-define (list _ source expected) row)
    (define actual (simplify `(lambda () ,source) 1 'legacy))
    (check-equal? actual `(#%expression (λ () (quote ,expected))))
    (printf "mutability literal baseline ~s => ~s\n" source actual))
  (for ([row (in-list literal-mutability-refusals)])
    (match-define (list name source _) row)
    (define actual (simplify `(lambda () ,source) 1 'legacy))
    (check-not-false (memq name (flatten actual)))
    (printf "mutability refusal baseline ~s => ~s\n" source actual))
  (for ([source (in-list constructor-and-contract-controls)])
    (define actual (simplify `(lambda (mark) ,source) 1 'legacy))
    (printf "mutability context baseline ~s => ~s\n" source actual))
  (check-not-false (memq 'make-string (flatten (simplify '(lambda () (immutable? (make-string -1))) 1 'legacy))))
  (check-not-false (memq 'hash-eq? (flatten (simplify '(lambda () (begin (hash-eq? #f) 'done)) 1 'legacy)))))

(test-case "boolean proofs refine the sixteen normal results while preserving calls"
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-boolean-result-mode mode])
      (for ([name (in-list mutability-predicate-primitives)])
        (check-equal? (compiler:boolean-valued-primitive? name) (eq? mode 'metadata) (symbol->string name))
        (check-false (compiler:discardable-primitive-call? name 1))
        (check-false (compiler:repeatable-comparison-primitive? name)))
      (for ([reference (in-list renamed-predicates)])
        (check-equal? (compiler:boolean-valued-primitive? reference) (eq? mode 'metadata)))))
  (for ([name (in-list hash-kind-predicates)])
    (define source `(lambda (x) (begin (,name x) 'done)))
    (define before (simplify source 2 'legacy))
    (check-not-false (memq name (flatten before)))
    (for ([mode '(compare metadata)])
      (check-equal? (simplify source 2 mode) before))))

(test-case "literal, constructor and contract IR agrees in all modes"
  (define sources
    (append (map (lambda (row) `(lambda () ,(cadr row)))
                 (append literal-mutability-examples literal-mutability-refusals))
            (map (lambda (source) `(lambda (mark) ,source)) constructor-and-contract-controls)
            '((lambda (immutable?) (immutable? '#(1)))
              (lambda (h) (let ([r (hash-eq? h)]) r)))))
  (for* ([source (in-list sources)] [passes '(1 2)])
    (define before (simplify source passes 'legacy))
    (for ([mode '(compare metadata)])
      (check-equal? (simplify source passes mode) before (format "~s after ~a in ~a" source passes mode)))))

(test-case "only the nine reviewed signatures and literal permissions are projected"
  (define rewrites (make-primitive-literal-predicate-rewrite-table primitive-semantics-table))
  (check-equal? rewrites
                (for/hash ([row (in-list literal-mutability-examples)])
                  (values (list 'core (car row)) #t)))
  (for ([key (in-hash-keys rewrites)])
    (check-true (primitive-literal-predicate-rewrite? key (lambda () (error 'legacy "unexpected fallback")))))
  (for ([name '(hash? immutable-hash? mutable-hash? hash-eq? box? unbox)])
    (check-false (primitive-literal-predicate-rewrite? (list 'core name) (lambda () #f))))
  (define key '(core immutable?))
  (define entry (primitive-semantics-ref primitive-semantics-table key))
  (match-define (list signature) (primitive-semantics-signatures entry))
  (for ([mutant (in-list
                 (list (struct-copy primitive-semantics entry [rewrites '()])
                       (struct-copy primitive-semantics entry [binding '(provider alternate immutable?)])
                       (struct-copy primitive-semantics entry [lowering 'immutable-box?])
                       (struct-copy primitive-semantics entry
                         [signatures (list (struct-copy primitive-signature signature
                                             [arguments (list (primitive-argument 'v 'hash))]))])))])
    (define invalid (make-primitive-literal-predicate-rewrite-table (hash-set primitive-semantics-table key mutant)))
    (check-false (primitive-literal-predicate-rewrite? key (lambda () #t) #:rewrites invalid))
    (parameterize ([current-primitive-fold-mode 'compare])
      (check-exn #rx"literal-predicate rewrite disagreement"
                 (lambda () (primitive-literal-predicate-rewrite? key (lambda () #t) #:rewrites invalid))))))

(test-case "same-named provider and FFI calls keep their own bindings"
  ;; check-exclusions! : -> void?
  ;;   Assert that the core proofs and literal rule leave these calls alone.
  (define (check-exclusions!)
    (check-false (compiler:single-valued-primitive? 'immutable?))
    (check-false (compiler:boolean-valued-primitive? 'immutable?))
    (check-not-false (memq 'immutable? (flatten (simplify '(lambda () (immutable? '#(1))) 2 'metadata)))))
  (parameterize ([current-provider-owned-primitive-aliases (seteq 'immutable?)])
    (check-exclusions!))
  (dynamic-wind
    void
    (lambda ()
      (parameterize ([current-ffi-foreigns (list (foreign 'immutable? "probe" "foreignImmutable" '(value) '(value)))])
        (compiler:reset-ffi-primitives)
        (check-exclusions!)))
    compiler:reset-ffi-primitives))
