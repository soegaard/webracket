#lang racket/base

(require (only-in "support/primitive-reflection-reference.rkt"
                  enable-primitive-reflection-reference!))
(enable-primitive-reflection-reference!)

(require rackunit racket/list racket/match racket/set
         (only-in racket/base [unbox renamed-unbox] [vector-copy! renamed-vector-copy!] [bytes-ref renamed-bytes-ref])
         "support/primitive-collection-cases.rkt"
         (only-in "support/primitive-pair-selector-cases.rkt" pair-literal-accessor-examples)
         "../pkgs/webracket-lib/compiler/private/primitive-arity.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-single-result.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-boolean-result.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-fold.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-semantics.rkt"
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-ffi-foreigns current-provider-owned-primitive-aliases)
         (only-in "../pkgs/webracket-lib/compiler/private/structs.rkt" foreign)
         (prefix-in compiler: (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                                      parse unexpand simplify-LFE unparse-all unparse-LFE reset-counter!
                                      primitive-arity primitive-arity/legacy
                                      primitive-direct-call-args primitive-inline-spec-ref
                                      primitive-inline-spec-kind primitive-inline-spec-covers-arity? single-valued-primitive?
                                      single-valued-primitive?/legacy boolean-valued-primitive?
                                      reset-ffi-primitives))
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand))

;; simplify : datum? positive-integer? symbol? symbol? -> datum?
;;   Return printable IR under the requested fold and result policies.
(define (simplify source passes [fold-mode 'legacy] [result-mode 'legacy])
  (parameterize ([current-primitive-fold-mode fold-mode]
                 [current-primitive-single-result-mode result-mode]
                 [current-primitive-boolean-result-mode result-mode])
    (compiler:reset-counter!)
    (define input (compiler:parse (compiler:unexpand (topexpand (datum->syntax #f source)))))
    (compiler:unparse-all
     (compiler:unparse-LFE
      (for/fold ([tree input]) ([_ (in-range passes)]) (compiler:simplify-LFE tree))))))

(test-case "independent collection arity and result baseline"
  (check-equal? (length collection-primitives) 20)
  (for ([entry (in-list collection-arities)])
    (define name (car entry))
    (define old-arity (compiler:primitive-arity/legacy name))
    (define old-result (compiler:single-valued-primitive?/legacy name))
    (check-equal? old-arity (cdr entry) (symbol->string name))
    (check-equal? old-result (not (memq name collection-result-refinements)) (symbol->string name))
    (printf "collection baseline ~s: arity ~s, one result ~s\n" name old-arity old-result))
  (parameterize ([current-primitive-boolean-result-mode 'legacy])
    (check-false (compiler:boolean-valued-primitive? 'vector-empty?))))

(test-case "the independent optional lowering pads each omitted slot"
  (parameterize ([current-primitive-arity-mode 'legacy])
    (for ([entry (in-list collection-arities)] #:when (list? (cdr entry)))
      (define name (car entry))
      (define arities (cdr entry))
      (check-equal? (compiler:primitive-inline-spec-kind (compiler:primitive-inline-spec-ref name)) 'optional)
      (for ([argc (in-list arities)])
        (define args (take '(a b c d e) argc))
        (define expected (append args (make-list (- (last arities) argc) '(global.get $missing))))
        (define actual (compiler:primitive-direct-call-args name args))
        (check-equal? actual expected (format "~a/~a" name argc))
        (printf "collection optional ~s/~a: ~s\n" name argc actual)))))

(test-case "the independent simplifier keeps both trivial bindings"
  (for ([row (in-list collection-result-repros)])
    (match-define (list name source _ _) row)
    (match-define `(lambda (,argument) (let ([r (,op ,operand)]) r)) source)
    (define actual (simplify source 1))
    (check-equal? actual `(#%expression (λ (,argument) (let-values ([(r) (,op ,operand)]) r))))
    (printf "collection result repro ~s: ~s\n" name actual)))

(test-case "the independent literal folds retain their answers and refusals"
  (check-equal? (length literal-accessor-examples) 7)
  (for ([row (in-list literal-accessor-examples)])
    (match-define (list _ call result) row)
    (define actual (simplify `(lambda () ,call) 1))
    (check-equal? actual `(#%expression (λ () (quote ,result))) (format "~s" call))
    (printf "collection literal ~s: ~s\n" call actual))
  (for ([row (in-list literal-accessor-refusals)])
    (match-define (list name call) row)
    (define actual (simplify `(lambda () ,call) 1))
    (check-not-false (memq name (flatten actual)) (format "~s" call))
    (printf "collection refusal ~s: ~s\n" call actual)))

(test-case "all collection arities and optional call shapes match the legacy path"
  (for ([entry (in-list collection-arities)])
    (define name (car entry))
    (define expected (cdr entry))
    (check-equal? (primitive-arity-ref (list 'core name) (lambda () (error 'legacy "unexpected fallback")))
                  expected)
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-arity-mode mode])
        (check-equal? (compiler:primitive-arity name) expected)
        (when (list? expected)
          (check-true (compiler:primitive-inline-spec-covers-arity? (compiler:primitive-inline-spec-ref name) expected))
          (for ([argc (in-list expected)])
            (define args (take '(a b c d e) argc))
            (check-equal? (compiler:primitive-direct-call-args name args)
                          (append args (make-list (- (last expected) argc) '(global.get $missing)))))))))
  (for ([reference (in-list (list #'renamed-unbox #'renamed-vector-copy! #'renamed-bytes-ref))]
        [name '(unbox vector-copy! bytes-ref)])
    (check-equal? (compiler:primitive-arity reference) (cdr (assq name collection-arities)))))

(test-case "the approved collection calls return one value and vector-empty? returns a boolean"
  (for ([name (in-list collection-primitives)])
    (define old-result (compiler:single-valued-primitive?/legacy name))
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-single-result-mode mode]
                     [current-primitive-boolean-result-mode mode])
        (check-equal? (compiler:single-valued-primitive? name) (or old-result (eq? mode 'metadata)))
        (check-equal? (compiler:boolean-valued-primitive? name)
                      (and (eq? name 'vector-empty?) (eq? mode 'metadata)))))
    (printf "collection result ~s: legacy one ~s, metadata one ~s, metadata boolean ~s\n"
            name old-result (compiler:single-valued-primitive? name) (compiler:boolean-valued-primitive? name)))
  (for ([reference (in-list (list #'renamed-unbox #'renamed-vector-copy! #'renamed-bytes-ref))])
    (check-true (compiler:single-valued-primitive? reference))))

(test-case "the stronger single-result proofs remove both trivial bindings and keep the calls"
  (for* ([row (in-list collection-result-repros)] [passes '(1 2)])
    (match-define (list name source _ _) row)
    (match-define `(lambda (,argument) (let ([r ,application]) r)) source)
    (define before (simplify source passes 'legacy 'legacy))
    (check-equal? (simplify source passes 'legacy 'compare) before)
    (check-equal? (simplify source passes 'legacy 'metadata) `(#%expression (λ (,argument) ,application)))
    (printf "collection optimized ~s after ~a passes: ~s\n"
            name passes (simplify source passes 'legacy 'metadata)))
  (define multi '(lambda (v) (let ([r (vector->values v)]) r)))
  (check-equal? (simplify multi 2 'legacy 'metadata) (simplify multi 2 'legacy 'legacy))
  (check-not-false (memq 'let-values (flatten (simplify multi 2 'legacy 'metadata)))))

(test-case "literal fold outcomes, refusals and constructor folds agree in all modes"
  (define calls
    (append (map cadr literal-accessor-examples) (map cadr literal-accessor-refusals)
            '((vector-length (vector (log 'a) (log 'b)))
              (vector-empty? (vector (log 'a)))
              (vector-ref (vector (log 'a) (log 'b)) 1)
              (let ([bytes-ref (lambda (b i) (values i b))]) (bytes-ref #"a" 0)))))
  (for* ([call (in-list calls)] [passes '(1 2)])
    (define source `(lambda (log) ,call))
    (define before (simplify source passes 'legacy 'metadata))
    (for ([mode '(compare metadata)])
      (check-equal? (simplify source passes mode 'metadata) before
                    (format "~s after ~a passes in ~a" call passes mode)))))

(test-case "only the reviewed literal accessor signatures and permissions are projected"
  (define projected (make-primitive-literal-accessor-rewrite-table primitive-semantics-table))
  (check-equal? projected
                (for/hash ([row (in-list (append literal-accessor-examples pair-literal-accessor-examples))])
                  (values (list 'core (car row)) #t)))
  (define key '(core bytes-ref))
  (define entry (primitive-semantics-ref primitive-semantics-table key))
  (define signature (car (primitive-semantics-signatures entry)))
  (for ([mutant
         (in-list
          (list (struct-copy primitive-semantics entry [rewrites '()])
                (struct-copy primitive-semantics entry [lowering 'vector-ref])
                (struct-copy primitive-semantics entry [binding '(provider alternate bytes-ref)])
                (struct-copy primitive-semantics entry
                  [signatures (list (struct-copy primitive-signature signature [requirements '()]))])
                (struct-copy primitive-semantics entry
                  [signatures (list (struct-copy primitive-signature signature [results '(values any)]))])))])
    (define rewrites (make-primitive-literal-accessor-rewrite-table (hash-set primitive-semantics-table key mutant)))
    (check-false (primitive-literal-accessor-rewrite? key (lambda () #t) #:rewrites rewrites))
    (parameterize ([current-primitive-fold-mode 'compare])
      (check-exn #rx"literal-accessor rewrite disagreement"
                 (lambda () (primitive-literal-accessor-rewrite? key (lambda () #t) #:rewrites rewrites)))))
  (check-false (primitive-literal-accessor-rewrite? '(core unbox) (lambda () #f))))

(test-case "provider-owned accessors and FFI collisions keep their calls"
  ;; check-exclusions! : -> void?
  ;;   Assert that the selected foreign or provider calls retain their behavior.
  (define (check-exclusions!)
    (check-false (compiler:single-valued-primitive? 'bytes-ref))
    (check-false (compiler:boolean-valued-primitive? 'vector-empty?))
    (for ([source '((lambda () (bytes-ref #"a" 0)) (lambda () (vector-empty? '#())))]
          [name '(bytes-ref vector-empty?)])
      (check-not-false (memq name (flatten (simplify source 2 'metadata 'metadata))))))
  (parameterize ([current-provider-owned-primitive-aliases (seteq 'bytes-ref 'vector-empty?)])
    (check-exclusions!))
  (dynamic-wind
    void
    (lambda ()
      (parameterize ([current-ffi-foreigns (list (foreign 'bytes-ref "probe" "foreignRef" '(value value) '(value))
                                              (foreign 'vector-empty? "probe" "foreignEmpty" '(value) '(value)))])
        (compiler:reset-ffi-primitives)
        (check-exclusions!)))
    compiler:reset-ffi-primitives))
