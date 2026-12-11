#lang racket

(require rackunit
         (only-in "support/primitive-repeatability-cases.rkt" unary-repeatability-names)
         (only-in "support/unary-comparison-cases.rkt" new-repeatable-predicates)
         (only-in "support/typed-comparison-cases.rkt" typed-comparison-examples)
         (only-in "support/primitive-positional-predicate-cases.rkt" positional-predicate-names)
         "../pkgs/webracket-lib/compiler/private/primitive-repeatability.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-semantics.rkt"
         (prefix-in compiler: (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                                      parse unexpand simplify-LFE unparse-all unparse-LFE reset-counter!
                                      repeatable-comparison-primitive? repeatable-comparison-primitive?/legacy
                                      simplify-primitive-identifier reset-ffi-primitives))
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-provider-owned-primitive-aliases current-ffi-foreigns
                  current-debug-allocations? current-debug-procedures?)
         (only-in "../pkgs/webracket-lib/compiler/private/structs.rkt" foreign variable)
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand))

(module foreign-provider racket/base
  (provide fixnum-id)
  ;; fixnum? : any/c -> boolean?
  ;;   Supply an unrelated binding with the spelling of the core predicate.
  (define (fixnum? x) #t)
  (define fixnum-id #'fixnum?))
(require (submod "." foreign-provider) (only-in racket/base [fixnum? renamed-fixnum?]))

;; simplified : syntax? symbol? [boolean?] -> datum?
;;   Observe one or two real simplifier passes with stable generated names.
;; Optional again? defaults to #f: one pass.
(define (simplified source mode [again? #f])
  (parameterize ([current-primitive-repeatability-mode mode])
    (compiler:reset-counter!)
    (define input  (compiler:parse (compiler:unexpand (topexpand source))))
    (define result (compiler:simplify-LFE input))
    (compiler:unparse-all (compiler:unparse-LFE (if again? (compiler:simplify-LFE result) result)))))

(define repro #'(lambda (x) (boolean=? (fixnum? x) (fixnum? x))))

(test-case "baseline confirms the missed repeated-fixnum comparison fold"
  (define before (simplified repro 'legacy))
  (check-false (compiler:repeatable-comparison-primitive?/legacy 'fixnum?))
  (check-not-false (member 'boolean=? (flatten before)))
  (printf "fixnum repeatability baseline: ~s -> ~s\n" (syntax->datum repro) before))

(test-case "fixnum projection requires every reviewed fact without adopting other entries"
  (define key '(core fixnum?))
  (define entry (primitive-semantics-ref primitive-semantics-table key))
  (define signature (car (primitive-semantics-signatures entry)))
  (define behavior (primitive-signature-behavior signature))
  (define expected
    (for/hash ([name (in-list (append '(not fixnum?) unary-repeatability-names new-repeatable-predicates
                                     positional-predicate-names
                                     (map car typed-comparison-examples)))])
      (values (list 'core name) #t)))
  (check-equal? (make-primitive-repeatability-table primitive-semantics-table) expected)
  (check-exn #rx"missing approved declaration"
             (lambda () (make-primitive-repeatability-table (hash-remove primitive-semantics-table key))))
  (define changed
    (append
     (for/list ([result '(unknown never (values) (values any) (values boolean boolean)
                                 (values #:rest boolean) (same-values xs))])
       (struct-copy primitive-signature signature [results result]))
     (list (struct-copy primitive-signature signature [arguments '()])
           (struct-copy primitive-signature signature [arguments (list (primitive-argument 'x 'boolean))])
           (struct-copy primitive-signature signature [arguments (list (primitive-argument 'x 'any) (primitive-argument 'y 'any))])
           (struct-copy primitive-signature signature [rest (primitive-argument 'xs 'any)])
           (struct-copy primitive-signature signature [last (primitive-argument 'tail 'any)])
           (struct-copy primitive-signature signature [keywords (list (primitive-keyword '#:x (primitive-argument 'x 'any) #t))])
           (struct-copy primitive-signature signature [requirements '((future-check x))]))
     (for/list ([changed-behavior (list (struct-copy primitive-behavior behavior [effects 'unknown])
                                       (struct-copy primitive-behavior behavior [effects '((read heap))])
                                       (struct-copy primitive-behavior behavior [effects '((read parameters))])
                                       (struct-copy primitive-behavior behavior [effects '((write heap))])
                                       (struct-copy primitive-behavior behavior [effects '((invoke x))])
                                       (struct-copy primitive-behavior behavior [allocation 'unknown])
                                       (struct-copy primitive-behavior behavior [allocation '(fresh mutable)])
                                       (struct-copy primitive-behavior behavior [raises 'unknown])
                                       (struct-copy primitive-behavior behavior [raises 'may])
                                       (struct-copy primitive-behavior behavior [termination 'unknown])
                                       (struct-copy primitive-behavior behavior [termination 'may-diverge]))])
       (struct-copy primitive-signature signature [behavior changed-behavior]))))
  (define entries
    (append (for/list ([signatures (append (map list changed) (list '() (list signature signature) (cons signature changed)))])
              (struct-copy primitive-semantics entry [signatures signatures]))
            (list (struct-copy primitive-semantics entry [lowering 'unknown])
                  (struct-copy primitive-semantics entry [lowering 'not])
                  (struct-copy primitive-semantics entry [binding '(provider fixnum?)]))))
  (for ([changed-entry (in-list entries)])
    (define proofs (make-primitive-repeatability-table (hash-set primitive-semantics-table key changed-entry)))
    (check-true (hash-ref proofs '(core not)))
    (parameterize ([current-primitive-repeatability-mode 'metadata])
      (check-false (primitive-repeatability-ref key (lambda () (error 'legacy "unexpected fallback")) #:proofs proofs)))
    (parameterize ([current-primitive-repeatability-mode 'compare])
      (check-false (primitive-repeatability-ref key (lambda () #f) #:proofs proofs))
      (check-exn #rx"repeatability disagreement"
                 (lambda () (primitive-repeatability-ref key (lambda () #t) #:proofs proofs)))))
  (define stripped
    (struct-copy primitive-semantics entry [predicate 'unknown] [rewrites '()] [notes '()]
      [signatures (list (struct-copy primitive-signature signature
                         [behavior (struct-copy primitive-behavior behavior [fold 'never])]))]))
  (check-equal? (make-primitive-repeatability-table (hash-set primitive-semantics-table key stripped)) expected)
  (define extra (struct-copy primitive-semantics entry [name 'future] [binding '(core future)]))
  (check-equal? (make-primitive-repeatability-table (hash-set primitive-semantics-table '(core future) extra)) expected))

(test-case "comparison admits only the reviewed false-to-true fixnum decision"
  (parameterize ([current-primitive-repeatability-mode 'compare])
    (check-false (primitive-repeatability-ref '(core fixnum?) (lambda () #f)))
    (check-exn #rx"repeatability disagreement"
               (lambda () (primitive-repeatability-ref '(core fixnum?) (lambda () #t)
                            #:proofs (hash '(core fixnum?) #f))))
    (check-exn #rx"repeatability disagreement"
               (lambda () (primitive-repeatability-ref '(core not) (lambda () #f))))
    (check-exn #rx"repeatability disagreement"
               (lambda () (primitive-repeatability-ref '(core future) (lambda () #f)
                            #:proofs (hash '(core future) #t)))))
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-repeatability-mode mode])
      (check-equal? (primitive-repeatability-ref '(core fixnum?) (lambda () #f)) (eq? mode 'metadata))))
  (parameterize ([current-primitive-repeatability-mode 'metadata])
    (check-true (primitive-repeatability-ref '(core fixnum?) (lambda () (error 'legacy "unexpected fallback"))))))

(test-case "fixnum ownership respects renamed imports, lexical shadows, providers and FFI"
  (check-equal? (primitive-repeatability-binding-key #'renamed-fixnum? compiler:simplify-primitive-identifier) '(core fixnum?))
  (define lexical (let ([fixnum? (lambda (x) #t)]) (quote-syntax fixnum? #:local)))
  (for ([id (list lexical fixnum-id (datum->syntax #f 'fixnum?))])
    (check-false (primitive-repeatability-binding-key id compiler:simplify-primitive-identifier)))
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-repeatability-mode mode])
      (for ([reference (list 'fixnum? #'renamed-fixnum? (variable #'renamed-fixnum?))])
        (check-equal? (compiler:repeatable-comparison-primitive? reference) (eq? mode 'metadata)))
      (for ([id (list lexical fixnum-id (datum->syntax #f 'fixnum?))])
        (check-false (compiler:repeatable-comparison-primitive? id))
        (check-false (compiler:repeatable-comparison-primitive? (variable id))))
      (parameterize ([current-provider-owned-primitive-aliases (seteq 'fixnum?)])
        (check-false (compiler:repeatable-comparison-primitive? 'fixnum?))
        (check-false (compiler:repeatable-comparison-primitive? #'renamed-fixnum?)))
      (dynamic-wind
        void
        (lambda ()
          (parameterize ([current-ffi-foreigns (list (foreign 'fixnum? "probe" "foreignFixnum" '(value) '(value)))])
            (compiler:reset-ffi-primitives)
            (check-false (compiler:repeatable-comparison-primitive? 'fixnum?))
            (check-false (compiler:repeatable-comparison-primitive? #'renamed-fixnum?))))
        compiler:reset-ffi-primitives)
      (check-equal? (compiler:repeatable-comparison-primitive? 'fixnum?) (eq? mode 'metadata)))))

(test-case "metadata removes the redundant comparison and preserves the initial evaluations"
  (define sources
    (list repro
          #'(lambda (x) (boolean=? (not (fixnum? x)) (not (fixnum? x))))
          #'(lambda (x) (boolean=? (if x (fixnum? x) #f) (if x (fixnum? x) #f)))
          #'(lambda (x) (boolean=? (begin x (fixnum? x)) (begin x (fixnum? x))))
          #'(lambda (x) (boolean=? (begin0 (fixnum? x) x) (begin0 (fixnum? x) x)))
          #'(lambda (x) (boolean=? (let ([y x]) (fixnum? x)) (let ([y x]) (fixnum? x))))))
  (for* ([source (in-list sources)] [again? '(#f #t)] [debug? '(#f #t)])
    (parameterize ([current-debug-allocations? debug?] [current-debug-procedures? debug?])
      (define previous (simplified source 'legacy again?))
      (check-not-false (member 'boolean=? (flatten previous)))
      (check-equal? (simplified source 'compare again?) previous)
      (check-false (member 'boolean=? (flatten (simplified source 'metadata again?))))))
  (define after (simplified repro 'metadata))
  (check-equal? (count (lambda (x) (eq? x 'fixnum?)) (flatten after)) 2)
  (check-not-false (member 'let-values (flatten after)))
  (printf "fixnum repeatability metadata: ~s -> ~s\n" (syntax->datum repro) after)
  (printf "fixnum repeatability: ~a removal contexts, both debug settings and one/two passes\n" (length sources)))

(test-case "unproved operands and invalid calls keep the same checks in every mode"
  (define sources
    (list #'(lambda (x) (boolean=? (fixnum? x) (fixnum? x) (fixnum? x)))
          #'(lambda (v) (boolean=? (fixnum? (vector-ref v 0)) (fixnum? (vector-ref v 0))))
          #'(lambda (b) (boolean=? (fixnum? (unbox b)) (fixnum? (unbox b))))
          #'(lambda (f) (boolean=? (fixnum? (f)) (fixnum? (f))))
          #'(lambda () (boolean=? (fixnum? (current-output-port)) (fixnum? (current-output-port))))
          #'(lambda (x) (boolean=? (fixnum? (begin (display x) x)) (fixnum? (begin (display x) x))))
          #'(lambda () (boolean=? (fixnum? (values)) (fixnum? (values))))
          #'(lambda () (boolean=? (fixnum? (values 1 2)) (fixnum? (values 1 2))))
          #'(lambda () (boolean=? (fixnum?) (fixnum?)))
          #'(lambda (x) (boolean=? (fixnum? x x) (fixnum? x x)))
          #'(lambda (fixnum? x) (boolean=? (fixnum? x) (fixnum? x)))
          ;; This isolated host pass retains the import spelling. The binding
          ;; query above recognizes its owner; module execution is checked too.
          #'(lambda (x) (boolean=? (renamed-fixnum? x) (renamed-fixnum? x)))))
  (for* ([source (in-list sources)] [again? '(#f #t)] [debug? '(#f #t)])
    (parameterize ([current-debug-allocations? debug?] [current-debug-procedures? debug?])
      (define previous (simplified source 'legacy again?))
      (check-not-false (member 'boolean=? (flatten previous)))
      (for ([mode '(compare metadata)])
        (check-equal? (simplified source mode again?) previous (~s (syntax->datum source))))))
  (printf "fixnum repeatability: ~a unchanged retention contexts\n" (length sources)))
