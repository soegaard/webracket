#lang racket

(require rackunit
         "../pkgs/webracket-lib/compiler/private/primitive-result-mutability.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-semantics.rkt"
         (prefix-in compiler: (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                                      parse unexpand simplify-LFE unparse-all unparse-LFE reset-counter!
                                      primitive-result-mutability primitive-result-mutability/legacy
                                      simplify-primitive-identifier reset-ffi-primitives))
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-provider-owned-primitive-aliases current-ffi-foreigns
                  current-debug-allocations? current-debug-procedures?)
         (only-in "../pkgs/webracket-lib/compiler/private/structs.rkt" foreign variable)
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand))

(module foreign-provider racket/base
  (provide make-vector-id)
  ;; make-vector : any/c -> immutable-vector?
  ;;   Supply an unrelated binding with the spelling of the core constructor.
  (define (make-vector n) (vector-immutable n))
  (define make-vector-id #'make-vector))
(require (submod "." foreign-provider) (only-in racket/base [make-vector renamed-make-vector]))

;; original-mutability : (or/c symbol? #f) -> (or/c 'mutable #f)
;;   Preserve the old constructor branches' facts independently of metadata.
(define (original-mutability name)
  (and (memq name '(make-vector box vector)) 'mutable))

;; simplified : syntax? symbol? [boolean?] -> datum?
;;   Observe one or two real simplifier passes with stable generated names.
;; Optional again? defaults to #f: one pass.
(define (simplified source mode [again? #f])
  (parameterize ([current-primitive-result-mutability-mode mode])
    (compiler:reset-counter!)
    (define input  (compiler:parse (compiler:unexpand (topexpand source))))
    (define result (compiler:simplify-LFE input))
    (compiler:unparse-all (compiler:unparse-LFE (if again? (compiler:simplify-LFE result) result)))))

(define constructor-contexts
  (list #'(lambda (n) (immutable? (make-vector n)))
        #'(lambda (n fill) (immutable? (make-vector n fill)))
        #'(lambda () (immutable? (make-vector 0)))
        #'(lambda () (immutable? (make-vector -1)))
        #'(lambda () (immutable? (make-vector #f)))
        #'(lambda () (immutable? (make-vector 536870912)))
        #'(lambda () (immutable? (make-vector)))
        #'(lambda (n fill extra) (immutable? (make-vector n fill extra)))
        #'(lambda () (immutable? (make-vector (values))))
        #'(lambda () (immutable? (make-vector 0 (values 1 2))))
        #'(lambda (n fill) (immutable? (make-vector (begin (display 'size) n) (begin (display 'fill) fill))))))

(test-case "baseline keeps the entire constructor while replacing its immutable predicate"
  (for ([name '(make-vector vector box not values string-append #f)])
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-result-mutability-mode mode])
        (check-equal? (primitive-result-mutability-ref (list 'core name) (lambda () (original-mutability name)))
                      (original-mutability name))
        (check-equal? (compiler:primitive-result-mutability/legacy name) (original-mutability name))
        (check-equal? (compiler:primitive-result-mutability name) (original-mutability name)))))
  (for* ([source (in-list constructor-contexts)] [again? '(#f #t)])
    (define before (simplified source 'legacy again?))
    (check-equal? (count (lambda (x) (eq? x 'make-vector)) (flatten before)) 1)
    (check-false (member 'immutable? (flatten before)))
    (for ([mode '(compare metadata)])
      (check-equal? (simplified source mode again?) before)))
  (printf "make-vector mutability baseline: ~s -> ~s\n"
          (syntax->datum (second constructor-contexts)) (simplified (second constructor-contexts) 'legacy))
  (printf "make-vector mutability baseline: ~a constructor contexts retain exactly one call\n" (length constructor-contexts)))

(test-case "the original four constructor results are preserved"
  (define projection (make-primitive-result-mutability-table primitive-semantics-table))
  (check-equal? (for/hash ([key '((core make-vector) (core box) (core box-immutable) (core vector))])
                  (values key (hash-ref projection key)))
                (hash '(core make-vector) 'mutable '(core box) 'mutable '(core box-immutable) 'immutable '(core vector) 'mutable))
  (check-true (immutable? projection))
  (check-exn #rx"missing approved declaration"
             (lambda () (make-primitive-result-mutability-table (hash-remove primitive-semantics-table '(core make-vector)))))
  (define entry (primitive-semantics-ref primitive-semantics-table '(core make-vector)))
  ;; Retained calls remain responsible for checks, effects and allocation.
  (define changed
    (struct-copy primitive-semantics entry
      [predicate 'unknown] [rewrites '()] [notes '()]
      [signatures
       (reverse
        (for/list ([signature (in-list (primitive-semantics-signatures entry))])
          (struct-copy primitive-signature signature
            [arguments (for/list ([arg (in-list (primitive-signature-arguments signature))])
                         (struct-copy primitive-argument arg [name (gensym 'arg)]))]
            [requirements '((future-check))]
            [behavior (primitive-behavior 'unknown 'unknown 'unknown 'unknown 'never)])))]))
  (check-equal? (make-primitive-result-mutability-table (hash-set primitive-semantics-table '(core make-vector) changed)) projection)
  (define extra (struct-copy primitive-semantics entry [name 'future] [binding '(core future)]))
  (check-equal? (make-primitive-result-mutability-table (hash-set primitive-semantics-table '(core future) extra)) projection))

(test-case "unsupported results and call shapes decline without stronger legacy fallback"
  (define entry (primitive-semantics-ref primitive-semantics-table '(core make-vector)))
  (define signatures (primitive-semantics-signatures entry))
  (define signature (car signatures))
  (define changed
    (append
     (for/list ([result '(unknown never (values) (values any) (values vector) (values immutable-vector)
                                 (values mutable-vector any) (values #:rest mutable-vector) (same-values xs))])
       (struct-copy primitive-signature signature [results result]))
     (list (struct-copy primitive-signature signature [arguments '()])
           (struct-copy primitive-signature signature [arguments (list (primitive-argument 'n 'any))])
           (struct-copy primitive-signature signature [rest (primitive-argument 'xs 'any)])
           (struct-copy primitive-signature signature [last (primitive-argument 'tail 'any)])
           (struct-copy primitive-signature signature [keywords (list (primitive-keyword '#:x (primitive-argument 'x 'any) #t))])
           ;; Fresh mutable allocation alone cannot establish the return type.
           (struct-copy primitive-signature signature [results 'unknown]
             [behavior (struct-copy primitive-behavior (primitive-signature-behavior signature) [allocation '(fresh mutable)])]))))
  (define entries
    (append (for/list ([sigs (append (for/list ([s (in-list changed)]) (list s (cadr signatures)))
                                   (list '() (list signature) (list signature signature) (cons signature signatures)))])
              (struct-copy primitive-semantics entry [signatures sigs]))
            ;; The second (explicit-fill) signature must prove the same result.
            (list (struct-copy primitive-semantics entry
                    [signatures (list signature (struct-copy primitive-signature (cadr signatures) [results 'unknown]))])
                  (struct-copy primitive-semantics entry [lowering 'unknown])
                  (struct-copy primitive-semantics entry [binding '(provider make-vector)]))))
  (for ([changed-entry (in-list entries)])
    (define proofs (make-primitive-result-mutability-table (hash-set primitive-semantics-table '(core make-vector) changed-entry)))
    (parameterize ([current-primitive-result-mutability-mode 'metadata])
      (check-false (primitive-result-mutability-ref '(core make-vector) (lambda () (error 'legacy "unexpected fallback")) #:proofs proofs)))
    (parameterize ([current-primitive-result-mutability-mode 'compare])
      (check-exn #rx"mutability disagreement"
                 (lambda () (primitive-result-mutability-ref '(core make-vector) (lambda () 'mutable) #:proofs proofs))))))

(test-case "comparison requires exact agreement and unknown never means immutable"
  (parameterize ([current-primitive-result-mutability-mode 'compare])
    (check-exn #rx"mutability disagreement" (lambda () (primitive-result-mutability-ref '(core make-vector) (lambda () #f))))
    (check-exn #rx"mutability disagreement"
               (lambda () (primitive-result-mutability-ref '(core make-vector) (lambda () 'mutable)
                                                           #:proofs (hash '(core make-vector) #f)))))
  (for* ([mode '(legacy compare metadata)] [name '(string-append not values)])
    (parameterize ([current-primitive-result-mutability-mode mode])
      (define calls 0)
      (check-false (primitive-result-mutability-ref (list 'core name) (lambda () (set! calls (add1 calls)) #f)))
      (check-equal? calls 1)))
  (parameterize ([current-primitive-result-mutability-mode 'metadata])
    (check-eq? (primitive-result-mutability-ref '(core make-vector) (lambda () (error 'legacy "unexpected fallback"))) 'mutable))
  (check-exn exn:fail:contract? (lambda () (current-primitive-result-mutability-mode 'typo))))

(test-case "binding identity recognizes renamed core constructors only"
  (check-equal? (primitive-result-mutability-binding-key #'renamed-make-vector compiler:simplify-primitive-identifier)
                '(core make-vector))
  (define lexical (let ([make-vector (lambda (n) #f)]) (quote-syntax make-vector #:local)))
  (for ([id (list lexical make-vector-id (datum->syntax #f 'make-vector) #'vector-copy)])
    (check-false (primitive-result-mutability-binding-key id compiler:simplify-primitive-identifier))))

(test-case "compiler ownership guards precede the projection and survive FFI reset"
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-result-mutability-mode mode])
      (for ([reference (list 'make-vector #'renamed-make-vector (variable #'renamed-make-vector))])
        (check-eq? (compiler:primitive-result-mutability reference) 'mutable))
      (define lexical (let ([make-vector (lambda (n) #f)]) (quote-syntax make-vector #:local)))
      (for ([id (list lexical make-vector-id (datum->syntax #f 'make-vector))])
        (check-false (compiler:primitive-result-mutability id))
        (check-false (compiler:primitive-result-mutability (variable id))))
      (parameterize ([current-provider-owned-primitive-aliases (seteq 'make-vector)])
        (check-false (compiler:primitive-result-mutability 'make-vector))
        (check-false (compiler:primitive-result-mutability #'renamed-make-vector)))
      (dynamic-wind
        void
        (lambda ()
          (parameterize ([current-ffi-foreigns (list (foreign 'make-vector "probe" "foreignVector" '(value) '(value)))])
            (compiler:reset-ffi-primitives)
            (check-false (compiler:primitive-result-mutability 'make-vector))
            (check-false (compiler:primitive-result-mutability #'renamed-make-vector))))
        compiler:reset-ffi-primitives)
      (check-eq? (compiler:primitive-result-mutability 'make-vector) 'mutable))))

(test-case "simplifier paths agree with both debug settings and repeated passes"
  (define sources
    (append constructor-contexts
            (list #'(letrec ([x (immutable? (make-vector x))]) x)
                  #'(letrec ([x (immutable? (make-vector later))] [later 0]) x)
                  #'(lambda (n) (immutable? (renamed-make-vector n)))
                  #'(lambda (make-vector n) (immutable? (make-vector n)))
                  #'(lambda (n) (immutable? (box n)))
                  #'(lambda (n) (immutable? (vector n)))
                  #'(lambda (n) (immutable? (make-string n)))
                  #'(lambda (n) (immutable? (make-bytes n)))
                  #'(lambda (n) (immutable? (vector-immutable n)))
                  #'(lambda (n) (let ([unused (immutable? (make-vector n))]) 42)))))
  (for* ([source (in-list sources)] [again? '(#f #t)] [debug? '(#f #t)])
    (parameterize ([current-debug-allocations? debug?] [current-debug-procedures? debug?])
      (define previous (simplified source 'legacy again?))
      (for ([mode '(compare metadata)])
        (check-equal? (simplified source mode again?) previous (~s (list (syntax->datum source) again? debug?))))))
  (printf "make-vector mutability: ~a contexts agree, including second passes and both debug settings\n" (length sources)))
