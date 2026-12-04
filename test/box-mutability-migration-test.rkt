#lang racket

(require rackunit
         "../pkgs/webracket-lib/compiler/private/primitive-result-mutability.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-result-predicate.rkt"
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
  (provide foreign-box-id)
  ;; box : any/c -> box?
  ;;   Supply an unrelated immutable constructor with the core spelling.
  (define (box x) (box-immutable x))
  (define foreign-box-id #'box))
(require (submod "." foreign-provider)
         (only-in racket/base [box renamed-box] [immutable? renamed-immutable?]))

;; original-mutability : symbol? -> (or/c 'mutable #f)
;;   Keep the existing immutable?/box branch's fact independent of metadata.
(define (original-mutability name)
  (and (eq? name 'box) 'mutable))

;; simplified : syntax? symbol? [boolean?] -> datum?
;;   Observe one or two real simplifier passes with stable generated names.
;; Optional again? defaults to #f: one pass.
(define (simplified source mode [again? #f])
  (parameterize ([current-primitive-result-mutability-mode mode])
    (compiler:reset-counter!)
    (define input  (compiler:parse (compiler:unexpand (topexpand source))))
    (define result (compiler:simplify-LFE input))
    (compiler:unparse-all (compiler:unparse-LFE (if again? (compiler:simplify-LFE result) result)))))

;; calls : symbol? datum? -> list?
;;   Collect applications from these small expressions, excluding lambda formals.
(define (calls name datum)
  (cond [(and (pair? datum) (memq (car datum) '(lambda λ))) (calls name (cddr datum))]
        [(pair? datum) (append (if (eq? (car datum) name) (list datum) '())
                              (calls name (car datum)) (calls name (cdr datum)))]
        [else '()]))

(define baseline-source #'(lambda (x) (immutable? (box x))))
(define unknown-source #'(lambda (produce) (immutable? (box (produce)))))

(test-case "baseline elides the box but keeps the operand's single-value context"
  (for ([again? '(#f #t)])
    (define simple  (simplified baseline-source 'legacy again?))
    (define unknown (simplified unknown-source 'legacy again?))
    (for ([ir (in-list (list simple unknown))])
      (check-equal? (calls 'immutable? ir) '())
      (check-equal? (calls 'box ir) '())
      (check-not-false (member '(quote #f) (calls 'quote ir))))
    (check-equal? (length (calls 'produce unknown)) 1)
    (check-not-false (member 'let-values (flatten unknown))))
  (printf "box mutability baseline: ~s -> ~s\n" (syntax->datum baseline-source) (simplified baseline-source 'legacy))
  (printf "box mutability unknown operand: ~s\n" (simplified unknown-source 'legacy)))

(test-case "metadata and legacy give identical IR in every reviewed context"
  (define contexts
    (list baseline-source unknown-source
          #'(lambda () (immutable? (box #f)))
          #'(lambda () (immutable? (box '())))
          #'(lambda () (immutable? (box (values))))
          #'(lambda () (immutable? (box (values 1 2))))
          #'(lambda () (immutable? (box (car #f))))
          #'(lambda (x) (immutable? (box (begin (display 'operand) x))))
          #'(lambda (produce) (let ([x (immutable? (box (produce)))]) x))
          #'(lambda (produce) (begin (immutable? (box (produce))) 42))
          #'(lambda () (letrec ([x (immutable? (box x))]) x))
          #'(lambda () (letrec ([x (immutable? (box later))] [later 7]) x))
          #'(lambda () (immutable? (box)))
          #'(lambda (x y) (immutable? (box x y)))
          #'(lambda () (immutable?))
          #'(lambda (x) (immutable? (box x) (box x)))
          #'(lambda (box x) (immutable? (box x)))
          #'(lambda (immutable? x) (immutable? (box x)))
          #'(lambda (x) (renamed-immutable? (renamed-box x)))
          #'(lambda (x) (immutable? (box-immutable x)))
          #'(lambda (x) (immutable? (vector x)))
          #'(lambda (x) (box? (box x)))
          #'(lambda (x) (unbox (box x)))))
  (for* ([source (in-list contexts)] [again? '(#f #t)] [debug? '(#f #t)])
    (parameterize ([current-debug-allocations? debug?] [current-debug-procedures? debug?])
      (define previous (simplified source 'legacy again?))
      (for ([mode '(compare metadata)])
        (check-equal? (simplified source mode again?) previous (format "~s" (syntax->datum source))))))
  (printf "box mutability comparison: ~a contexts, both debug settings and one/two passes\n" (length contexts)))

(test-case "projection adopts mutable-box without broadening the consumer policy"
  (define projection (make-primitive-result-mutability-table primitive-semantics-table))
  (check-equal? (for/hash ([key '((core make-vector) (core box) (core box-immutable) (core vector))])
                  (values key (hash-ref projection key)))
                (hash '(core make-vector) 'mutable '(core box) 'mutable '(core box-immutable) 'immutable '(core vector) 'mutable))
  (check-true (immutable? projection))
  (check-exn #rx"missing approved declaration"
             (lambda () (make-primitive-result-mutability-table (hash-remove primitive-semantics-table '(core box)))))
  (define entry (primitive-semantics-ref primitive-semantics-table '(core box)))
  (define signature (car (primitive-semantics-signatures entry)))
  (check-equal? (primitive-signature-results signature) '(values mutable-box))
  (define changed
    (struct-copy primitive-semantics entry [predicate 'unknown] [rewrites '()] [notes '()]
      [signatures (list (struct-copy primitive-signature signature
                         [arguments (list (primitive-argument 'renamed 'any))]
                         [requirements '((future-check))]
                         [behavior (primitive-behavior 'unknown 'unknown 'unknown 'unknown 'never)]))]))
  (check-equal? (make-primitive-result-mutability-table (hash-set primitive-semantics-table '(core box) changed)) projection)
  (check-equal? (make-primitive-result-mutability-table
                (hash-set primitive-semantics-table '(core future-box)
                          (struct-copy primitive-semantics entry [name 'future-box] [binding '(core future-box)]))) projection))

(test-case "generic box still proves box? but cannot prove mutability"
  (define entry (primitive-semantics-ref primitive-semantics-table '(core box)))
  (define signature (car (primitive-semantics-signatures entry)))
  (for ([result '((values box) (values mutable-box))] [expected '(#f mutable)])
    (define changed (struct-copy primitive-semantics entry
                      [signatures (list (struct-copy primitive-signature signature [results result]))]))
    (define table (hash-set primitive-semantics-table '(core box) changed))
    (check-equal? (hash-ref (make-primitive-result-predicate-table table) '((core box) (core box?))) '(constant #t))
    (check-equal? (hash-ref (make-primitive-result-mutability-table table) '(core box)) expected)))

(test-case "unsupported box declarations decline without the stronger legacy answer"
  (define entry (primitive-semantics-ref primitive-semantics-table '(core box)))
  (define signature (car (primitive-semantics-signatures entry)))
  (define changed-signatures
    (append
     (for/list ([result '(unknown never (values) (values any) (values box) (values immutable-box)
                                 (values mutable-vector) (values mutable-box any)
                                 (values #:rest mutable-box) (same-values xs))])
       (struct-copy primitive-signature signature [results result]
         [behavior (struct-copy primitive-behavior (primitive-signature-behavior signature) [allocation '(fresh mutable)])]))
     (list (struct-copy primitive-signature signature [arguments '()])
           (struct-copy primitive-signature signature [arguments (list (primitive-argument 'x 'box))])
           (struct-copy primitive-signature signature [arguments (list (primitive-argument 'x 'any) (primitive-argument 'y 'any))])
           (struct-copy primitive-signature signature [rest (primitive-argument 'xs 'any)])
           (struct-copy primitive-signature signature [last (primitive-argument 'tail 'any)])
           (struct-copy primitive-signature signature [keywords (list (primitive-keyword '#:x (primitive-argument 'x 'any) #t))]))))
  (define entries
    (append (for/list ([sigs (append (map list changed-signatures) (list '() (list signature signature)))])
              (struct-copy primitive-semantics entry [signatures sigs]))
            (list (struct-copy primitive-semantics entry [binding '(provider box)])
                  (struct-copy primitive-semantics entry [lowering 'unknown]))))
  (for ([changed (in-list entries)])
    (define projection (make-primitive-result-mutability-table (hash-set primitive-semantics-table '(core box) changed)))
    (parameterize ([current-primitive-result-mutability-mode 'metadata])
      (check-false (primitive-result-mutability-ref '(core box)
                    (lambda () (error 'legacy "unexpected fallback")) #:proofs projection)))
    (parameterize ([current-primitive-result-mutability-mode 'compare])
      (check-exn #rx"mutability disagreement"
                 (lambda () (primitive-result-mutability-ref '(core box)
                              (lambda () (original-mutability 'box)) #:proofs projection))))))

(test-case "box comparison requires exact agreement and unadopted bindings retain fallback"
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-result-mutability-mode mode])
      (check-equal? (primitive-result-mutability-ref '(core box) (lambda () (original-mutability 'box))) 'mutable)
      (check-equal? (compiler:primitive-result-mutability/legacy 'box) (original-mutability 'box))
      (check-equal? (compiler:primitive-result-mutability 'box) (original-mutability 'box))))
  (parameterize ([current-primitive-result-mutability-mode 'compare])
    (check-exn #rx"mutability disagreement"
               (lambda () (primitive-result-mutability-ref '(core box) (lambda () #f))))
    (for ([proposed '(#f immutable)])
      (check-exn #rx"mutability disagreement"
                 (lambda () (primitive-result-mutability-ref '(core box) (lambda () 'mutable)
                              #:proofs (hash '(core box) proposed))))))
  (for* ([mode '(legacy compare metadata)] [name '(future not values)])
    (parameterize ([current-primitive-result-mutability-mode mode])
      (define calls 0)
      (check-false (primitive-result-mutability-ref (list 'core name) (lambda () (set! calls (add1 calls)) #f)))
      (check-equal? calls 1))))

(test-case "box retains lexical, provider and FFI ownership checks"
  (check-equal? (primitive-result-mutability-binding-key #'renamed-box compiler:simplify-primitive-identifier) '(core box))
  (define lexical (let ([box values]) (quote-syntax box #:local)))
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-result-mutability-mode mode])
      (for ([id (list lexical foreign-box-id (datum->syntax #f 'box))])
        (check-false (primitive-result-mutability-binding-key id compiler:simplify-primitive-identifier))
        (check-false (compiler:primitive-result-mutability id))
        (check-false (compiler:primitive-result-mutability (variable id))))
      (check-equal? (compiler:primitive-result-mutability (variable #'renamed-box)) 'mutable)
      (parameterize ([current-provider-owned-primitive-aliases (seteq 'box)])
        (check-false (compiler:primitive-result-mutability 'box))
        (check-false (compiler:primitive-result-mutability #'renamed-box)))
      (dynamic-wind
        void
        (lambda ()
          (parameterize ([current-ffi-foreigns (list (foreign 'box "probe" "foreign" '(value) '(value)))])
            (compiler:reset-ffi-primitives)
            (check-false (compiler:primitive-result-mutability 'box))
            (check-false (compiler:primitive-result-mutability #'renamed-box))))
        compiler:reset-ffi-primitives)
      (check-equal? (compiler:primitive-result-mutability 'box) 'mutable))))
