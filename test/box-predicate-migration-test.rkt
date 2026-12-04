#lang racket

(require rackunit
         "../pkgs/webracket-lib/compiler/private/primitive-result-predicate.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-semantics.rkt"
         (prefix-in compiler: (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                                      parse unexpand simplify-LFE unparse-all unparse-LFE reset-counter!
                                      primitive-result-predicate primitive-result-predicate/legacy
                                      simplify-primitive-identifier reset-ffi-primitives))
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-provider-owned-primitive-aliases current-ffi-foreigns
                  current-debug-allocations? current-debug-procedures?)
         (only-in "../pkgs/webracket-lib/compiler/private/structs.rkt" foreign variable)
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand))

(module foreign-provider racket/base
  (provide foreign-ids)
  ;; box : any/c -> any/c
  ;;   Supply unrelated bindings with the core spellings.
  (define (box x) x)
  (define box? box)
  (define foreign-ids (list #'box #'box?)))
(require (submod "." foreign-provider)
         (only-in racket/base [box renamed-box] [box? renamed-box?]))

;; original-answer : symbol? symbol? -> (or/c list? #f)
;;   Keep the existing box?/box branch's answer independent of the metadata.
(define (original-answer constructor predicate)
  (and (eq? constructor 'box) (eq? predicate 'box?) '(constant #t)))

;; simplified : syntax? symbol? [boolean?] -> datum?
;;   Observe one or two real simplifier passes with stable generated names.
;; Optional again? defaults to #f: one pass.
(define (simplified source mode [again? #f])
  (parameterize ([current-primitive-result-predicate-mode mode])
    (compiler:reset-counter!)
    (define input  (compiler:parse (compiler:unexpand (topexpand source))))
    (define result (compiler:simplify-LFE input))
    (compiler:unparse-all (compiler:unparse-LFE (if again? (compiler:simplify-LFE result) result)))))

;; calls : symbol? datum? -> list?
;;   Collect complete applications from these small unparsed expressions.
(define (calls name datum)
  (cond [(and (pair? datum) (memq (car datum) '(lambda λ))) (calls name (cddr datum))]
        [(pair? datum) (append (if (eq? (car datum) name) (list datum) '())
                              (calls name (car datum)) (calls name (cdr datum)))]
        [else '()]))

(define baseline-source #'(lambda (x) (box? (box x))))
(define unknown-source #'(lambda (produce) (box? (box (produce)))))

(test-case "baseline eliminates the box but retains the operand's single-value context"
  (for ([again? '(#f #t)])
    (define simple  (simplified baseline-source 'legacy again?))
    (define unknown (simplified unknown-source 'legacy again?))
    (for ([ir (in-list (list simple unknown))])
      (check-equal? (calls 'box? ir) '())
      (check-equal? (calls 'box ir) '())
      (check-not-false (member '(quote #t) (calls 'quote ir))))
    (check-equal? (length (calls 'produce unknown)) 1)
    (check-not-false (member 'let-values (flatten unknown))))
  (printf "box predicate baseline: ~s -> ~s\n" (syntax->datum baseline-source) (simplified baseline-source 'legacy))
  (printf "box predicate unknown operand: ~s\n" (simplified unknown-source 'legacy)))

(test-case "metadata and legacy give identical IR in every reviewed context"
  (define contexts
    (list baseline-source unknown-source
          #'(lambda () (box? (box #f)))
          #'(lambda () (box? (box '())))
          #'(lambda () (box? (box (values))))
          #'(lambda () (box? (box (values 1 2))))
          #'(lambda () (box? (box (car #f))))
          #'(lambda (x) (box? (box (begin (display 'operand) x))))
          #'(lambda (produce) (let ([x (box? (box (produce)))]) x))
          #'(lambda (produce) (begin (box? (box (produce))) 42))
          #'(lambda () (letrec ([x (box? (box x))]) x))
          #'(lambda () (letrec ([x (box? (box later))] [later 7]) x))
          #'(lambda () (box? (box)))
          #'(lambda (x y) (box? (box x y)))
          #'(lambda () (box?))
          #'(lambda (x) (box? (box x) (box x)))
          #'(lambda (box x) (box? (box x)))
          #'(lambda (box? x) (box? (box x)))
          #'(lambda (x) (renamed-box? (renamed-box x)))
          #'(lambda (x) (box? (box-immutable x)))
          #'(lambda (x) (box? (vector x)))
          #'(lambda (x) (immutable? (box x)))
          #'(lambda (x) (unbox (box x)))))
  (for* ([source (in-list contexts)] [again? '(#f #t)] [debug? '(#f #t)])
    (parameterize ([current-debug-allocations? debug?] [current-debug-procedures? debug?])
      (define previous (simplified source 'legacy again?))
      (for ([mode '(compare metadata)])
        (check-equal? (simplified source mode again?) previous (format "~s" (syntax->datum source))))))
  (printf "box predicate comparison: ~a contexts, both debug settings and one/two passes\n" (length contexts)))

(test-case "projection adopts exactly the existing box result fact"
  (define projection (make-primitive-result-predicate-table primitive-semantics-table))
  (check-equal? (count (lambda (pair) (equal? (car pair) '(core box))) (hash-keys projection)) 3)
  (check-equal? (hash-ref projection '((core box) (core box?))) '(constant #t))
  (check-true (immutable? projection))
  (check-exn #rx"missing approved declaration"
             (lambda () (make-primitive-result-predicate-table (hash-remove primitive-semantics-table '(core box)))))
  (define entry (primitive-semantics-ref primitive-semantics-table '(core box)))
  (for ([result '((values box) (values mutable-box))])
    (define refined
      (struct-copy primitive-semantics entry
        [signatures (list (struct-copy primitive-signature (car (primitive-semantics-signatures entry)) [results result]))]))
    (define refined-projection (make-primitive-result-predicate-table (hash-set primitive-semantics-table '(core box) refined)))
    (check-equal? (hash-ref refined-projection '((core box) (core box?))) '(constant #t))
    (for ([predicate '(mutable-box? immutable-box?)] [answer '((constant #t) (constant #f))])
      (check-equal? (hash-ref refined-projection (list '(core box) (list 'core predicate)))
                    (and (equal? result '(values mutable-box)) answer))))
  (define changed
    (struct-copy primitive-semantics entry [predicate 'unknown] [rewrites '()] [notes '()]
      [signatures
       (for/list ([signature (in-list (primitive-semantics-signatures entry))])
         (struct-copy primitive-signature signature
           [arguments (list (primitive-argument 'renamed 'any))]
           [requirements '((future-check))]
           [behavior (primitive-behavior 'unknown 'unknown 'unknown 'unknown 'never)]))]))
  ;; The result fact does not grant allocation-elimination permission. The
  ;; existing consumer policy is independent of these descriptive fields.
  (check-equal? (make-primitive-result-predicate-table (hash-set primitive-semantics-table '(core box) changed)) projection)
  (check-equal? (make-primitive-result-predicate-table
                (hash-set primitive-semantics-table '(core future-box)
                          (struct-copy primitive-semantics entry [name 'future-box] [binding '(core future-box)]))) projection)
  (for ([predicate '(immutable? vector? future?)])
    (check-false (hash-has-key? projection (list '(core box) (list 'core predicate))))))

(test-case "unsupported box declarations decline without the stronger legacy answer"
  (define entry (primitive-semantics-ref primitive-semantics-table '(core box)))
  (define signature (car (primitive-semantics-signatures entry)))
  (define changed-signatures
    (append
     (for/list ([result '(unknown never (values) (values any) (values vector)
                                 (values mutable-vector) (values box any) (values #:rest box) (same-values xs))])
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
    (define projection (make-primitive-result-predicate-table (hash-set primitive-semantics-table '(core box) changed)))
    (parameterize ([current-primitive-result-predicate-mode 'metadata])
      (check-false (primitive-result-predicate-ref '(core box) '(core box?)
                    (lambda () (error 'legacy "unexpected fallback")) #:answers projection)))
    (parameterize ([current-primitive-result-predicate-mode 'compare])
      (check-exn #rx"predicate disagreement"
                 (lambda () (primitive-result-predicate-ref '(core box) '(core box?)
                              (lambda () (original-answer 'box 'box?)) #:answers projection))))))

(test-case "box comparison requires exact agreement and cannot use vector refinement exceptions"
  (define key '((core box) (core box?)))
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-result-predicate-mode mode])
      (check-equal? (primitive-result-predicate-ref '(core box) '(core box?) (lambda () (original-answer 'box 'box?)))
                    (original-answer 'box 'box?))
      (check-equal? (compiler:primitive-result-predicate 'box 'box?) (original-answer 'box 'box?))))
  (check-equal? (compiler:primitive-result-predicate/legacy 'box 'box?) (original-answer 'box 'box?))
  (parameterize ([current-primitive-result-predicate-mode 'compare])
    (for ([old '(#f (constant #f))])
      (check-exn #rx"predicate disagreement"
                 (lambda () (primitive-result-predicate-ref '(core box) '(core box?) (lambda () old)))))
    (for ([proposed '(#f (constant #f))])
      (check-exn #rx"predicate disagreement"
                 (lambda () (primitive-result-predicate-ref '(core box) '(core box?)
                              (lambda () (original-answer 'box 'box?)) #:answers (hash key proposed))))))
  (for* ([mode '(legacy compare metadata)] [constructor '(box box-immutable vector future)]
         [predicate '(box? immutable? mutable-box? immutable-box?)])
    (unless (and (memq constructor '(box box-immutable)) (memq predicate '(box? mutable-box? immutable-box?)))
      (parameterize ([current-primitive-result-predicate-mode mode])
        (define fallback-count 0)
        (check-false (primitive-result-predicate-ref (list 'core constructor) (list 'core predicate)
                      (lambda () (set! fallback-count (add1 fallback-count)) #f)))
        (check-equal? fallback-count 1)))))

(test-case "both box bindings retain lexical, provider and FFI ownership checks"
  (define renamed (list #'renamed-box #'renamed-box?))
  (define lexical (let ([box values] [box? values])
                    (list (quote-syntax box #:local) (quote-syntax box? #:local))))
  (for ([name '(box box?)] [id (in-list renamed)])
    (check-equal? (primitive-result-predicate-binding-key id compiler:simplify-primitive-identifier) (list 'core name)))
  (parameterize ([current-primitive-result-predicate-mode 'metadata])
    (for ([ids (in-list (list lexical foreign-ids (list (datum->syntax #f 'box) (datum->syntax #f 'box?))))])
      (for ([id (in-list ids)])
        (check-false (primitive-result-predicate-binding-key id compiler:simplify-primitive-identifier)))
      (check-false (compiler:primitive-result-predicate (car ids) 'box?))
      (check-false (compiler:primitive-result-predicate 'box (cadr ids))))
    (check-equal? (compiler:primitive-result-predicate (variable (car renamed)) (variable (cadr renamed))) '(constant #t))
    (for ([name '(box box?)])
      (parameterize ([current-provider-owned-primitive-aliases (seteq name)])
        (check-false (compiler:primitive-result-predicate 'box 'box?)))
      (dynamic-wind
        void
        (lambda ()
          (parameterize ([current-ffi-foreigns (list (foreign name "probe" "foreign" '(value) '(value)))])
            (compiler:reset-ffi-primitives)
            (check-false (compiler:primitive-result-predicate 'box 'box?))))
        compiler:reset-ffi-primitives))
    (check-equal? (compiler:primitive-result-predicate 'box 'box?) '(constant #t))))
