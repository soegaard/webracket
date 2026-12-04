#lang racket

(require rackunit racket/mutability
         "../pkgs/webracket-lib/compiler/private/primitive-result-predicate.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-result-mutability.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-semantics.rkt"
         (prefix-in compiler: (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                                      parse unexpand simplify-LFE unparse-all unparse-LFE reset-counter!
                                      primitive-result-predicate primitive-result-predicate/legacy
                                      primitive-result-mutability primitive-result-mutability/legacy
                                      simplify-primitive-identifier reset-ffi-primitives))
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-provider-owned-primitive-aliases current-ffi-foreigns
                  current-debug-allocations? current-debug-procedures?)
         (only-in "../pkgs/webracket-lib/compiler/private/structs.rkt" foreign variable)
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand))

(module foreign-provider racket/base
  (provide foreign-ids)
  ;; box-immutable : any/c -> any/c
  ;;   Supply unrelated bindings with core spellings.
  (define (box-immutable x) x)
  (define box? box-immutable)
  (define immutable? box-immutable)
  (define mutable-box? box-immutable)
  (define immutable-box? box-immutable)
  (define foreign-ids (list #'box-immutable #'box? #'immutable? #'mutable-box? #'immutable-box?)))
(require (submod "." foreign-provider)
         (only-in racket/base [box-immutable renamed-box-immutable] [box? renamed-box?] [immutable? renamed-immutable?])
         (only-in racket/mutability [mutable-box? renamed-mutable-box?] [immutable-box? renamed-immutable-box?]))

(define predicates '(box? immutable? mutable-box? immutable-box?))
(define answers '(#t #t #f #t))

;; simplified : syntax? symbol? [boolean?] -> datum?
;;   Compare one or two passes with stable names; optional again? defaults to #f.
(define (simplified source mode [again? #f])
  (parameterize ([current-primitive-result-predicate-mode mode]
                 [current-primitive-result-mutability-mode mode])
    (compiler:reset-counter!)
    (define input  (compiler:parse (compiler:unexpand (topexpand source))))
    (define result (compiler:simplify-LFE input))
    (compiler:unparse-all (compiler:unparse-LFE (if again? (compiler:simplify-LFE result) result)))))

;; calls : symbol? datum? -> list?
;;   Collect applications, excluding lambda formals.
(define (calls name datum)
  (cond [(and (pair? datum) (memq (car datum) '(lambda λ))) (calls name (cddr datum))]
        [(pair? datum) (append (if (eq? (car datum) name) (list datum) '())
                              (calls name (car datum)) (calls name (cdr datum)))]
        [else '()]))

(test-case "all four existing folds elide the constructor and retain a single-value operand"
  (for ([predicate (in-list predicates)] [answer (in-list answers)])
    (for* ([operand '(x (produce))] [again? '(#f #t)])
      (define source (datum->syntax #'here `(lambda (x produce) (,predicate (box-immutable ,operand)))))
      (define ir (simplified source 'legacy again?))
      (check-equal? (calls predicate ir) '())
      (check-equal? (calls 'box-immutable ir) '())
      (check-not-false (member `(quote ,answer) (calls 'quote ir)))
      (when (equal? operand '(produce))
        (check-equal? (length (calls 'produce ir)) 1)
        (check-not-false (member 'let-values (flatten ir))))
      (unless again? (printf "box-immutable baseline: ~s -> ~s\n" (syntax->datum source) ir)))))

(test-case "legacy, comparison and metadata preserve exact IR for all four folds"
  (define contexts 0)
  (for ([predicate (in-list predicates)])
    (define renamed (string->symbol (format "renamed-~a" predicate)))
    (define expressions
      `((,predicate (box-immutable x)) (,predicate (box-immutable (produce)))
        (,predicate (box-immutable #f)) (,predicate (box-immutable '()))
        (,predicate (box-immutable (values))) (,predicate (box-immutable (values 1 2)))
        (,predicate (box-immutable (car #f)))
        (,predicate (box-immutable (begin (display 'operand) x)))
        (let ([result (,predicate (box-immutable (produce)))]) result)
        (begin (,predicate (box-immutable (produce))) 42)
        (letrec ([x (,predicate (box-immutable x))]) x)
        (letrec ([x (,predicate (box-immutable later))] [later 7]) x)
        (,predicate (box-immutable)) (,predicate (box-immutable x x))
        (,predicate) (,predicate (box-immutable x) (box-immutable x))
        (let ([box-immutable produce]) (,predicate (box-immutable x)))
        (let ([,predicate produce]) (,predicate (box-immutable x)))
        (,renamed (renamed-box-immutable x))
        (,predicate (box x)) (,predicate (vector x)) (,predicate '#&7) (,predicate 7)
        (unbox (box-immutable x)) (unbox (box x))))
    (set! contexts (+ contexts (length expressions)))
    (for* ([expression (in-list expressions)] [again? '(#f #t)] [debug? '(#f #t)])
      (define source (datum->syntax #'here `(lambda (x produce) ,expression)))
      (parameterize ([current-debug-allocations? debug?] [current-debug-procedures? debug?])
        (define previous (simplified source 'legacy again?))
        (for ([mode '(compare metadata)])
          (check-equal? (simplified source mode again?) previous (format "~s" expression))))))
  (printf "box-immutable comparison: ~a contexts, both debug settings and one/two passes\n" contexts))

(test-case "both projections require reviewed result facts, not allocation annotations"
  (define entry (primitive-semantics-ref primitive-semantics-table '(core box-immutable)))
  (define signature (car (primitive-semantics-signatures entry)))
  (for ([result '((values box) (values immutable-box))])
    (define changed
      (struct-copy primitive-semantics entry [predicate 'unknown] [rewrites '()] [notes '()]
        [signatures
         (list (struct-copy primitive-signature signature
                 [results result] [arguments (list (primitive-argument 'renamed 'any))]
                 [requirements '((future-check))]
                 [behavior (primitive-behavior 'unknown 'unknown 'unknown 'unknown 'never)]))]))
    (define table (hash-set primitive-semantics-table '(core box-immutable) changed))
    (define projection (make-primitive-result-predicate-table table))
    (check-equal? (hash-ref projection '((core box-immutable) (core box?))) '(constant #t))
    (define immutable-result? (equal? result '(values immutable-box)))
    (check-equal? (hash-ref projection '((core box-immutable) (core mutable-box?))) (and immutable-result? '(constant #f)))
    (check-equal? (hash-ref projection '((core box-immutable) (core immutable-box?))) (and immutable-result? '(constant #t)))
    (check-equal? (hash-ref (make-primitive-result-mutability-table table) '(core box-immutable))
                  (and immutable-result? 'immutable)))
  (for ([project (list make-primitive-result-predicate-table make-primitive-result-mutability-table)])
    (check-exn #rx"missing approved declaration"
               (lambda () (project (hash-remove primitive-semantics-table '(core box-immutable)))))))

(test-case "unsupported declarations decline every fold without legacy fallback"
  (define entry (primitive-semantics-ref primitive-semantics-table '(core box-immutable)))
  (define signature (car (primitive-semantics-signatures entry)))
  (define signatures
    (append
     (for/list ([result '(unknown never (values) (values any) (values mutable-box)
                                 (values mutable-vector) (values immutable-box any)
                                 (values #:rest immutable-box) (same-values xs))])
       (struct-copy primitive-signature signature [results result]
         [behavior (struct-copy primitive-behavior (primitive-signature-behavior signature) [allocation '(fresh immutable)])]))
     (list (struct-copy primitive-signature signature [arguments '()])
           (struct-copy primitive-signature signature [arguments (list (primitive-argument 'x 'box))])
           (struct-copy primitive-signature signature [arguments (list (primitive-argument 'x 'any) (primitive-argument 'y 'any))])
           (struct-copy primitive-signature signature [rest (primitive-argument 'xs 'any)])
           (struct-copy primitive-signature signature [last (primitive-argument 'tail 'any)])
           (struct-copy primitive-signature signature [keywords (list (primitive-keyword '#:x (primitive-argument 'x 'any) #t))]))))
  (define entries
    (append (for/list ([sigs (append (map list signatures) (list '() (list signature signature)))])
              (struct-copy primitive-semantics entry [signatures sigs]))
            (list (struct-copy primitive-semantics entry [binding '(provider box-immutable)])
                  (struct-copy primitive-semantics entry [lowering 'unknown]))))
  (for ([changed (in-list entries)])
    (define table (hash-set primitive-semantics-table '(core box-immutable) changed))
    (define proofs (make-primitive-result-mutability-table table))
    (define projection (make-primitive-result-predicate-table table))
    (parameterize ([current-primitive-result-mutability-mode 'metadata])
      (check-false (primitive-result-mutability-ref '(core box-immutable)
                    (lambda () (error 'legacy "unexpected fallback")) #:proofs proofs)))
    (parameterize ([current-primitive-result-mutability-mode 'compare])
      (check-exn #rx"mutability disagreement"
                 (lambda () (primitive-result-mutability-ref '(core box-immutable) (lambda () 'immutable) #:proofs proofs))))
    (for ([predicate '(box? mutable-box? immutable-box?)] [answer '(#t #f #t)])
      (parameterize ([current-primitive-result-predicate-mode 'metadata])
        (check-false (primitive-result-predicate-ref '(core box-immutable) (list 'core predicate)
                      (lambda () (error 'legacy "unexpected fallback")) #:answers projection)))
      (parameterize ([current-primitive-result-predicate-mode 'compare])
        (check-exn #rx"predicate disagreement"
                   (lambda () (primitive-result-predicate-ref '(core box-immutable) (list 'core predicate)
                                (lambda () (list 'constant answer)) #:answers projection)))))))

(test-case "comparison requires exact agreement for every new answer"
  (check-eq? (compiler:primitive-result-mutability/legacy 'box-immutable) 'immutable)
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-result-mutability-mode mode])
      (check-eq? (compiler:primitive-result-mutability 'box-immutable) 'immutable)))
  (parameterize ([current-primitive-result-mutability-mode 'compare])
    (for ([wrong '(#f mutable)])
      (check-exn #rx"mutability disagreement"
                 (lambda () (primitive-result-mutability-ref '(core box-immutable) (lambda () wrong))))
      (check-exn #rx"mutability disagreement"
                 (lambda () (primitive-result-mutability-ref '(core box-immutable) (lambda () 'immutable)
                              #:proofs (hash '(core box-immutable) wrong))))))
  (for ([predicate '(box? mutable-box? immutable-box?)] [answer '(#t #f #t)])
    (define key (list '(core box-immutable) (list 'core predicate)))
    (define expected (list 'constant answer))
    (check-equal? (compiler:primitive-result-predicate/legacy 'box-immutable predicate) expected)
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-result-predicate-mode mode])
        (check-equal? (compiler:primitive-result-predicate 'box-immutable predicate) expected)))
    (parameterize ([current-primitive-result-predicate-mode 'compare])
      (for ([wrong (list #f (list 'constant (not answer)))])
        (check-exn #rx"predicate disagreement"
                   (lambda () (primitive-result-predicate-ref '(core box-immutable) (list 'core predicate) (lambda () wrong))))
        (check-exn #rx"predicate disagreement"
                   (lambda () (primitive-result-predicate-ref '(core box-immutable) (list 'core predicate)
                                (lambda () expected) #:answers (hash key wrong))))))))

(test-case "ownership checks accept renames and reject unrelated, provider and FFI bindings"
  (define lexical (let ([box-immutable values]) (quote-syntax box-immutable #:local)))
  (for ([key (list primitive-result-mutability-binding-key primitive-result-predicate-binding-key)])
    (check-equal? (key #'renamed-box-immutable compiler:simplify-primitive-identifier) '(core box-immutable))
    (for ([id (list lexical (car foreign-ids) (datum->syntax #f 'box-immutable))])
      (check-false (key id compiler:simplify-primitive-identifier))))
  (parameterize ([current-primitive-result-mutability-mode 'metadata]
                 [current-primitive-result-predicate-mode 'metadata])
    (check-eq? (compiler:primitive-result-mutability (variable #'renamed-box-immutable)) 'immutable)
    (for ([id (list lexical (car foreign-ids) (datum->syntax #f 'box-immutable))])
      (check-false (compiler:primitive-result-mutability id)))
    (for ([predicate '(box? mutable-box? immutable-box?)]
          [renamed (list #'renamed-box? #'renamed-mutable-box? #'renamed-immutable-box?)]
          [unrelated (list (cadr foreign-ids) (list-ref foreign-ids 3) (list-ref foreign-ids 4))]
          [answer '(#t #f #t)])
      (check-equal? (compiler:primitive-result-predicate (variable #'renamed-box-immutable) (variable renamed)) (list 'constant answer))
      (check-false (compiler:primitive-result-predicate 'box-immutable unrelated))
      (check-false (compiler:primitive-result-predicate (car foreign-ids) predicate))
      (for ([name (in-list (list 'box-immutable predicate))])
        (parameterize ([current-provider-owned-primitive-aliases (seteq name)])
          (check-false (compiler:primitive-result-predicate 'box-immutable predicate)))
        (dynamic-wind
          void
          (lambda ()
            (parameterize ([current-ffi-foreigns (list (foreign name "probe" "foreign" '(value) '(value)))])
              (compiler:reset-ffi-primitives)
              (check-false (compiler:primitive-result-predicate 'box-immutable predicate))
              (when (eq? name 'box-immutable) (check-false (compiler:primitive-result-mutability name)))))
          compiler:reset-ffi-primitives)))
    (parameterize ([current-provider-owned-primitive-aliases (seteq 'box-immutable)])
      (check-false (compiler:primitive-result-mutability 'box-immutable)))
    (check-eq? (compiler:primitive-result-mutability 'box-immutable) 'immutable)))
