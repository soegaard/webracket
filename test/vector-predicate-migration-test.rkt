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
  ;; vector : any/c -> any/c
  ;;   Supply unrelated bindings with core spellings.
  (define (vector x) x)
  (define vector? vector)
  (define immutable? vector)
  (define mutable-vector? vector)
  (define immutable-vector? vector)
  (define foreign-ids (list #'vector #'vector? #'immutable? #'mutable-vector? #'immutable-vector?)))
(require (submod "." foreign-provider)
         (only-in racket/base [vector renamed-vector] [vector? renamed-vector?] [immutable? renamed-immutable?])
         (only-in racket/mutability [mutable-vector? renamed-mutable-vector?] [immutable-vector? renamed-immutable-vector?]))

(define predicates '(vector? immutable? mutable-vector? immutable-vector?))
(define answers '(#t #f #t #f))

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

(test-case "all four existing folds preserve every operand, including zero and variadic calls"
  (for ([predicate (in-list predicates)] [answer (in-list answers)])
    (for* ([operands '(() (x) (x x) ((produce)) ((produce) x (produce)) (x x x x x x))] [again? '(#f #t)])
      (define source (datum->syntax #'here `(lambda (x produce) (,predicate (vector ,@operands)))))
      (define ir (simplified source 'legacy again?))
      (check-equal? (calls predicate ir) '())
      (check-equal? (calls 'vector ir) '())
      (check-not-false (member `(quote ,answer) (calls 'quote ir)))
      (define producers (count (lambda (operand) (equal? operand '(produce))) operands))
      (check-equal? (length (calls 'produce ir)) producers)
      (when (positive? producers) (check-not-false (member 'let-values (flatten ir))))
      (unless again? (printf "vector baseline: ~s -> ~s\n" (syntax->datum source) ir)))))

(test-case "legacy, comparison and metadata preserve exact IR for all four folds"
  (define contexts 0)
  (for ([predicate (in-list predicates)])
    (define renamed (string->symbol (format "renamed-~a" predicate)))
    (define expressions
      `((,predicate (vector x)) (,predicate (vector (produce)))
        (,predicate (vector #f)) (,predicate (vector '()))
        (,predicate (vector (values))) (,predicate (vector (values 1 2)))
        (,predicate (vector (car #f)))
        (,predicate (vector (begin (display 'operand) x)))
        (let ([result (,predicate (vector (produce)))]) result)
        (begin (,predicate (vector (produce))) 42)
        (letrec ([x (,predicate (vector x))]) x)
        (letrec ([x (,predicate (vector later))] [later 7]) x)
        (,predicate (vector)) (,predicate (vector x x))
        (,predicate) (,predicate (vector x) (vector x))
        (let ([vector produce]) (,predicate (vector x)))
        (let ([,predicate produce]) (,predicate (vector x)))
        (,renamed (renamed-vector x))
        (,predicate (box x)) (,predicate (vector-immutable x)) (,predicate '#(7)) (,predicate 7)
        (vector-ref (vector x) 0) (vector-length (vector x))
        (,predicate (vector x x x x x x)) (,renamed (renamed-vector))
        (,predicate (vector (produce) (produce) (produce)))
        (,predicate (vector (begin (display 'a) x) (begin (display 'b) x)))))
    (set! expressions
          (append expressions
                  (for*/list ([index '(0 1 2)] [failure '((values) (values 1 2) (car #f))])
                    `(,predicate (vector ,@(for/list ([i '(0 1 2)]) (if (= i index) failure '(produce))))))))
    (set! contexts (+ contexts (length expressions)))
    (for* ([expression (in-list expressions)] [again? '(#f #t)] [debug? '(#f #t)])
      (define source (datum->syntax #'here `(lambda (x produce) ,expression)))
      (parameterize ([current-debug-allocations? debug?] [current-debug-procedures? debug?])
        (define previous (simplified source 'legacy again?))
        (for ([mode '(compare metadata)])
          (check-equal? (simplified source mode again?) previous (format "~s" expression))))))
  (printf "vector comparison: ~a contexts, both debug settings and one/two passes\n" contexts))

(test-case "both projections require reviewed result facts, not allocation annotations"
  (define entry (primitive-semantics-ref primitive-semantics-table '(core vector)))
  (define signature (car (primitive-semantics-signatures entry)))
  (for ([result '((values vector) (values mutable-vector))])
    (define changed
      (struct-copy primitive-semantics entry [predicate 'unknown] [rewrites '()] [notes '()]
        [signatures
         (list (struct-copy primitive-signature signature
                 [results result] [rest (primitive-argument 'renamed 'any)]
                 [requirements '((future-check))]
                 [behavior (primitive-behavior 'unknown 'unknown 'unknown 'unknown 'never)]))]))
    (define table (hash-set primitive-semantics-table '(core vector) changed))
    (define projection (make-primitive-result-predicate-table table))
    (check-equal? (hash-ref projection '((core vector) (core vector?))) '(constant #t))
    (define mutable-result? (equal? result '(values mutable-vector)))
    (check-equal? (hash-ref projection '((core vector) (core mutable-vector?))) (and mutable-result? '(constant #t)))
    (check-equal? (hash-ref projection '((core vector) (core immutable-vector?))) (and mutable-result? '(constant #f)))
    (check-equal? (hash-ref (make-primitive-result-mutability-table table) '(core vector))
                  (and mutable-result? 'mutable)))
  (for ([project (list make-primitive-result-predicate-table make-primitive-result-mutability-table)])
    (check-exn #rx"missing approved declaration"
               (lambda () (project (hash-remove primitive-semantics-table '(core vector)))))))

(test-case "unsupported declarations decline every fold without legacy fallback"
  (define entry (primitive-semantics-ref primitive-semantics-table '(core vector)))
  (define signature (car (primitive-semantics-signatures entry)))
  (define signatures
    (append
     (for/list ([result '(unknown never (values) (values any) (values immutable-box)
                                 (values mutable-box) (values boolean) (values mutable-vector any)
                                 (values #:rest mutable-vector) (same-values elements))])
       (struct-copy primitive-signature signature [results result]
         [behavior (struct-copy primitive-behavior (primitive-signature-behavior signature) [allocation '(fresh mutable)])]))
     (list (struct-copy primitive-signature signature [rest #f])
           (struct-copy primitive-signature signature [rest (primitive-argument 'elements 'box)])
           (struct-copy primitive-signature signature [arguments (list (primitive-argument 'x 'any))])
           (struct-copy primitive-signature signature [arguments (list (primitive-argument 'x 'any) (primitive-argument 'y 'any))])
           (struct-copy primitive-signature signature [last (primitive-argument 'tail 'any)])
           (struct-copy primitive-signature signature [keywords (list (primitive-keyword '#:x (primitive-argument 'x 'any) #t))]))))
  (define entries
    (append (for/list ([sigs (append (map list signatures) (list '() (list signature signature)))])
              (struct-copy primitive-semantics entry [signatures sigs]))
            (list (struct-copy primitive-semantics entry [binding '(provider vector)])
                  (struct-copy primitive-semantics entry [lowering 'unknown]))))
  (for ([changed (in-list entries)])
    (define table (hash-set primitive-semantics-table '(core vector) changed))
    (define proofs (make-primitive-result-mutability-table table))
    (define projection (make-primitive-result-predicate-table table))
    (parameterize ([current-primitive-result-mutability-mode 'metadata])
      (check-false (primitive-result-mutability-ref '(core vector)
                    (lambda () (error 'legacy "unexpected fallback")) #:proofs proofs)))
    (parameterize ([current-primitive-result-mutability-mode 'compare])
      (check-exn #rx"mutability disagreement"
                 (lambda () (primitive-result-mutability-ref '(core vector) (lambda () 'mutable) #:proofs proofs))))
    (for ([predicate '(vector? mutable-vector? immutable-vector?)] [answer '(#t #t #f)])
      (parameterize ([current-primitive-result-predicate-mode 'metadata])
        (check-false (primitive-result-predicate-ref '(core vector) (list 'core predicate)
                      (lambda () (error 'legacy "unexpected fallback")) #:answers projection)))
      (parameterize ([current-primitive-result-predicate-mode 'compare])
        (check-exn #rx"predicate disagreement"
                   (lambda () (primitive-result-predicate-ref '(core vector) (list 'core predicate)
                                (lambda () (list 'constant answer)) #:answers projection)))))))

(test-case "comparison requires exact agreement for every new answer"
  (check-eq? (compiler:primitive-result-mutability/legacy 'vector) 'mutable)
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-result-mutability-mode mode])
      (check-eq? (compiler:primitive-result-mutability 'vector) 'mutable)))
  (parameterize ([current-primitive-result-mutability-mode 'compare])
    (for ([wrong '(#f immutable)])
      (check-exn #rx"mutability disagreement"
                 (lambda () (primitive-result-mutability-ref '(core vector) (lambda () wrong))))
      (check-exn #rx"mutability disagreement"
                 (lambda () (primitive-result-mutability-ref '(core vector) (lambda () 'mutable)
                              #:proofs (hash '(core vector) wrong))))))
  (for ([predicate '(vector? mutable-vector? immutable-vector?)] [answer '(#t #t #f)])
    (define key (list '(core vector) (list 'core predicate)))
    (define expected (list 'constant answer))
    (check-equal? (compiler:primitive-result-predicate/legacy 'vector predicate) expected)
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-result-predicate-mode mode])
        (check-equal? (compiler:primitive-result-predicate 'vector predicate) expected)))
    (parameterize ([current-primitive-result-predicate-mode 'compare])
      (for ([wrong (list #f (list 'constant (not answer)))])
        (check-exn #rx"predicate disagreement"
                   (lambda () (primitive-result-predicate-ref '(core vector) (list 'core predicate) (lambda () wrong))))
        (check-exn #rx"predicate disagreement"
                   (lambda () (primitive-result-predicate-ref '(core vector) (list 'core predicate)
                                (lambda () expected) #:answers (hash key wrong))))))))

(test-case "ownership checks accept renames and reject unrelated, provider and FFI bindings"
  (define lexical (let ([vector values]) (quote-syntax vector #:local)))
  (for ([key (list primitive-result-mutability-binding-key primitive-result-predicate-binding-key)])
    (check-equal? (key #'renamed-vector compiler:simplify-primitive-identifier) '(core vector))
    (for ([id (list lexical (car foreign-ids) (datum->syntax #f 'vector))])
      (check-false (key id compiler:simplify-primitive-identifier))))
  (parameterize ([current-primitive-result-mutability-mode 'metadata]
                 [current-primitive-result-predicate-mode 'metadata])
    (check-eq? (compiler:primitive-result-mutability (variable #'renamed-vector)) 'mutable)
    (for ([id (list lexical (car foreign-ids) (datum->syntax #f 'vector))])
      (check-false (compiler:primitive-result-mutability id)))
    (for ([predicate '(vector? mutable-vector? immutable-vector?)]
          [renamed (list #'renamed-vector? #'renamed-mutable-vector? #'renamed-immutable-vector?)]
          [unrelated (list (cadr foreign-ids) (list-ref foreign-ids 3) (list-ref foreign-ids 4))]
          [answer '(#t #t #f)])
      (check-equal? (compiler:primitive-result-predicate (variable #'renamed-vector) (variable renamed)) (list 'constant answer))
      (check-false (compiler:primitive-result-predicate 'vector unrelated))
      (check-false (compiler:primitive-result-predicate (car foreign-ids) predicate))
      (for ([name (in-list (list 'vector predicate))])
        (parameterize ([current-provider-owned-primitive-aliases (seteq name)])
          (check-false (compiler:primitive-result-predicate 'vector predicate)))
        (dynamic-wind
          void
          (lambda ()
            (parameterize ([current-ffi-foreigns (list (foreign name "probe" "foreign" '(value) '(value)))])
              (compiler:reset-ffi-primitives)
              (check-false (compiler:primitive-result-predicate 'vector predicate))
              (when (eq? name 'vector) (check-false (compiler:primitive-result-mutability name)))))
          compiler:reset-ffi-primitives)))
    (parameterize ([current-provider-owned-primitive-aliases (seteq 'vector)])
      (check-false (compiler:primitive-result-mutability 'vector)))
    (check-eq? (compiler:primitive-result-mutability 'vector) 'mutable)))
