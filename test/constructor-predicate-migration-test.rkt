#lang racket

(require rackunit file/sha1 racket/mutability racket/symbol racket/keyword
         (only-in racket/base
                  [immutable? batch:immutable?] [vector-immutable batch:vector-immutable]
                  [vector->immutable-vector batch:vector->immutable-vector]
                  [string batch:string] [make-string batch:make-string] [string-copy batch:string-copy]
                  [string->immutable-string batch:string->immutable-string]
                  [string-append-immutable batch:string-append-immutable]
                  [bytes batch:bytes] [make-bytes batch:make-bytes] [bytes->immutable-bytes batch:bytes->immutable-bytes])
         (only-in racket/mutability
                  [immutable-string? batch:immutable-string?] [mutable-string? batch:mutable-string?]
                  [immutable-bytes? batch:immutable-bytes?] [mutable-bytes? batch:mutable-bytes?])
         (only-in racket/symbol [symbol->immutable-string batch:symbol->immutable-string])
         (only-in racket/keyword [keyword->immutable-string batch:keyword->immutable-string])
         "support/constructor-predicate-cases.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-result-mutability.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-result-predicate.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-semantics.rkt"
         (prefix-in compiler: (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                                      parse unexpand simplify-LFE unparse-all unparse-LFE reset-counter!
                                      primitive-result-mutability primitive-result-predicate
                                      simplify-primitive-identifier reset-ffi-primitives))
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-debug-allocations? current-debug-procedures?
                  current-provider-owned-primitive-aliases current-ffi-foreigns)
         (only-in "../pkgs/webracket-lib/compiler/private/structs.rkt" foreign variable)
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand))

(module other racket/base
  (provide other-string-id other-mutable-string-id)
  (define string values)
  (define mutable-string? values)
  (define other-string-id #'string)
  (define other-mutable-string-id #'mutable-string?))
(require (submod "." other))

;; simplified : datum? symbol? boolean? -> datum?
;;   Expand and simplify with stable generated names and the selected result queries.
(define (simplified expression mode twice?)
  (parameterize ([current-primitive-result-mutability-mode mode]
                 [current-primitive-result-predicate-mode mode])
    (compiler:reset-counter!)
    (define source (datum->syntax #'here expression))
    (define once (compiler:simplify-LFE (compiler:parse (compiler:unexpand (topexpand source)))))
    (compiler:unparse-all (compiler:unparse-LFE (if twice? (compiler:simplify-LFE once) once)))))

;; count-calls : symbol? datum? -> exact-nonnegative-integer?
;;   Count matching applications without traversing formals or quoted data.
(define (count-calls name datum)
  (match datum
    [(list 'quote _) 0]
    [(list (or 'λ 'lambda) _ body ...) (count-calls name body)]
    [(cons a d) (+ (if (eq? a name) 1 0) (count-calls name a) (count-calls name d))]
    [_ 0]))

;; renamed : symbol? -> symbol?
;;   Name the alias bound above for a reviewed core import.
(define (renamed name) (string->symbol (format "batch:~a" name)))

;; contexts : constructor-fold? -> list?
;;   Include each observed arity, argument failures, value checks, and renamed/shadowed bindings.
(define (contexts fold)
  (match-define (constructor-fold constructor predicate answer good-calls bad-calls) fold)
  (define count (length (last good-calls)))
  (define args (make-list count 'x))
  (define app `(,predicate (,constructor ,@args)))
  (define rejected-counts
    (cond [(memq constructor '(make-string make-bytes)) '(0 3)]
          [(andmap (lambda (args) (= (length args) 1)) good-calls) '(0 2)]
          [else '()]))
  (remove-duplicates
   (append
    (for/list ([args (in-list good-calls)]) `(,predicate (,constructor ,@(make-list (length args) 'x))))
    (for/list ([bad (in-list bad-calls)]) `(,predicate (,constructor ,@(cadr bad))))
    (for/list ([n (in-list rejected-counts)]) `(,predicate (,constructor ,@(make-list n 'x))))
    `((let ([result ,app]) result)
      (begin ,app 42)
      (,predicate (,constructor (begin (display 'operand) (produce)) ,@(cdr args)))
      (,predicate (,constructor (values) ,@(cdr args)))
      (,predicate (,constructor (values 1 2) ,@(cdr args)))
      (letrec ([result (,predicate (,constructor later ,@(cdr args)))] [later x]) result)
      (let ([,constructor produce]) ,app)
      (let ([,predicate produce]) ,app)
      (,(renamed predicate) (,(renamed constructor) ,@args))))))

(test-case "the independent legacy rules fold all 22 pairs and retain the reviewed evaluations"
  (check-equal? (length constructor-folds) 22)
  (for ([fold (in-list constructor-folds)])
    (match-define (constructor-fold constructor predicate answer good-calls _) fold)
    (for ([argc (in-list (remove-duplicates (map length good-calls)))])
      (define source `(lambda (produce) (,predicate (,constructor ,@(make-list argc '(produce))))))
      (for ([twice? '(#f #t)])
        (define ir (simplified source 'legacy twice?))
        (check-equal? (count-calls constructor ir) (if (eq? constructor 'vector-immutable) 0 1) (~s source))
        (check-equal? (count-calls predicate ir) 0 (~s source))
        (check-equal? (count-calls 'produce ir) argc (~s source))
        (check-not-false (member answer (flatten ir)) (~s source))
        (when (positive? argc) (check-not-false (member 'let-values (flatten ir)) (~s source)))))))

(test-case "every migrated expression has the same simplified code in legacy, comparison and metadata modes"
  (define previous-output (open-output-bytes))
  (define context-count 0)
  (for ([fold (in-list constructor-folds)])
    (define expressions (contexts fold))
    (set! context-count (+ context-count (length expressions)))
    (for* ([expression (in-list expressions)] [debug? '(#f #t)] [twice? '(#f #t)])
      (define source `(lambda (x produce) ,expression))
      (parameterize ([current-debug-allocations? debug?] [current-debug-procedures? debug?])
        (define previous (simplified source 'legacy twice?))
        (write previous previous-output)
        (newline previous-output)
        (for ([mode '(compare metadata)])
          (check-equal? (simplified source mode twice?) previous (~s source))))))
  (printf "constructor predicate comparison: ~a contexts, both debug settings and one/two passes, legacy SHA-1 ~a\n"
          context-count (sha1 (open-input-bytes (get-output-bytes previous-output)))))

(test-case "only the reviewed pairs supply facts and comparison requires exact answers"
  (define mutabilities (make-primitive-result-mutability-table primitive-semantics-table))
  (define predicates   (make-primitive-result-predicate-table primitive-semantics-table))
  (check-equal? (hash-count mutabilities) 16)
  (check-equal? (hash-count predicates) 22)
  (for ([fold (in-list constructor-folds)])
    (match-define (constructor-fold constructor predicate answer _ _) fold)
    (define ckey (list 'core constructor))
    (define pkey (list 'core predicate))
    (define id (datum->syntax #'here (renamed constructor)))
    (define pred-id (datum->syntax #'here (renamed predicate)))
    (check-equal? (primitive-result-mutability-binding-key id compiler:simplify-primitive-identifier) ckey)
    (cond
      [(eq? predicate 'immutable?)
       (define expected (if answer 'immutable 'mutable))
       (check-eq? (hash-ref mutabilities ckey) expected)
       (for ([mode '(legacy compare metadata)])
         (parameterize ([current-primitive-result-mutability-mode mode])
           (check-eq? (compiler:primitive-result-mutability (variable id)) expected)))
       (parameterize ([current-primitive-result-mutability-mode 'compare])
         (for ([wrong (list #f (if answer 'mutable 'immutable))])
           (check-exn #rx"mutability disagreement"
                      (lambda () (primitive-result-mutability-ref ckey (lambda () wrong))))))]
      [else
       (define expected (list 'constant answer))
       (check-equal? (hash-ref predicates (list ckey pkey)) expected)
       (for ([mode '(legacy compare metadata)])
         (parameterize ([current-primitive-result-predicate-mode mode])
           (check-equal? (compiler:primitive-result-predicate (variable id) (variable pred-id)) expected)))
       (parameterize ([current-primitive-result-predicate-mode 'compare])
         (for ([wrong (list #f (list 'constant (not answer)))])
           (check-exn #rx"predicate disagreement"
                      (lambda () (primitive-result-predicate-ref ckey pkey (lambda () wrong))))))]))
  (for ([pair '((vector-immutable vector?) (vector->immutable-vector immutable-vector?)
                (string-append-immutable immutable-string?) (symbol->immutable-string immutable-string?)
                (make-bytes mutable-bytes?) (bytes->immutable-bytes immutable-bytes?) (string string?) (bytes bytes?))])
    (check-false (hash-has-key? predicates (map (lambda (name) (list 'core name)) pair)))))

(test-case "invalid declarations decline the fold without using legacy facts"
  (for ([fold (in-list constructor-folds)] #:when (eq? (constructor-fold-predicate fold) 'immutable?))
    (define name (constructor-fold-constructor fold))
    (define key (list 'core name))
    (define entry (primitive-semantics-ref primitive-semantics-table key))
    (define signatures (primitive-semantics-signatures entry))
    (define signature (car signatures))
    (define shape-changes
      (list (struct-copy primitive-signature signature
              [rest (if (primitive-signature-rest signature) #f (primitive-argument 'rest 'any))])
            (struct-copy primitive-signature signature
              [arguments (cons (primitive-argument 'extra 'any) (primitive-signature-arguments signature))])
            (struct-copy primitive-signature signature [rest (primitive-argument 'invalid #f)])
            (struct-copy primitive-signature signature [last (primitive-argument 'tail 'any)])
            (struct-copy primitive-signature signature
              [keywords (list (primitive-keyword '#:other (primitive-argument 'other 'any) #t))])))
    (define result-changes
      (for/list ([result '(unknown (values any) (values) (values any any))])
        (struct-copy primitive-signature signature [results result]
          [behavior (struct-copy primitive-behavior (primitive-signature-behavior signature)
                      [allocation '(fresh mutable)])])))
    (define changes
      (append
       (for/list ([changed (in-list (append result-changes shape-changes))])
         (struct-copy primitive-semantics entry [signatures (cons changed (cdr signatures))]))
       (list (struct-copy primitive-semantics entry [binding (list 'provider 'example name)])
             (struct-copy primitive-semantics entry [lowering 'unknown]))))
    (for ([changed (in-list changes)])
      (define table (hash-set primitive-semantics-table key changed))
      ;; unexpected-fallback : -> nothing
      ;;   Fail if an adopted but unsupported declaration uses an old fact.
      (define (unexpected-fallback) (error 'metadata "adopted fold used a legacy answer"))
      (parameterize ([current-primitive-result-mutability-mode 'metadata]
                     [current-primitive-result-predicate-mode 'metadata])
        (check-false (primitive-result-mutability-ref key unexpected-fallback
                       #:proofs (make-primitive-result-mutability-table table)))
        (define answers (make-primitive-result-predicate-table table))
        (for ([row (in-list constructor-folds)]
              #:when (and (eq? name (constructor-fold-constructor row))
                          (not (eq? 'immutable? (constructor-fold-predicate row)))))
          (define pkey (list 'core (constructor-fold-predicate row)))
          (check-false (primitive-result-predicate-ref key pkey unexpected-fallback #:answers answers)))))))

(test-case "same-named lexical, foreign, provider-owned and FFI bindings do not acquire core result facts"
  (define lexical (let ([string values]) (quote-syntax string #:local)))
  (parameterize ([current-primitive-result-mutability-mode 'metadata]
                 [current-primitive-result-predicate-mode 'metadata])
    (for ([id (list lexical other-string-id (datum->syntax #f 'string))])
      (check-false (compiler:primitive-result-mutability id))
      (check-false (compiler:primitive-result-predicate id 'mutable-string?)))
    (check-false (compiler:primitive-result-predicate 'string other-mutable-string-id))
    (for ([name '(string mutable-string?)])
      (parameterize ([current-provider-owned-primitive-aliases (seteq name)])
        (check-false (compiler:primitive-result-predicate 'string 'mutable-string?))
        (when (eq? name 'string) (check-false (compiler:primitive-result-mutability name))))
      (dynamic-wind
        void
        (lambda ()
          (parameterize ([current-ffi-foreigns (list (foreign name "probe" "foreign" '(value) '(value)))])
            (compiler:reset-ffi-primitives)
            (check-false (compiler:primitive-result-predicate 'string 'mutable-string?))
            (when (eq? name 'string) (check-false (compiler:primitive-result-mutability name)))))
        compiler:reset-ffi-primitives))
    (check-eq? (compiler:primitive-result-mutability 'string) 'mutable)))
