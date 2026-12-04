#lang racket

(require rackunit racket/mutability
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
  ;; make-vector : any/c -> any/c
  ;;   Supply unrelated bindings with the core spellings.
  (define (make-vector x) x)
  (define vector? make-vector)
  (define mutable-vector? make-vector)
  (define immutable-vector? make-vector)
  (define foreign-ids (list #'make-vector #'vector? #'mutable-vector? #'immutable-vector?)))
(require (submod "." foreign-provider)
         (only-in racket/base [make-vector renamed-make-vector] [vector? renamed-vector?])
         (only-in racket/mutability [mutable-vector? renamed-mutable-vector?] [immutable-vector? renamed-immutable-vector?]))

(define predicates '(vector? mutable-vector? immutable-vector?))
(define answers '((constant #t) (constant #t) (constant #f)))
(define repros
  (list #'(lambda (n fill) (vector? (make-vector n fill)))
        #'(lambda (n fill) (mutable-vector? (make-vector n fill)))
        #'(lambda (n fill) (immutable-vector? (make-vector n fill)))))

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
;;   Collect complete applications from the small unparsed regression expressions.
(define (calls name datum)
  (cond [(pair? datum) (append (if (eq? (car datum) name) (list datum) '())
                              (calls name (car datum)) (calls name (cdr datum)))]
        [else '()]))

(test-case "baseline retains all three predicates around make-vector"
  (for ([predicate (in-list predicates)] [source (in-list repros)])
    (for ([again? '(#f #t)])
      (define ir (simplified source 'legacy again?))
      (check-equal? (count (lambda (x) (eq? x predicate)) (flatten ir)) 1)
      (check-equal? (count (lambda (x) (eq? x 'make-vector)) (flatten ir)) 1))
    (printf "make-vector predicate baseline: ~s -> ~s\n" (syntax->datum source) (simplified source 'legacy))))

(test-case "metadata removes each predicate and keeps the complete constructor exactly once"
  (define constructors
    '((make-vector n) (make-vector n fill) (make-vector 0) (make-vector 0 fill)
      (make-vector -1) (make-vector #f) (make-vector 536870912)
      (make-vector) (make-vector n fill extra)
      (make-vector (values)) (make-vector (values 1 2))
      (make-vector 0 (values)) (make-vector 0 (values 1 2))
      (make-vector (begin (display 'size) n) (begin (display 'fill) fill))
      (make-vector (produce)) (make-vector 0 (produce))))
  (for ([predicate (in-list predicates)] [answer (in-list answers)])
    (for* ([constructor (in-list constructors)] [again? '(#f #t)] [debug? '(#f #t)])
      (define source (datum->syntax #'here `(lambda (n fill extra produce) (,predicate ,constructor))))
      (parameterize ([current-debug-allocations? debug?] [current-debug-procedures? debug?])
        (define previous (simplified source 'legacy again?))
        (define result (simplified source 'metadata again?))
        (check-equal? (simplified source 'compare again?) previous)
        (check-equal? (length (calls predicate previous)) 1)
        (check-equal? (calls predicate result) '())
        (check-equal? (calls 'make-vector result) (calls 'make-vector previous))
        (check-equal? (length (calls 'make-vector result)) 1)
        (check-not-false (member `(quote ,(cadr answer)) (calls 'quote result)))))
    (printf "make-vector predicate metadata: ~s\n"
            (simplified (list-ref repros (index-of predicates predicate)) 'metadata)))
  (printf "make-vector predicate folds: ~a contexts, both debug settings and one/two passes\n" (* 3 (length constructors))))

(test-case "result projection is explicit and independent of allocation annotations"
  (define projection (make-primitive-result-predicate-table primitive-semantics-table))
  (check-equal? (for/hash ([(pair answer) (in-hash projection)]
                           #:when (member (car pair) '((core make-vector) (core box) (core box-immutable) (core vector))))
                  (values pair answer))
                (hash '((core make-vector) (core vector?)) '(constant #t)
                      '((core make-vector) (core mutable-vector?)) '(constant #t)
                      '((core make-vector) (core immutable-vector?)) '(constant #f)
                      '((core box) (core box?)) '(constant #t)
                      '((core box) (core mutable-box?)) '(constant #t)
                      '((core box) (core immutable-box?)) '(constant #f)
                      '((core box-immutable) (core box?)) '(constant #t)
                      '((core box-immutable) (core mutable-box?)) '(constant #f)
                      '((core box-immutable) (core immutable-box?)) '(constant #t)
                      '((core vector) (core vector?)) '(constant #t)
                      '((core vector) (core mutable-vector?)) '(constant #t)
                      '((core vector) (core immutable-vector?)) '(constant #f)))
  (check-true (immutable? projection))
  (check-exn #rx"missing approved declaration"
             (lambda () (make-primitive-result-predicate-table (hash-remove primitive-semantics-table '(core make-vector)))))
  (define entry (primitive-semantics-ref primitive-semantics-table '(core make-vector)))
  (define changed
    (struct-copy primitive-semantics entry [predicate 'unknown] [rewrites '()] [notes '()]
      [signatures
       (reverse
        (for/list ([signature (in-list (primitive-semantics-signatures entry))])
          (struct-copy primitive-signature signature
            [arguments (for/list ([arg (in-list (primitive-signature-arguments signature))])
                         (struct-copy primitive-argument arg [name (gensym 'arg)]))]
            [requirements '((future-check))]
            [behavior (primitive-behavior 'unknown 'unknown 'unknown 'unknown 'never)])))]))
  (check-equal? (make-primitive-result-predicate-table (hash-set primitive-semantics-table '(core make-vector) changed)) projection)
  (check-equal? (make-primitive-result-predicate-table
                (hash-set primitive-semantics-table '(core future)
                          (struct-copy primitive-semantics entry [name 'future] [binding '(core future)]))) projection))

(test-case "unknown, non-vector and unsupported results never become a known false answer"
  (define entry (primitive-semantics-ref primitive-semantics-table '(core make-vector)))
  (define signatures (primitive-semantics-signatures entry))
  (define signature (car signatures))
  (define changed
    (append
     (for/list ([result '(unknown never (values) (values any) (values vector) (values box)
                                 (values mutable-vector any) (values #:rest mutable-vector) (same-values xs))])
       (struct-copy primitive-signature signature [results result]
         [behavior (struct-copy primitive-behavior (primitive-signature-behavior signature) [allocation '(fresh mutable)])]))
     (list (struct-copy primitive-signature signature [arguments '()])
           (struct-copy primitive-signature signature [arguments (list (primitive-argument 'n 'any))])
           (struct-copy primitive-signature signature [rest (primitive-argument 'xs 'any)])
           (struct-copy primitive-signature signature [last (primitive-argument 'tail 'any)])
           (struct-copy primitive-signature signature [keywords (list (primitive-keyword '#:x (primitive-argument 'x 'any) #t))]))))
  (define entries
    (append (for/list ([sigs (append (map (lambda (s) (list s (cadr signatures))) changed)
                                   (list '() (list signature) (list signature signature) (cons signature signatures)
                                         (list signature (struct-copy primitive-signature (cadr signatures) [results 'unknown]))))])
              (struct-copy primitive-semantics entry [signatures sigs]))
            (list (struct-copy primitive-semantics entry [binding '(provider make-vector)])
                  (struct-copy primitive-semantics entry [lowering 'unknown]))))
  (for ([changed-entry (in-list entries)])
    (define projection (make-primitive-result-predicate-table (hash-set primitive-semantics-table '(core make-vector) changed-entry)))
    (for ([predicate (in-list predicates)])
      (parameterize ([current-primitive-result-predicate-mode 'metadata])
        (check-false (primitive-result-predicate-ref '(core make-vector) (list 'core predicate)
                     (lambda () (error 'legacy "unexpected fallback")) #:answers projection)))
      (parameterize ([current-primitive-result-predicate-mode 'compare])
        (check-false (primitive-result-predicate-ref '(core make-vector) (list 'core predicate) (lambda () #f) #:answers projection))))))

(test-case "comparison accepts only the three reviewed refinements"
  (for ([predicate (in-list predicates)] [answer (in-list answers)])
    (define key (list '(core make-vector) (list 'core predicate)))
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-result-predicate-mode mode])
        (check-equal? (primitive-result-predicate-ref '(core make-vector) (list 'core predicate) (lambda () #f))
                      (and (eq? mode 'metadata) answer))))
    (parameterize ([current-primitive-result-predicate-mode 'compare])
      (check-exn #rx"predicate disagreement"
                 (lambda () (primitive-result-predicate-ref '(core make-vector) (list 'core predicate) (lambda () #f)
                              #:answers (hash key (list 'constant (not (cadr answer)))))))
      (check-exn #rx"predicate disagreement"
                 (lambda () (primitive-result-predicate-ref '(core make-vector) (list 'core predicate) (lambda () answer)
                              #:answers (hash key #f))))))
  (parameterize ([current-primitive-result-predicate-mode 'compare])
    (check-exn #rx"predicate disagreement"
               (lambda () (primitive-result-predicate-ref '(core future) '(core vector?) (lambda () #f)
                            #:answers (hash '((core future) (core vector?)) '(constant #t))))))
  (for* ([mode '(legacy compare metadata)] [constructor '(box future)] [predicate '(vector? immutable? future?)])
    (parameterize ([current-primitive-result-predicate-mode mode])
      (define calls 0)
      (check-false (primitive-result-predicate-ref (list 'core constructor) (list 'core predicate)
                    (lambda () (set! calls (add1 calls)) #f)))
      (check-equal? calls 1)))
  (check-exn exn:fail:contract? (lambda () (current-primitive-result-predicate-mode 'typo))))

(test-case "both primitive bindings exclude lexical, foreign, provider-owned and FFI names"
  (define names '(make-vector vector? mutable-vector? immutable-vector?))
  (define renamed (list #'renamed-make-vector #'renamed-vector? #'renamed-mutable-vector? #'renamed-immutable-vector?))
  (define lexical (let ([make-vector values] [vector? values] [mutable-vector? values] [immutable-vector? values])
                    (list (quote-syntax make-vector #:local) (quote-syntax vector? #:local)
                          (quote-syntax mutable-vector? #:local) (quote-syntax immutable-vector? #:local))))
  (for ([name (in-list names)] [id (in-list renamed)])
    (check-equal? (primitive-result-predicate-binding-key id compiler:simplify-primitive-identifier) (list 'core name)))
  (for ([ids (in-list (list lexical foreign-ids (map (lambda (name) (datum->syntax #f name)) names)))])
    (for ([id (in-list ids)])
      (check-false (primitive-result-predicate-binding-key id compiler:simplify-primitive-identifier)))
    (parameterize ([current-primitive-result-predicate-mode 'metadata])
      (for ([predicate (in-list predicates)] [id (in-list (cdr ids))])
        (check-false (compiler:primitive-result-predicate (car ids) predicate))
        (check-false (compiler:primitive-result-predicate 'make-vector id)))))
  (parameterize ([current-primitive-result-predicate-mode 'metadata])
    (for ([predicate (in-list predicates)] [id (in-list (cdr renamed))] [answer (in-list answers)])
      (check-equal? (compiler:primitive-result-predicate (variable (car renamed)) (variable id)) answer)
      (check-false (compiler:primitive-result-predicate/legacy 'make-vector predicate))
      (for ([name (in-list (list 'make-vector predicate))])
        (parameterize ([current-provider-owned-primitive-aliases (seteq name)])
          (check-false (compiler:primitive-result-predicate 'make-vector predicate)))
        (dynamic-wind
          void
          (lambda ()
            (parameterize ([current-ffi-foreigns (list (foreign name "probe" "foreign" '(value) '(value)))])
              (compiler:reset-ffi-primitives)
              (check-false (compiler:primitive-result-predicate 'make-vector predicate))))
          compiler:reset-ffi-primitives))
      (check-equal? (compiler:primitive-result-predicate 'make-vector predicate) answer))))

(test-case "other constructors, wrong predicate arities and shadows retain existing behavior"
  (define contexts
    '((lambda (n) (predicate))
      (lambda (n) (predicate (make-vector n) (make-vector n)))
      (lambda (make-vector n) (predicate (make-vector n)))
      (lambda (predicate n) (predicate (make-vector n)))
      (lambda (n) (predicate (renamed-make-vector n)))
      (lambda (n) (predicate (vector n)))
      (lambda (n) (predicate (vector-immutable n)))
      (lambda (n) (predicate (box n)))
      (lambda (n) (predicate (values (make-vector n) (make-vector n))))))
  ;; substitute : datum? symbol? -> datum?
  ;;   Insert a predicate into source templates without generated binding names.
  (define (substitute datum predicate)
    (cond [(eq? datum 'predicate) predicate]
          [(pair? datum) (cons (substitute (car datum) predicate) (substitute (cdr datum) predicate))]
          [else datum]))
  (for* ([predicate (in-list predicates)] [context (in-list contexts)] [again? '(#f #t)])
    (define source (datum->syntax #'here (substitute context predicate)))
    (define previous (simplified source 'legacy again?))
    (for ([mode '(compare metadata)])
      (check-equal? (simplified source mode again?) previous))))
