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
  ;; box : any/c -> any/c
  ;;   Supply unrelated constructor and predicate bindings with core spellings.
  (define (box x) x)
  (define mutable-box? box)
  (define immutable-box? box)
  (define foreign-ids (list #'box #'mutable-box? #'immutable-box?)))
(require (submod "." foreign-provider)
         (only-in racket/base [box renamed-box])
         (only-in racket/mutability [mutable-box? renamed-mutable-box?] [immutable-box? renamed-immutable-box?]))

(define predicates '(mutable-box? immutable-box?))
(define answers '((constant #t) (constant #f)))

;; original-answer : symbol? symbol? -> (or/c list? #f)
;;   Preserve the two existing branches' answers independently of metadata.
(define (original-answer constructor predicate)
  (and (eq? constructor 'box)
       (case predicate
         [(mutable-box?) '(constant #t)]
         [(immutable-box?) '(constant #f)]
         [else #f])))

;; source-for : symbol? datum? -> syntax?
;;   Construct a test expression with the real primitive bindings in scope.
(define (source-for predicate body)
  (datum->syntax #'here `(lambda (x produce) (,predicate ,body))))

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
;;   Collect applications from these small expressions, excluding lambda formals.
(define (calls name datum)
  (cond [(and (pair? datum) (memq (car datum) '(lambda λ))) (calls name (cddr datum))]
        [(pair? datum) (append (if (eq? (car datum) name) (list datum) '())
                              (calls name (car datum)) (calls name (cdr datum)))]
        [else '()]))

(test-case "both baselines elide the box but preserve operand evaluation and value counts"
  (for ([predicate (in-list predicates)] [answer (in-list answers)])
    (define source (source-for predicate '(box x)))
    (for ([again? '(#f #t)])
      (define simple  (simplified source 'legacy again?))
      (define unknown (simplified (source-for predicate '(box (produce))) 'legacy again?))
      (for ([ir (in-list (list simple unknown))])
        (check-equal? (calls predicate ir) '())
        (check-equal? (calls 'box ir) '())
        (check-not-false (member `(quote ,(cadr answer)) (calls 'quote ir))))
      (check-equal? (length (calls 'produce unknown)) 1)
      (check-not-false (member 'let-values (flatten unknown))))
    (printf "box kind baseline: ~s -> ~s\n" (syntax->datum source) (simplified source 'legacy))))

(test-case "both metadata paths preserve exact IR with debug settings and repeated passes"
  (define contexts-per-predicate 0)
  (for ([predicate (in-list predicates)])
    (define renamed (string->symbol (format "renamed-~a" predicate)))
    (define expressions
      `((,predicate (box x)) (,predicate (box (produce)))
        (,predicate (box #f)) (,predicate (box '()))
        (,predicate (box (values))) (,predicate (box (values 1 2)))
        (,predicate (box (car #f)))
        (,predicate (box (begin (display 'operand) x)))
        (let ([result (,predicate (box (produce)))]) result)
        (begin (,predicate (box (produce))) 42)
        (letrec ([x (,predicate (box x))]) x)
        (letrec ([x (,predicate (box later))] [later 7]) x)
        (,predicate (box)) (,predicate (box x x))
        (,predicate) (,predicate (box x) (box x))
        (let ([box produce]) (,predicate (box x)))
        (let ([,predicate produce]) (,predicate (box x)))
        (,renamed (renamed-box x))
        (,predicate (box-immutable x)) (,predicate (vector x))
        (,predicate '#&7) (,predicate 7)
        (box? (box x)) (immutable? (box x)) (unbox (box x))))
    (set! contexts-per-predicate (length expressions))
    (for* ([expression (in-list expressions)] [again? '(#f #t)] [debug? '(#f #t)])
      (define source (datum->syntax #'here `(lambda (x produce) ,expression)))
      (parameterize ([current-debug-allocations? debug?] [current-debug-procedures? debug?])
        (define previous (simplified source 'legacy again?))
        (for ([mode '(compare metadata)])
          (check-equal? (simplified source mode again?) previous (format "~s" expression))))))
  (printf "box kind comparison: ~a contexts, both debug settings and one/two passes\n" (* 2 contexts-per-predicate)))

(test-case "the reviewed box and vector pairs retain their answers"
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
             (lambda () (make-primitive-result-predicate-table (hash-remove primitive-semantics-table '(core box)))))
  (define entry (primitive-semantics-ref primitive-semantics-table '(core box)))
  (define changed
    (struct-copy primitive-semantics entry [predicate 'unknown] [rewrites '()] [notes '()]
      [signatures
       (for/list ([signature (in-list (primitive-semantics-signatures entry))])
         (struct-copy primitive-signature signature
           [arguments (list (primitive-argument 'renamed 'any))]
           [requirements '((future-check))]
           [behavior (primitive-behavior 'unknown 'unknown 'unknown 'unknown 'never)]))]))
  (check-equal? (make-primitive-result-predicate-table (hash-set primitive-semantics-table '(core box) changed)) projection)
  (check-equal? (make-primitive-result-predicate-table
                (hash-set primitive-semantics-table '(core future-box)
                          (struct-copy primitive-semantics entry [name 'future-box] [binding '(core future-box)]))) projection))

(test-case "generic box proves neither mutable nor immutable box"
  (define entry (primitive-semantics-ref primitive-semantics-table '(core box)))
  (define signature (car (primitive-semantics-signatures entry)))
  (for ([result '((values box) (values mutable-box))])
    (define changed (struct-copy primitive-semantics entry
                      [signatures (list (struct-copy primitive-signature signature [results result]))]))
    (define projection (make-primitive-result-predicate-table (hash-set primitive-semantics-table '(core box) changed)))
    (check-equal? (hash-ref projection '((core box) (core box?))) '(constant #t))
    (for ([predicate (in-list predicates)] [answer (in-list answers)])
      (check-equal? (hash-ref projection (list '(core box) (list 'core predicate)))
                    (and (equal? result '(values mutable-box)) answer)))))

(test-case "unsupported declarations decline both folds without legacy fallback"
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
  (for* ([changed (in-list entries)] [predicate (in-list predicates)])
    (define projection (make-primitive-result-predicate-table (hash-set primitive-semantics-table '(core box) changed)))
    (parameterize ([current-primitive-result-predicate-mode 'metadata])
      (check-false (primitive-result-predicate-ref '(core box) (list 'core predicate)
                    (lambda () (error 'legacy "unexpected fallback")) #:answers projection)))
    (parameterize ([current-primitive-result-predicate-mode 'compare])
      (check-exn #rx"predicate disagreement"
                 (lambda () (primitive-result-predicate-ref '(core box) (list 'core predicate)
                              (lambda () (original-answer 'box predicate)) #:answers projection))))))

(test-case "box comparison requires exact agreement, including the tagged false answer"
  (for ([predicate (in-list predicates)] [answer (in-list answers)])
    (define key (list '(core box) (list 'core predicate)))
    (check-equal? (compiler:primitive-result-predicate/legacy 'box predicate) (original-answer 'box predicate))
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-result-predicate-mode mode])
        (check-equal? (primitive-result-predicate-ref '(core box) (list 'core predicate)
                       (lambda () (original-answer 'box predicate))) answer)
        (check-equal? (compiler:primitive-result-predicate 'box predicate) answer)))
    (parameterize ([current-primitive-result-predicate-mode 'compare])
      (for ([wrong (list #f (list 'constant (not (cadr answer))))])
        (check-exn #rx"predicate disagreement"
                   (lambda () (primitive-result-predicate-ref '(core box) (list 'core predicate) (lambda () wrong))))
        (check-exn #rx"predicate disagreement"
                   (lambda () (primitive-result-predicate-ref '(core box) (list 'core predicate)
                                (lambda () (original-answer 'box predicate)) #:answers (hash key wrong)))))))
  (for* ([mode '(legacy compare metadata)] [constructor '(box box-immutable vector future)]
         [predicate '(box? mutable-box? immutable-box? immutable? future?)])
    (unless (and (memq constructor '(box box-immutable)) (memq predicate '(box? mutable-box? immutable-box?)))
      (parameterize ([current-primitive-result-predicate-mode mode])
        (define calls 0)
        (check-false (primitive-result-predicate-ref (list 'core constructor) (list 'core predicate)
                      (lambda () (set! calls (add1 calls)) #f)))
        (check-equal? calls 1)))))

(test-case "constructor and both predicates preserve core binding ownership"
  (define names '(box mutable-box? immutable-box?))
  (define renamed (list #'renamed-box #'renamed-mutable-box? #'renamed-immutable-box?))
  (define lexical (let ([box values] [mutable-box? values] [immutable-box? values])
                    (list (quote-syntax box #:local) (quote-syntax mutable-box? #:local)
                          (quote-syntax immutable-box? #:local))))
  (for ([name (in-list names)] [id (in-list renamed)])
    (check-equal? (primitive-result-predicate-binding-key id compiler:simplify-primitive-identifier) (list 'core name)))
  (parameterize ([current-primitive-result-predicate-mode 'metadata])
    (for ([ids (in-list (list lexical foreign-ids (map (lambda (name) (datum->syntax #f name)) names)))])
      (for ([id (in-list ids)])
        (check-false (primitive-result-predicate-binding-key id compiler:simplify-primitive-identifier)))
      (for ([predicate (in-list predicates)] [id (in-list (cdr ids))])
        (check-false (compiler:primitive-result-predicate (car ids) predicate))
        (check-false (compiler:primitive-result-predicate 'box id))))
    (for ([predicate (in-list predicates)] [id (in-list (cdr renamed))] [answer (in-list answers)])
      (check-equal? (compiler:primitive-result-predicate (variable (car renamed)) (variable id)) answer)
      (for ([name (in-list (list 'box predicate))])
        (parameterize ([current-provider-owned-primitive-aliases (seteq name)])
          (check-false (compiler:primitive-result-predicate 'box predicate)))
        (dynamic-wind
          void
          (lambda ()
            (parameterize ([current-ffi-foreigns (list (foreign name "probe" "foreign" '(value) '(value)))])
              (compiler:reset-ffi-primitives)
              (check-false (compiler:primitive-result-predicate 'box predicate))))
          compiler:reset-ffi-primitives))
      (check-equal? (compiler:primitive-result-predicate 'box predicate) answer))))
