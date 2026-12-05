#lang racket/base

;; See docs/primitive-semantics.md. The simplifier supplies the verified
;; binding and retains the operand evaluation of each existing rewrite.
(require racket/list racket/match "primitive-semantics.rkt")

(provide reviewed-list-constructor make-primitive-list-result-table primitive-list-result-ref
         current-primitive-list-result-mode
         primitive-list-call-names make-primitive-list-call-table primitive-list-call-result-ref)

;; Each row lists the reviewed result for each arity.
(define reviewed-constructors
  `([cons ((2 pair))]
    [list ((0 (literal ())) (,(arity-at-least 1) nonempty-list))]
    [list* ((1 any) (,(arity-at-least 2) pair))]))

;; project-list-signature : primitive-signature? -> (or/c list? #f)
;;   Record the arity and single normal result of an unrestricted signature.
(define (project-list-signature signature)
  (match (primitive-signature-results signature)
    [(list 'values type)
     (define rest (primitive-signature-rest signature))
     (and (not (primitive-signature-last signature))
          (null? (primitive-signature-keywords signature))
          (null? (primitive-signature-requirements signature))
          (andmap (lambda (arg) (eq? (primitive-argument-type arg) 'any))
                  (primitive-signature-arguments signature))
          (or (not rest) (eq? (primitive-argument-type rest) 'any))
          (list (primitive-signature-arity signature) type))]
    [_ #f]))

;; reviewed-list-constructor : hash? symbol? -> (or/c primitive-semantics? #f)
;;   Require the reviewed core binding, lowering, and result cases.
(define (reviewed-list-constructor table name)
  (define expected (cadr (assq name reviewed-constructors)))
  (define key (list 'core name))
  (define entry (primitive-semantics-ref table key))
  (unless entry (error 'primitive-list-result "missing approved declaration: ~s" key))
  (define actual (map project-list-signature (primitive-semantics-signatures entry)))
  (and (equal? (primitive-semantics-binding entry) key)
       (eq? (primitive-semantics-lowering entry) name)
       (= (length actual) (length expected))
       (andmap (lambda (shape) (member shape actual)) expected)
       entry))

;; make-primitive-list-result-table : hash? -> immutable-hash?
;;   Project the reviewed list constructors for each approved predicate.
(define (make-primitive-list-result-table table)
  (for*/hash ([row (in-list reviewed-constructors)]
              #:do [(define name (car row))
                    (define key (list 'core name))
                    (define entry (reviewed-list-constructor table name))]
              [predicate '(pair? null? empty? list?)])
    (values (list key predicate) entry)))

(define pilot-results (make-primitive-list-result-table primitive-semantics-table))

;; list-result-answer : (or/c primitive-semantics? #f) symbol? exact-nonnegative-integer? (or/c list? #f) -> (or/c list? #f)
;;   Classify a reviewed normal result, using a tail proof for the conditional cases.
(define (list-result-answer entry predicate argc tail-answer)
  (define result
    (and entry
         (for/first ([signature (in-list (primitive-semantics-signatures entry))]
                     #:when (equal? (primitive-signature-result-arity signature argc) 1))
           (cadr (primitive-signature-results signature)))))
  (match result
    ['(literal ()) (list 'constant (not (eq? predicate 'pair?)))]
    ['nonempty-list (list 'constant (or (eq? predicate 'pair?) (eq? predicate 'list?)))]
    [(or 'pair 'any)
     (cond [(eq? predicate 'list?)
            (and (memq 'list-result-follows-tail (primitive-semantics-rewrites entry)) tail-answer)]
           [(eq? result 'pair) (list 'constant (eq? predicate 'pair?))]
           [else #f])]
    [_ #f]))

;; current-primitive-list-result-mode : (parameter/c (or/c 'legacy 'compare 'metadata))
;;   Select independent comparison or metadata without adding a CLI flag.
(define current-primitive-list-result-mode
  (make-parameter 'metadata
    (lambda (mode)
      (unless (memq mode '(legacy compare metadata))
        (raise-argument-error 'current-primitive-list-result-mode "(or/c 'legacy 'compare 'metadata)" mode))
      mode)))

;; primitive-list-result-ref : any/c symbol? exact-nonnegative-integer? (-> (or/c list? #f))
;;                             [#:tail-answer (or/c list? #f)] [#:results hash?] -> (or/c list? #f)
;;   Require exact old/new agreement and distinguish a false result from absence of a proof.
;; Optional tail-answer defaults to no proof. Results defaults to the live projection.
(define (primitive-list-result-ref constructor predicate argc legacy
                                   #:tail-answer [tail-answer #f] #:results [results pilot-results])
  (define key (list constructor predicate))
  (define adopted? (hash-has-key? results key))
  (case (current-primitive-list-result-mode)
    [(legacy) (legacy)]
    [(compare)
     (define previous (legacy))
     (when adopted?
       (define proposed (list-result-answer (hash-ref results key) predicate argc tail-answer))
       (unless (equal? previous proposed)
         (error 'primitive-list-result "predicate disagreement for ~s at arity ~a: legacy ~s, metadata ~s"
                key argc previous proposed)))
     previous]
    [(metadata)
     (if adopted? (list-result-answer (hash-ref results key) predicate argc tail-answer) (legacy))]))

;; Only these direct call shapes can use metadata to replace the call itself.
(define reviewed-list-calls
  '([list 0 empty-constructor-result]
    [append 0 empty-constructor-result]
    [append 1 unary-identity]
    [list* 1 unary-identity]
    [member 2 empty-list-search-result]
    [memq 2 empty-list-search-result]
    [memv 2 empty-list-search-result]
    [assoc 2 empty-list-search-result]
    [assq 2 empty-list-search-result]
    [assv 2 empty-list-search-result]
    [remove 2 empty-list-removal-result]
    [remq 2 empty-list-removal-result]
    [remv 2 empty-list-removal-result]))

(define primitive-list-call-names (remove-duplicates (map car reviewed-list-calls)))

;; list-call-recipe : primitive-semantics? exact-nonnegative-integer? symbol? -> (or/c list? symbol? #f)
;;   Project a reviewed fixed signature and its exact result or operand relation.
(define (list-call-recipe entry argc rule)
  (define signature
    (for/first ([signature (in-list (primitive-semantics-signatures entry))]
                #:when (equal? (primitive-signature-arity signature) argc))
      signature))
  (and signature
       (null? (primitive-signature-keywords signature))
       (null? (primitive-signature-requirements signature))
       (or (eq? rule 'empty-constructor-result)
           (memq rule (primitive-semantics-rewrites entry)))
       (match (list rule
                    (map primitive-argument-type (primitive-signature-arguments signature))
                    (primitive-signature-results signature))
         ['(empty-constructor-result () (values (literal ()))) '(constant ())]
         ['(unary-identity (any) (values any)) 'argument]
         [(list 'empty-list-search-result '(any list) '(values (or false pair)))
          '(constant-if-empty #f)]
         [(list 'empty-list-removal-result '(any list) '(values any))
          '(constant-if-empty ())]
         [_ #f])))

;; make-primitive-list-call-table : hash? -> immutable-hash?
;;   Project only the approved call shapes for verified core bindings.
(define (make-primitive-list-call-table table)
  (for/hash ([row (in-list reviewed-list-calls)])
    (match-define (list name argc rule) row)
    (define key (list 'core name))
    (define entry (primitive-semantics-ref table key))
    (unless entry (error 'primitive-list-result "missing approved declaration: ~s" key))
    (values (list key argc)
            (and (equal? (primitive-semantics-binding entry) key)
                 (eq? (primitive-semantics-lowering entry) name)
                 (list-call-recipe entry argc rule)))))

(define pilot-calls (make-primitive-list-call-table primitive-semantics-table))

;; primitive-list-call-result-ref : any/c exact-nonnegative-integer? boolean? (-> any/c)
;;                                  [#:calls hash?] -> any/c
;;   Select the proved result while leaving operand checks and evaluation to the caller.
;; Empty? refers to the second operand. Calls defaults to the live projection.
(define (primitive-list-call-result-ref key argc empty? legacy #:calls [calls pilot-calls])
  (define call-key (list key argc))
  (define adopted? (hash-has-key? calls call-key))
  (define proposed
    (match (hash-ref calls call-key #f)
      [(list 'constant-if-empty result) (and empty? (list 'constant result))]
      [result result]))
  (case (current-primitive-list-result-mode)
    [(legacy) (legacy)]
    [(compare)
     (define previous (legacy))
     (when (and adopted? (not (equal? previous proposed)))
       (error 'primitive-list-result "call disagreement for ~s at arity ~a: legacy ~s, metadata ~s"
              key argc previous proposed))
     previous]
    [(metadata) (if adopted? proposed (legacy))]))
