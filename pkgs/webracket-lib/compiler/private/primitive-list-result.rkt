#lang racket/base

;; See docs/primitive-semantics.md. The simplifier supplies the verified
;; binding and retains the operand evaluation of each existing rewrite.
(require racket/match "primitive-semantics.rkt")

(provide make-primitive-list-result-table primitive-list-result-ref
         current-primitive-list-result-mode)

;; Each row lists the reviewed result for each arity and the admitted predicates.
(define reviewed-constructors
  `([cons ((2 pair)) (pair? null? empty? list?)]
    [list ((0 (literal ())) (,(arity-at-least 1) nonempty-list)) (pair? null? empty? list?)]
    [list* ((1 any) (,(arity-at-least 2) pair)) (pair? null? empty? list?)]))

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

;; reviewed-list-constructor : hash? list? symbol? list? -> (or/c primitive-semantics? #f)
;;   Require the reviewed core binding, lowering, and result cases.
(define (reviewed-list-constructor table key name expected)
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
              #:do [(match-define (list name expected predicates) row)
                    (define key (list 'core name))
                    (define entry (reviewed-list-constructor table key name expected))]
              [predicate (in-list predicates)])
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
