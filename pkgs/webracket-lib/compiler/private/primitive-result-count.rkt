#lang racket/base

;; See docs/primitive-semantics.md. SCC uses these normal result counts after
;; checking deletion permission and safe, single-valued operand evaluation.
(require "primitive-semantics.rkt"
         (only-in "primitive-discard.rkt" primitive-discard-pilot-names))

(provide make-primitive-result-count-table primitive-result-count-ref
         primitive-result-count-binding-key current-primitive-result-count-mode)

(define primitive-result-count-pilot-names (cons 'values primitive-discard-pilot-names))

;; make-primitive-result-count-table : hash? -> immutable-hash?
;;   Retain reviewed counting signatures for values and the unary discard pilot.
(define (make-primitive-result-count-table table)
  (for/hash ([name (in-list primitive-result-count-pilot-names)])
    (define key   (list 'core name))
    (define entry (primitive-semantics-ref table key))
    (unless entry (error 'primitive-result-count "missing approved declaration: ~s" key))
    (define signatures (primitive-semantics-signatures entry))
    (define signature  (and (= (length signatures) 1) (car signatures)))
    (values key
            (and (equal? (primitive-semantics-binding entry) key)
                 signature
                 (not (primitive-signature-last signature))
                 (null? (primitive-signature-keywords signature))
                 (null? (primitive-signature-requirements signature))
                 (let ([args (primitive-signature-arguments signature)]
                       [rest (primitive-signature-rest signature)])
                   (cond
                     [(eq? name 'values)
                      (and (null? args) rest (eq? (primitive-argument-type rest) 'any)
                           (equal? (primitive-signature-results signature)
                                   (list 'same-values (primitive-argument-name rest))))]
                     [else
                      (and (not rest) (equal? (map primitive-argument-type args) '(any))
                           (equal? (primitive-signature-result-arity signature 1) 1))]))
                 ;; Behavior fields are checked by the deletion consumer.
                 (struct-copy primitive-signature signature
                   [behavior (primitive-behavior 'unknown 'unknown 'unknown 'unknown 'never)])))))

(define pilot-count-signatures (make-primitive-result-count-table primitive-semantics-table))

;; current-primitive-result-count-mode : (parameter/c (or/c 'legacy 'compare 'metadata))
;;   Select independent comparison or metadata without adding a CLI option.
(define current-primitive-result-count-mode
  (make-parameter 'metadata
    (lambda (mode)
      (unless (memq mode '(legacy compare metadata))
        (raise-argument-error 'current-primitive-result-count-mode "(or/c 'legacy 'compare 'metadata)" mode))
      mode)))

;; primitive-result-count-ref : any/c exact-nonnegative-integer? (-> (or/c exact-nonnegative-integer? #f)) [#:signatures hash?] -> (or/c exact-nonnegative-integer? #f)
;;   Require exact old/new agreement, distinguishing zero from an unknown count.
;; Optional signatures defaults to the live projection and supports negative controls.
(define (primitive-result-count-ref key argc legacy #:signatures [signatures pilot-count-signatures])
  (define adopted? (hash-has-key? signatures key))
  (define signature (hash-ref signatures key #f))
  (define count (and signature (primitive-signature-result-arity signature argc)))
  (define proposed (and (exact-nonnegative-integer? count) count))
  (case (current-primitive-result-count-mode)
    [(legacy) (legacy)]
    [(compare)
     (define previous (legacy))
     (when (and adopted? (not (equal? previous proposed)))
       (error 'primitive-result-count "count disagreement for ~s at arity ~s: legacy ~s, metadata ~s"
              key argc previous proposed))
     previous]
    [(metadata) (if adopted? proposed (legacy))]))

;; primitive-result-count-binding-key : any/c (symbol? -> (or/c identifier? #f)) -> (or/c list? #f)
;;   Recognize approved core bindings by identity, including renamed source imports.
(define (primitive-result-count-binding-key id canonical-identifier)
  (and (identifier? id)
       (pair? (identifier-binding id))
       (for/or ([name (in-list primitive-result-count-pilot-names)])
         (define canonical (canonical-identifier name))
         (and canonical (free-identifier=? id canonical) (list 'core name)))))
