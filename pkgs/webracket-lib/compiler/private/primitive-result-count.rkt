#lang racket/base

;; See docs/primitive-semantics.md. Only core values' normal result count is
;; projected. This grants no permission to discard or evaluate any expression.
(require "primitive-semantics.rkt")

(provide make-primitive-result-count-table primitive-result-count-ref
         primitive-result-count-binding-key current-primitive-result-count-mode)

;; make-primitive-result-count-table : hash? -> immutable-hash?
;;   Retain only the reviewed rest-argument/result relation, or #f when unsupported.
(define (make-primitive-result-count-table table)
  (define key   '(core values))
  (define entry (primitive-semantics-ref table key))
  (unless entry (error 'primitive-result-count "missing approved declaration: ~s" key))
  (define signatures (primitive-semantics-signatures entry))
  (define signature (and (= (length signatures) 1) (car signatures)))
  (define rest      (and signature (primitive-signature-rest signature)))
  (hash key
        (and signature rest
             (null? (primitive-signature-arguments signature))
             (eq? (primitive-argument-type rest) 'any)
             (not (primitive-signature-last signature))
             (null? (primitive-signature-keywords signature))
             (null? (primitive-signature-requirements signature))
             (equal? (primitive-signature-results signature)
                     (list 'same-values (primitive-argument-name rest)))
             ;; Behavior fields neither prove nor invalidate a normal result count.
             (struct-copy primitive-signature signature
               [behavior (primitive-behavior 'unknown 'unknown 'unknown 'unknown 'never)]))))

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
;;   Recognize core values by binding identity, including renamed source imports.
(define (primitive-result-count-binding-key id canonical-identifier)
  (and (identifier? id)
       (pair? (identifier-binding id))
       (let ([canonical (canonical-identifier 'values)])
         (and canonical (free-identifier=? id canonical) '(core values)))))
