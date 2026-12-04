#lang racket/base

;; See docs/primitive-semantics.md. Only core values' unary forwarding rule is
;; adopted. Its reviewed direct lowering does not package results. Callers must
;; still preserve the operand's evaluation and single-value context.
(require "primitive-semantics.rkt")

(provide make-primitive-values-identity-table primitive-values-identity-ref
         primitive-values-identity-binding-key current-primitive-values-identity-mode)

;; make-primitive-values-identity-table : hash? -> immutable-hash?
;;   Recognize only the reviewed values declaration, declining unsupported facts.
(define (make-primitive-values-identity-table table)
  (define key   '(core values))
  (define entry (primitive-semantics-ref table key))
  (unless entry (error 'primitive-values-identity "missing approved declaration: ~s" key))
  (define signatures (primitive-semantics-signatures entry))
  (define signature  (and (= (length signatures) 1) (car signatures)))
  (define rest       (and signature (primitive-signature-rest signature)))
  (define behavior   (and signature (primitive-signature-behavior signature)))
  (hash key
        (and (equal? (primitive-semantics-binding entry) key)
             (eq? (primitive-semantics-lowering entry) 'values)
             signature rest
             (null? (primitive-signature-arguments signature))
             (eq? (primitive-argument-type rest) 'any)
             (not (primitive-signature-last signature))
             (null? (primitive-signature-keywords signature))
             (null? (primitive-signature-requirements signature))
             (equal? (primitive-signature-results signature)
                     (list 'same-values (primitive-argument-name rest)))
             (eq? (primitive-behavior-effects behavior) 'none)
             (eq? (primitive-behavior-termination behavior) 'guaranteed)
             ;; These are the reviewed whole-primitive summaries, not proofs
             ;; of deletion safety. Only the unary direct lowering is adopted;
             ;; first-class calls and zero/multiple-result packaging stay out.
             (eq? (primitive-behavior-allocation behavior) 'may)
             (eq? (primitive-behavior-raises behavior) 'unknown))))

(define pilot-identities (make-primitive-values-identity-table primitive-semantics-table))

;; current-primitive-values-identity-mode : (parameter/c (or/c 'legacy 'compare 'metadata))
;;   Select independent comparison or the reviewed metadata path without a CLI flag.
(define current-primitive-values-identity-mode
  (make-parameter 'metadata
    (lambda (mode)
      (unless (memq mode '(legacy compare metadata))
        (raise-argument-error 'current-primitive-values-identity-mode "(or/c 'legacy 'compare 'metadata)" mode))
      mode)))

;; primitive-values-identity-ref : any/c exact-nonnegative-integer? (-> boolean?) [#:identities hash?] -> boolean?
;;   Require exact old/new agreement and never use a stronger fallback for values.
;; Optional identities defaults to the live projection and supports negative controls.
(define (primitive-values-identity-ref key argc legacy #:identities [identities pilot-identities])
  (define adopted? (hash-has-key? identities key))
  (define proposed (and (hash-ref identities key #f) (= argc 1)))
  (case (current-primitive-values-identity-mode)
    [(legacy) (legacy)]
    [(compare)
     (define previous (legacy))
     (when (and adopted? (not (equal? previous proposed)))
       (error 'primitive-values-identity "identity disagreement for ~s at arity ~s: legacy ~s, metadata ~s"
              key argc previous proposed))
     previous]
    [(metadata) (if adopted? proposed (legacy))]))

;; primitive-values-identity-binding-key : any/c (symbol? -> (or/c identifier? #f)) -> (or/c list? #f)
;;   Recognize core values by binding identity, including renamed source imports.
(define (primitive-values-identity-binding-key id canonical-identifier)
  (and (identifier? id)
       (pair? (identifier-binding id))
       (let ([canonical (canonical-identifier 'values)])
         (and canonical (free-identifier=? id canonical) '(core values)))))
