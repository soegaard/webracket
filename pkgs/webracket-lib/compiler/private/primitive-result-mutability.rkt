#lang racket/base

;; See docs/primitive-semantics.md. Only core make-vector's normal-result
;; mutability is adopted. The consumer must retain the complete constructor
;; call: this fact does not prove valid arguments, safe allocation or termination.
(require "primitive-semantics.rkt")

(provide make-primitive-result-mutability-table primitive-result-mutability-ref
         primitive-result-mutability-binding-key current-primitive-result-mutability-mode)

;; make-primitive-result-mutability-table : hash? -> immutable-hash?
;;   Project the reviewed mutable result, keeping unknown distinct from false.
(define (make-primitive-result-mutability-table table)
  (define key   '(core make-vector))
  (define entry (primitive-semantics-ref table key))
  (unless entry (error 'primitive-result-mutability "missing approved declaration: ~s" key))
  (define signatures (primitive-semantics-signatures entry))
  (define layouts
    (map (lambda (signature) (map primitive-argument-type (primitive-signature-arguments signature))) signatures))
  (hash key
        (and (equal? (primitive-semantics-binding entry) key)
             (eq? (primitive-semantics-lowering entry) 'make-vector)
             (= (length signatures) 2)
             (member '(exact-nonnegative-integer) layouts)
             (member '(exact-nonnegative-integer any) layouts)
             (for/and ([signature (in-list signatures)])
               (and (not (primitive-signature-rest signature))
                    (not (primitive-signature-last signature))
                    (null? (primitive-signature-keywords signature))
                    (equal? (primitive-signature-results signature) '(values mutable-vector))))
             ;; Argument requirements and effects remain the retained call's
             ;; responsibility. Allocation metadata is not a result-type proof.
             'mutable)))

(define pilot-mutabilities (make-primitive-result-mutability-table primitive-semantics-table))

;; current-primitive-result-mutability-mode : (parameter/c (or/c 'legacy 'compare 'metadata))
;;   Select independent comparison or the metadata path without adding a CLI flag.
(define current-primitive-result-mutability-mode
  (make-parameter 'metadata
    (lambda (mode)
      (unless (memq mode '(legacy compare metadata))
        (raise-argument-error 'current-primitive-result-mutability-mode "(or/c 'legacy 'compare 'metadata)" mode))
      mode)))

;; primitive-result-mutability-ref : any/c (-> (or/c 'mutable #f)) [#:proofs hash?] -> (or/c 'mutable #f)
;;   Require exact old/new agreement, with fallback only for unadopted bindings.
;; Optional proofs defaults to the live projection and supports negative controls.
(define (primitive-result-mutability-ref key legacy #:proofs [proofs pilot-mutabilities])
  (define adopted? (hash-has-key? proofs key))
  (define proposed (hash-ref proofs key #f))
  (case (current-primitive-result-mutability-mode)
    [(legacy) (legacy)]
    [(compare)
     (define previous (legacy))
     (when (and adopted? (not (equal? previous proposed)))
       (error 'primitive-result-mutability "mutability disagreement for ~s: legacy ~s, metadata ~s"
              key previous proposed))
     previous]
    [(metadata) (if adopted? proposed (legacy))]))

;; primitive-result-mutability-binding-key : any/c (symbol? -> (or/c identifier? #f)) -> (or/c list? #f)
;;   Recognize core make-vector by binding identity, including renamed imports.
(define (primitive-result-mutability-binding-key id canonical-identifier)
  (and (identifier? id)
       (pair? (identifier-binding id))
       (let ([canonical (canonical-identifier 'make-vector)])
         (and canonical (free-identifier=? id canonical) '(core make-vector)))))
