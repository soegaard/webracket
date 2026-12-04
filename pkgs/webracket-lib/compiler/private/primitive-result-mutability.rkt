#lang racket/base

;; See docs/primitive-semantics.md. Project only the normal-result mutability
;; of the reviewed core constructors. The consumers retain their own evaluation
;; policies, including complete calls where checks must be preserved.
(require "primitive-constructor-result.rkt"
         "primitive-semantics.rkt")

(provide make-primitive-result-mutability-table primitive-result-mutability-ref
         primitive-result-mutability-binding-key current-primitive-result-mutability-mode)

;; make-primitive-result-mutability-table : hash? -> immutable-hash?
;;   Project the reviewed result types, declining unsupported declarations.
(define (make-primitive-result-mutability-table table)
  (for/hash ([name (in-list reviewed-constructors)])
    (values (list 'core name)
            (case (reviewed-constructor-result-type table name 'primitive-result-mutability)
              [(mutable-vector mutable-box mutable-string mutable-bytes) 'mutable]
              [(immutable-vector immutable-box immutable-string immutable-bytes) 'immutable]
              [else #f]))))

(define pilot-mutabilities (make-primitive-result-mutability-table primitive-semantics-table))

;; current-primitive-result-mutability-mode : (parameter/c (or/c 'legacy 'compare 'metadata))
;;   Select independent comparison or the metadata path without adding a CLI flag.
(define current-primitive-result-mutability-mode
  (make-parameter 'metadata
    (lambda (mode)
      (unless (memq mode '(legacy compare metadata))
        (raise-argument-error 'current-primitive-result-mutability-mode "(or/c 'legacy 'compare 'metadata)" mode))
      mode)))

;; primitive-result-mutability-ref : any/c (-> (or/c 'mutable 'immutable #f)) [#:proofs hash?] -> (or/c 'mutable 'immutable #f)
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
;;   Recognize the reviewed core constructors by binding identity, including renames.
(define (primitive-result-mutability-binding-key id canonical-identifier)
  (and (identifier? id)
       (pair? (identifier-binding id))
       (for/or ([name (in-list reviewed-constructors)])
         (define canonical (canonical-identifier name))
         (and canonical (free-identifier=? id canonical) (list 'core name)))))
