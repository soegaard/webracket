#lang racket/base

;; See docs/primitive-semantics.md. Only core make-vector's, box's,
;; box-immutable's and vector's normal-result mutability is adopted. The consumers
;; keep their reviewed policies: make-vector retains the complete call; the
;; other constructors retain each operand's single-value context in order.
;; These facts do not grant allocation or argument-check elimination.
(require "primitive-semantics.rkt")

(provide make-primitive-result-mutability-table primitive-result-mutability-ref
         primitive-result-mutability-binding-key current-primitive-result-mutability-mode)

;; make-primitive-result-mutability-table : hash? -> immutable-hash?
;;   Project four reviewed result types, declining unsupported declarations.
(define (make-primitive-result-mutability-table table)
  (for/hash ([name '(make-vector box box-immutable vector)]
             [expected-layouts '(((exact-nonnegative-integer) (exact-nonnegative-integer any)) ((any)) ((any)) (()))]
             [rest-type '(#f #f #f any)]
             [result-type '(mutable-vector mutable-box immutable-box mutable-vector)]
             [mutability '(mutable mutable immutable mutable)])
    (define key   (list 'core name))
    (define entry (primitive-semantics-ref table key))
    (unless entry (error 'primitive-result-mutability "missing approved declaration: ~s" key))
    (define signatures (primitive-semantics-signatures entry))
    (define layouts
      (map (lambda (signature) (map primitive-argument-type (primitive-signature-arguments signature))) signatures))
    (values key
            (and (equal? (primitive-semantics-binding entry) key)
                 (eq? (primitive-semantics-lowering entry) name)
                 (= (length signatures) (length expected-layouts))
                 (for/and ([layout (in-list expected-layouts)]) (member layout layouts))
                 (for/and ([signature (in-list signatures)])
                   (define rest (primitive-signature-rest signature))
                   (and (if rest-type
                            (and rest (eq? (primitive-argument-type rest) rest-type))
                            (not rest))
                        (not (primitive-signature-last signature))
                        (null? (primitive-signature-keywords signature))
                        (equal? (primitive-signature-results signature) (list 'values result-type))))
                 ;; Allocation metadata is not a result-type proof.
                 mutability))))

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
       (for/or ([name '(make-vector box box-immutable vector)])
         (define canonical (canonical-identifier name))
         (and canonical (free-identifier=? id canonical) (list 'core name)))))
