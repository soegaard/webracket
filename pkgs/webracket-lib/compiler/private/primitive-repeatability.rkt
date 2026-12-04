#lang racket/base

;; See docs/primitive-semantics.md. Only core not's existing comparison
;; repeatability is adopted. This is a normal-result fact for repeatable operands,
;; not permission to discard evaluation, move calls, or omit argument checks.
(require "primitive-semantics.rkt")

(provide make-primitive-repeatability-table primitive-repeatability-ref
         primitive-repeatability-binding-key current-primitive-repeatability-mode)

;; make-primitive-repeatability-table : hash? -> immutable-hash?
;;   Recognize only the reviewed not declaration, declining unsupported facts.
(define (make-primitive-repeatability-table table)
  (define key   '(core not))
  (define entry (primitive-semantics-ref table key))
  (unless entry (error 'primitive-repeatability "missing approved declaration: ~s" key))
  (define signatures (primitive-semantics-signatures entry))
  (define signature  (and (= (length signatures) 1) (car signatures)))
  (define behavior   (and signature (primitive-signature-behavior signature)))
  (hash key
        (and (equal? (primitive-semantics-binding entry) key)
             ;; No generic purity-to-repeatability inference: the audited not
             ;; lowering only compares its argument with the false immediate.
             (eq? (primitive-semantics-lowering entry) 'not)
             signature
             (equal? (map primitive-argument-type (primitive-signature-arguments signature)) '(any))
             (not (primitive-signature-rest signature))
             (not (primitive-signature-last signature))
             (null? (primitive-signature-keywords signature))
             (null? (primitive-signature-requirements signature))
             (equal? (primitive-signature-results signature) '(values boolean))
             (eq? (primitive-behavior-effects behavior) 'none)
             (eq? (primitive-behavior-allocation behavior) 'none)
             (eq? (primitive-behavior-raises behavior) 'checks-only)
             (eq? (primitive-behavior-termination behavior) 'guaranteed))))

(define pilot-repeatability (make-primitive-repeatability-table primitive-semantics-table))

;; current-primitive-repeatability-mode : (parameter/c (or/c 'legacy 'compare 'metadata))
;;   Select independent comparison or the metadata path without adding a CLI flag.
(define current-primitive-repeatability-mode
  (make-parameter 'metadata
    (lambda (mode)
      (unless (memq mode '(legacy compare metadata))
        (raise-argument-error 'current-primitive-repeatability-mode "(or/c 'legacy 'compare 'metadata)" mode))
      mode)))

;; primitive-repeatability-ref : any/c (-> boolean?) [#:proofs hash?] -> boolean?
;;   Require exact old/new agreement, with fallback only for unadopted bindings.
;; Optional proofs defaults to the live projection and supports negative controls.
(define (primitive-repeatability-ref key legacy #:proofs [proofs pilot-repeatability])
  (define adopted? (hash-has-key? proofs key))
  (define proposed (hash-ref proofs key #f))
  (case (current-primitive-repeatability-mode)
    [(legacy) (legacy)]
    [(compare)
     (define previous (legacy))
     (when (and adopted? (not (equal? previous proposed)))
       (error 'primitive-repeatability "repeatability disagreement for ~s: legacy ~s, metadata ~s"
              key previous proposed))
     previous]
    [(metadata) (if adopted? proposed (legacy))]))

;; primitive-repeatability-binding-key : any/c (symbol? -> (or/c identifier? #f)) -> (or/c list? #f)
;;   Recognize the approved core binding by identity, including renamed imports.
(define (primitive-repeatability-binding-key id canonical-identifier)
  (and (identifier? id)
       (pair? (identifier-binding id))
       (let ([canonical (canonical-identifier 'not)])
         (and canonical (free-identifier=? id canonical) '(core not)))))
