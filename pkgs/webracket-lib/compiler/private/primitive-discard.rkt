#lang racket/base

;; See docs/primitive-semantics.md. Only the existing unused-call permission for
;; core not is adopted. Callers still prove safe, single-valued operand evaluation.
(require "primitive-semantics.rkt")

(provide make-primitive-discard-table primitive-discard-ref primitive-discard-binding-key
         current-primitive-discard-mode)

;; make-primitive-discard-table : hash? -> immutable-hash?
;;   Project a reviewed call arity or #f when any required safety fact is absent.
(define (make-primitive-discard-table table)
  (define key   '(core not))
  (define entry (primitive-semantics-ref table key))
  (unless entry (error 'primitive-discard "missing approved declaration: ~s" key))
  (define signatures (primitive-semantics-signatures entry))
  (hash key
        (and (pair? signatures)
             (for/and ([signature (in-list signatures)])
               (define behavior (primitive-signature-behavior signature))
               (and (equal? (primitive-signature-arity signature) 1)
                    (equal? (map primitive-argument-type (primitive-signature-arguments signature)) '(any))
                    (not (primitive-signature-rest signature))
                    (not (primitive-signature-last signature))
                    (null? (primitive-signature-keywords signature))
                    (null? (primitive-signature-requirements signature))
                    ;; Recursive-binding pruning also relies on one normal result.
                    (equal? (primitive-signature-result-arity signature 1) 1)
                    (eq? (primitive-behavior-effects behavior) 'none)
                    (eq? (primitive-behavior-allocation behavior) 'none)
                    (eq? (primitive-behavior-raises behavior) 'checks-only)
                    (eq? (primitive-behavior-termination behavior) 'guaranteed)))
             1)))

(define pilot-discard-arities (make-primitive-discard-table primitive-semantics-table))

;; current-primitive-discard-mode : (parameter/c (or/c 'legacy 'compare 'metadata))
;;   Select metadata deletion permission or an independent comparison/fallback path.
(define current-primitive-discard-mode
  (make-parameter 'metadata
    (lambda (mode)
      (unless (memq mode '(legacy compare metadata))
        (raise-argument-error 'current-primitive-discard-mode "(or/c 'legacy 'compare 'metadata)" mode))
      mode)))

;; primitive-discard-ref : any/c exact-nonnegative-integer? (-> boolean?) [#:arities hash?] -> boolean?
;;   Require exact agreement for adopted decisions, falling back only for other keys.
;; Optional arities defaults to the live projection and supports negative controls.
(define (primitive-discard-ref key argc legacy #:arities [arities pilot-discard-arities])
  (define adopted? (hash-has-key? arities key))
  (define arity    (hash-ref arities key #f))
  (define proposed (and arity (equal? argc arity)))
  (case (current-primitive-discard-mode)
    [(legacy) (legacy)]
    [(compare)
     (define previous (legacy))
     (when (and adopted? (not (equal? previous proposed)))
       (error 'primitive-discard "permission disagreement for ~s at arity ~s: legacy ~s, metadata ~s"
              key argc previous proposed))
     previous]
    [(metadata) (if adopted? proposed (legacy))]))

;; primitive-discard-binding-key : any/c (symbol? -> (or/c identifier? #f)) -> (or/c list? #f)
;;   Identify core not by binding identity, including renamed source imports.
(define (primitive-discard-binding-key id canonical-identifier)
  (and (identifier? id)
       (pair? (identifier-binding id))
       (let ([canonical (canonical-identifier 'not)])
         (and canonical (free-identifier=? id canonical) '(core not)))))
