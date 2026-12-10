#lang racket/base

;; See docs/primitive-semantics.md. Only reviewed unary unused-call permissions
;; are adopted. Callers still prove safe, single-valued operand evaluation.
(require "primitive-semantics.rkt")

(provide primitive-discard-pilot-names
         make-primitive-discard-table primitive-discard-ref primitive-discard-binding-key
         current-primitive-discard-mode)

;; New declarations never opt in to deletion automatically.
(define primitive-discard-pilot-names
  (append '(not fixnum? boolean? char? null? void? eof-object? pair? string? bytes? symbol? keyword? vector? box?
            number? real? rational? integer? exact-integer?)
          primitive-positional-predicate-pilot-names))

(define discard-refinement-keys
  (for/list ([name (in-list (cons 'fixnum? primitive-positional-predicate-pilot-names))])
    (list 'core name)))

;; make-primitive-discard-table : hash? -> immutable-hash?
;;   Project a reviewed call arity or #f when any required safety fact is absent.
(define (make-primitive-discard-table table)
  (for/hash ([name (in-list primitive-discard-pilot-names)])
    (define key   (list 'core name))
    (define entry (primitive-semantics-ref table key))
    (unless entry (error 'primitive-discard "missing approved declaration: ~s" key))
    (define signatures (primitive-semantics-signatures entry))
    (values key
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
                 1))))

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
;;   Allow the reviewed unary refinements and fall back for other keys.
;; Optional arities defaults to the live projection and supports negative controls.
(define (primitive-discard-ref key argc legacy #:arities [arities pilot-discard-arities])
  (define adopted? (hash-has-key? arities key))
  (define arity    (hash-ref arities key #f))
  (define proposed (and arity (equal? argc arity)))
  (case (current-primitive-discard-mode)
    [(legacy) (legacy)]
    [(compare)
     (define previous (legacy))
     ;; The old whitelist omitted these predicates. Comparison keeps its answer.
     (define reviewed-refinement?
       (and (member key discard-refinement-keys) (equal? argc 1)
            (eq? previous #f) (eq? proposed #t)))
     (when (and adopted? (not (equal? previous proposed)) (not reviewed-refinement?))
       (error 'primitive-discard "permission disagreement for ~s at arity ~s: legacy ~s, metadata ~s"
              key argc previous proposed))
     previous]
    [(metadata) (if adopted? proposed (legacy))]))

;; primitive-discard-binding-key : any/c (symbol? -> (or/c identifier? #f)) -> (or/c list? #f)
;;   Identify the approved core bindings by identity, including renamed imports.
(define (primitive-discard-binding-key id canonical-identifier)
  (and (identifier? id)
       (pair? (identifier-binding id))
       (for/or ([name (in-list primitive-discard-pilot-names)])
         (define canonical (canonical-identifier name))
         (and canonical (free-identifier=? id canonical) (list 'core name)))))
