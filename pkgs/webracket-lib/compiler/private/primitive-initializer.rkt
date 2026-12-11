#lang racket/base

;; See docs/primitive-semantics.md. The lowerer still proves operand safety.
(require racket/match "primitive-semantics.rkt")

(provide primitive-profile-pure-call? primitive-initializer-call-kind)

;; primitive-profile-pure-call? : symbol? exact-nonnegative-integer? -> boolean?
;;   Describe effects and allocation on a valid positional call for profiling.
(define (primitive-profile-pure-call? name argc)
  (define signature (primitive-core-positional-signature name argc))
  (and signature
       (let ([behavior (primitive-signature-behavior signature)])
         (and (eq? (primitive-behavior-effects behavior) 'none)
              (eq? (primitive-behavior-allocation behavior) 'none)))))

;; primitive-initializer-call-kind : symbol? exact-nonnegative-integer? (or/c #f exact-nonnegative-integer?) -> (or/c 'pure 'allocates #f)
;;   Classify a core positional call whose operands are safe and single-valued.
(define (primitive-initializer-call-kind name argc expected-results)
  (define signature (primitive-core-positional-signature name argc))
  (and signature
       (let ([results (primitive-signature-result-arity signature argc)]
             [behavior (primitive-signature-behavior signature)]
             [rest (primitive-signature-rest signature)]
             [last (primitive-signature-last signature)])
         (and (exact-nonnegative-integer? results)
              (or (not expected-results) (= results expected-results))
              (null? (primitive-signature-requirements signature))
              ;; Typed and dependent checks need proofs the lowerer does not have.
              (andmap (lambda (arg) (eq? (primitive-argument-type arg) 'any))
                      (primitive-signature-arguments signature))
              (or (not rest) (eq? (primitive-argument-type rest) 'any))
              (or (not last) (eq? (primitive-argument-type last) 'any))
              (eq? (primitive-behavior-effects behavior) 'none)
              (match (primitive-behavior-allocation behavior)
                ['none (and (not rest) (not last)
                            (eq? (primitive-behavior-raises behavior) 'checks-only)
                            (eq? (primitive-behavior-termination behavior) 'guaranteed)
                            'pure)]
                [(list 'fresh _) 'allocates]
                [_ #f])))))
