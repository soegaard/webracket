#lang racket/base

;; See docs/primitive-semantics.md. The arithmetic simplifier uses these
;; normal-result proofs together with separate proofs about every operand.
(require "primitive-semantics.rkt")

(provide make-primitive-arithmetic-result-table primitive-arithmetic-result-ref
         current-primitive-arithmetic-result-mode)

;; Admit only the result facts queried by the existing arithmetic rewrites.
(define arithmetic-result-groups
  '([number + - * / add1 sub1 abs]
    [exact-integer bitwise-and bitwise-ior bitwise-xor]
    [exact-integer-preserving add1 sub1]))

;; make-primitive-arithmetic-result-table : hash? -> immutable-hash?
;;   Project the reviewed arithmetic result proofs for verified core bindings.
(define (make-primitive-arithmetic-result-table table)
  (for*/hash ([group (in-list arithmetic-result-groups)]
              [name (in-list (cdr group))])
    (define rule  (car group))
    (define kind  (if (eq? rule 'exact-integer-preserving) 'exact-integer rule))
    (define key   (list 'core name))
    (define entry (primitive-semantics-ref table key))
    (unless entry (error 'primitive-arithmetic-result "missing approved declaration: ~s" key))
    (define signatures (primitive-semantics-signatures entry))
    (define signature  (and (= (length signatures) 1) (car signatures)))
    (values (list key kind)
            (and (equal? (primitive-semantics-binding entry) key)
                 (eq? (primitive-semantics-lowering entry) name)
                 signature
                 (null? (primitive-signature-keywords signature))
                 (null? (primitive-signature-requirements signature))
                 (let ([result (primitive-signature-results signature)])
                   (case rule
                     [(number) (and (member result '((values number) (values real))) #t)]
                     [(exact-integer) (equal? result '(values exact-integer))]
                     [(exact-integer-preserving)
                      (and (eq? (primitive-signature-arity signature) 1)
                           (equal? (map primitive-argument-type (primitive-signature-arguments signature)) '(number))
                           (equal? result '(values number))
                           (memq 'exact-integer-preserving (primitive-semantics-rewrites entry))
                           #t)]))))))

(define pilot-results (make-primitive-arithmetic-result-table primitive-semantics-table))

;; current-primitive-arithmetic-result-mode : (parameter/c (or/c 'legacy 'compare 'metadata))
;;   Select independent comparison or metadata without adding a CLI flag.
(define current-primitive-arithmetic-result-mode
  (make-parameter 'metadata
    (lambda (mode)
      (unless (memq mode '(legacy compare metadata))
        (raise-argument-error 'current-primitive-arithmetic-result-mode "(or/c 'legacy 'compare 'metadata)" mode))
      mode)))

;; primitive-arithmetic-result-ref : any/c symbol? (-> boolean?) [#:proofs hash?] -> boolean?
;;   Read a result proof conditional on the caller's operand proof of the same kind.
;; The optional projection defaults to the live metadata and supports negative tests.
(define (primitive-arithmetic-result-ref key kind legacy #:proofs [proofs pilot-results])
  (define lookup-key (list key kind))
  (case (current-primitive-arithmetic-result-mode)
    [(legacy) (legacy)]
    [(compare)
     (define previous (legacy))
     (when (hash-has-key? proofs lookup-key)
       (define proposed (hash-ref proofs lookup-key))
       (unless (equal? previous proposed)
         (error 'primitive-arithmetic-result "result proof disagreement for ~s: legacy ~s, metadata ~s"
                lookup-key previous proposed)))
     previous]
    [(metadata) (hash-ref proofs lookup-key legacy)]))
