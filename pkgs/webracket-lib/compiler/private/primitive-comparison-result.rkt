#lang racket/base

;; See docs/primitive-semantics.md. These are normal-result proofs for the
;; existing typed comparisons. A proof does not authorize eliding a call.
(require racket/match "primitive-semantics.rkt")

(provide make-primitive-comparison-result-table primitive-comparison-result-ref
         current-primitive-comparison-result-mode)

;; Only the calls in the existing result checks participate in this consumer.
(define comparison-result-groups
  '([char   string-ref integer->char char-upcase char-downcase char-foldcase char-titlecase]
    [string string string-copy string-append string-append-immutable string->immutable-string]
    [symbol string->symbol]))

;; make-primitive-comparison-result-table : hash? -> immutable-hash?
;;   Require one normal result of the reviewed kind from every signature.
(define (make-primitive-comparison-result-table table)
  (for*/hash ([group (in-list comparison-result-groups)]
              [name (in-list (cdr group))])
    (define kind (car group))
    (define key (list 'core name))
    (define entry (primitive-semantics-ref table key))
    (unless entry (error 'primitive-comparison-result "missing approved declaration: ~s" key))
    (define signatures (primitive-semantics-signatures entry))
    (define types (if (eq? kind 'string) '(string mutable-string immutable-string) (list kind)))
    (values key
            (and (equal? (primitive-semantics-binding entry) key)
                 (eq? (primitive-semantics-lowering entry) name)
                 (pair? signatures)
                 (for/and ([signature (in-list signatures)])
                   (and (null? (primitive-signature-keywords signature))
                        (match (primitive-signature-results signature)
                          [(list 'values type) (memq type types)]
                          [_ #f])))
                 kind))))

(define pilot-results (make-primitive-comparison-result-table primitive-semantics-table))

;; current-primitive-comparison-result-mode : (parameter/c (or/c 'legacy 'compare 'metadata))
;;   Select independent comparison or metadata without adding a CLI flag.
(define current-primitive-comparison-result-mode
  (make-parameter 'metadata
    (lambda (mode)
      (unless (memq mode '(legacy compare metadata))
        (raise-argument-error 'current-primitive-comparison-result-mode "(or/c 'legacy 'compare 'metadata)" mode))
      mode)))

;; primitive-comparison-result-ref : any/c (-> (or/c symbol? #f)) [#:results hash?] -> (or/c symbol? #f)
;;   Require exact old/new agreement on the result kind of an approved binding.
;; Optional results defaults to the live projection and supports negative controls.
(define (primitive-comparison-result-ref key legacy #:results [results pilot-results])
  (define adopted? (hash-has-key? results key))
  (define proposed (hash-ref results key #f))
  (case (current-primitive-comparison-result-mode)
    [(legacy) (legacy)]
    [(compare)
     (define previous (legacy))
     (when (and adopted? (not (eq? previous proposed)))
       (error 'primitive-comparison-result "result kind disagreement for ~s: legacy ~s, metadata ~s"
              key previous proposed))
     previous]
    [(metadata) (if adopted? proposed (legacy))]))
