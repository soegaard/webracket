#lang racket/base

;; The first production consumer of primitive-semantics.rkt. This boundary
;; exposes argument counts only; no result, effect, fold, or lowering facts.
(require (only-in "primitive-inventory.rkt"
                  core-primitive-registration-names core-direct-only-primitive?)
         (only-in "primitive-semantics.rkt"
                  primitive-semantics-table primitive-semantics-ref primitive-semantics-arity))

(provide primitive-arity-pilot-names
         make-primitive-arity-table core-primitive-arity primitive-arity-ref primitive-arity-binding-key
         current-primitive-arity-mode)

(define primitive-arity-pilot-names core-primitive-registration-names)

;; make-primitive-arity-table : hash? -> immutable-hash?
;;   Project only the approved core arities from an ownership-keyed table.
(define (make-primitive-arity-table table)
  (for/hash ([name (in-list primitive-arity-pilot-names)])
    (define key (list 'core name))
    (define entry (primitive-semantics-ref table key))
    (unless entry (error 'primitive-arity "missing approved declaration: ~s" key))
    (values key (primitive-semantics-arity entry))))

(define pilot-arities (make-primitive-arity-table primitive-semantics-table))

;; core-primitive-arity : symbol? -> (or/c procedure-arity? #f)
;;   Return the positional arity of a registered core primitive.
(define (core-primitive-arity name)
  (hash-ref pilot-arities (list 'core name) #f))

;; Only these target-verified arities fill an intentional gap in the old path.
(define direct-only-arities
  (for/hash ([name (in-list core-primitive-registration-names)]
             #:when (core-direct-only-primitive? name))
    (define key (list 'core name))
    (values key (hash-ref pilot-arities key))))

;; current-primitive-arity-mode : (parameter/c (or/c 'legacy 'compare 'metadata))
;;   Select the migration path for verification; this is not a user-facing flag.
(define current-primitive-arity-mode
  (make-parameter 'metadata
    (lambda (mode)
      (unless (memq mode '(legacy compare metadata))
        (raise-argument-error 'current-primitive-arity-mode "(or/c 'legacy 'compare 'metadata)" mode))
      mode)))

;; primitive-arity-ref : any/c (-> any/c) [#:arities hash?] -> any/c
;;   Use approved arities only for verified core keys, retaining the old fallback.
;; The caller owns the provenance of an internal (core name) key. Source syntax
;; must go through primitive-arity-binding-key; a printed name is not evidence.
;; The optional arity projection defaults to the live pilot and supports tests.
(define (primitive-arity-ref key legacy #:arities [arities pilot-arities])
  (define declared (hash-ref arities key #f))
  (case (current-primitive-arity-mode)
    [(legacy) (legacy)]
    [(compare)
     (define previous (legacy))
     (when (and declared
                (not (equal? declared (or previous (hash-ref direct-only-arities key #f)))))
       (error 'primitive-arity "arity disagreement for ~s: legacy ~s, metadata ~s" key previous declared))
     previous]
    [(metadata) (or declared (legacy))]))

;; primitive-arity-binding-key : any/c (symbol? -> (or/c identifier? #f)) -> (or/c list? #f)
;;   Resolve actual binding identity, including renamed imports, for this pilot.
(define (primitive-arity-binding-key id canonical-identifier)
  (and (identifier? id)
       (pair? (identifier-binding id))
       (for/or ([name (in-list primitive-arity-pilot-names)])
         (define canonical (canonical-identifier name))
         (and canonical (free-identifier=? id canonical) (list 'core name)))))
