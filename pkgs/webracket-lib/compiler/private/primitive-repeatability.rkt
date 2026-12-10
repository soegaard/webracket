#lang racket/base

;; See docs/primitive-semantics.md. Only reviewed core lowerings supply
;; comparison repeatability, a normal-result fact for repeatable operands,
;; not permission to discard evaluation, move calls, or omit argument checks.
(require racket/match "primitive-semantics.rkt")

(provide make-primitive-repeatability-table primitive-repeatability-ref
         primitive-repeatability-binding-key current-primitive-repeatability-mode)

;; These lowerings were absent from the legacy comparison whitelist.
(define primitive-repeatability-refinement-names
  (append '(fixnum? null? void? eof-object? pair? bytes? keyword? vector? box?
            number? real? rational? integer? exact-integer?)
          primitive-positional-predicate-pilot-names))

(define predicate-pilot-names
  (append '(not boolean? char? string? symbol?) primitive-repeatability-refinement-names))

(define character-case-names '(char-upcase char-downcase char-foldcase char-titlecase))

(define typed-comparison-pilot-names
  (append character-case-names
          '(integer->char char->integer string-ref string string-copy string-append
             string-append-immutable string->immutable-string string->symbol)))

(define primitive-repeatability-pilot-names (append predicate-pilot-names typed-comparison-pilot-names))

;; typed-comparison-repeatability? : symbol? primitive-semantics? primitive-signature? -> boolean?
;;   Require explicit approval and the result and effect shape of the reviewed comparison.
(define (typed-comparison-repeatability? name entry signature)
  (define effects (primitive-behavior-effects (primitive-signature-behavior signature)))
  (and (memq 'comparison-repeatability (primitive-semantics-rewrites entry))
       (or (eq? effects 'none)
           (and (list? effects)
                (for/and ([effect (in-list effects)])
                  (match effect
                    ['(read heap) #t]
                    ['(read external) (memq name character-case-names)]
                    [(list (or 'read 'write) 'runtime-state) (eq? name 'string->symbol)]
                    [_ #f]))))
       (match (primitive-signature-results signature)
         [(list 'values (or 'char 'fixnum 'string 'mutable-string 'immutable-string 'symbol)) #t]
         [_ #f])))

;; make-primitive-repeatability-table : hash? -> immutable-hash?
;;   Recognize only the reviewed declarations, declining unsupported facts.
(define (make-primitive-repeatability-table table)
  (for/hash ([name (in-list primitive-repeatability-pilot-names)])
    (define key   (list 'core name))
    (define entry (primitive-semantics-ref table key))
    (unless entry (error 'primitive-repeatability "missing approved declaration: ~s" key))
    (define signatures (primitive-semantics-signatures entry))
    (define signature  (and (= (length signatures) 1) (car signatures)))
    (define behavior   (and signature (primitive-signature-behavior signature)))
    (values key
            (and (equal? (primitive-semantics-binding entry) key)
                 (eq? (primitive-semantics-lowering entry) name)
                 signature
                 (not (primitive-signature-last signature))
                 (null? (primitive-signature-keywords signature))
                 (cond
                   [(memq name typed-comparison-pilot-names)
                    (typed-comparison-repeatability? name entry signature)]
                   [else
                    ;; The predicates inspect immediates, tags, or immutable numeric data.
                    (and (equal? (map primitive-argument-type (primitive-signature-arguments signature)) '(any))
                         (not (primitive-signature-rest signature))
                         (null? (primitive-signature-requirements signature))
                         (equal? (primitive-signature-results signature) '(values boolean))
                         (eq? (primitive-behavior-effects behavior) 'none)
                         (eq? (primitive-behavior-allocation behavior) 'none)
                         (eq? (primitive-behavior-raises behavior) 'checks-only)
                         (eq? (primitive-behavior-termination behavior) 'guaranteed))])))))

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
;;   Allow only reviewed false-to-true refinements for adopted bindings.
;; Optional proofs defaults to the live projection and supports negative controls.
(define (primitive-repeatability-ref key legacy #:proofs [proofs pilot-repeatability])
  (define adopted? (hash-has-key? proofs key))
  (define proposed (hash-ref proofs key #f))
  (case (current-primitive-repeatability-mode)
    [(legacy) (legacy)]
    [(compare)
     (define previous (legacy))
     (define reviewed-refinement?
       (and (eq? previous #f) (eq? proposed #t)
            (for/or ([name (in-list primitive-repeatability-refinement-names)])
              (equal? key (list 'core name)))))
     (when (and adopted? (not (equal? previous proposed)) (not reviewed-refinement?))
       (error 'primitive-repeatability "repeatability disagreement for ~s: legacy ~s, metadata ~s"
              key previous proposed))
     previous]
    [(metadata) (if adopted? proposed (legacy))]))

;; primitive-repeatability-binding-key : any/c (symbol? -> (or/c identifier? #f)) -> (or/c list? #f)
;;   Recognize the approved core bindings by identity, including renamed imports.
(define (primitive-repeatability-binding-key id canonical-identifier)
  (and (identifier? id)
       (pair? (identifier-binding id))
       (for/or ([name (in-list primitive-repeatability-pilot-names)])
         (define canonical (canonical-identifier name))
         (and canonical (free-identifier=? id canonical) (list 'core name)))))
