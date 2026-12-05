#lang racket/base

;; See docs/primitive-semantics.md. The simplifier owns operand evaluation
;; and only queries these rules for verified core bindings.
(require racket/match
         "primitive-constructor-result.rkt"
         "primitive-list-result.rkt"
         "primitive-semantics.rkt")

(provide make-primitive-accessor-table primitive-accessor-result-ref
         current-primitive-accessor-result-mode)

(define constructor-layouts
  '([box box-content-from-operand]
    [box-immutable box-content-from-operand]
    [cons pair-fields-from-operands]
    [list list-elements-from-operands]
    [list* list*-prefix-and-tail-from-operands]
    [vector vector-elements-from-operands]))

;; Only these constructor/accessor pairs may use the metadata path.
(define accessor-groups
  `([(box box-immutable) (unbox element 0)]
    [(vector) (vector-ref element index) (vector-length length) (vector-empty? empty)]
    [(cons list list*) (car element 0) (cdr tail 1)]
    [(list list*) (cadr element 1) (caddr element 2) (cadddr element 3)
                  (cddr tail 2) (cdddr tail 3) (list-ref element index)]
    [(list) ,@(for/list ([name '(first second third fourth fifth sixth seventh eighth ninth tenth)]
                         [i (in-naturals)])
                (list name 'element i))]
    [(cons list list*) (rest proper-tail 1)]))

;; reviewed-constructor-layout : hash? list? -> (or/c symbol? #f)
;;   Require the operand relation, verified layout, and unrestricted arguments.
(define (reviewed-constructor-layout table row)
  (match-define (list name layout) row)
  (define entry (primitive-semantics-ref table (list 'core name)))
  (define reviewed?
    (case name
      [(cons list list*) (reviewed-list-constructor table name)]
      [else (reviewed-constructor-result-type table name 'primitive-accessor-result)]))
  (and reviewed?
       (memq layout (primitive-semantics-rewrites entry))
       (for/and ([signature (in-list (primitive-semantics-signatures entry))])
         (null? (primitive-signature-requirements signature)))
       layout))

;; make-primitive-accessor-table : hash? -> immutable-hash?
;;   Project the reviewed constructor layouts into the adopted accessor rules.
(define (make-primitive-accessor-table table)
  (define layouts
    (for/hasheq ([row (in-list constructor-layouts)])
      (values (car row) (reviewed-constructor-layout table row))))
  (for*/hash ([group (in-list accessor-groups)]
              [constructor (in-list (car group))]
              [recipe (in-list (cdr group))])
    (define layout (hash-ref layouts constructor))
    (values (list (list 'core constructor) (list 'core (car recipe)))
            (and layout (cons layout (cdr recipe))))))

(define pilot-rules (make-primitive-accessor-table primitive-semantics-table))

;; known-element-count : symbol? exact-nonnegative-integer? -> (or/c exact-nonnegative-integer? #f)
;;   Count the immediate elements at this arity, stopping before a supplied tail.
(define (known-element-count layout argc)
  (case layout
    [(box-content-from-operand) (and (= argc 1) 1)]
    [(pair-fields-from-operands) (and (= argc 2) 1)]
    [(list-elements-from-operands vector-elements-from-operands) argc]
    [(list*-prefix-and-tail-from-operands) (and (positive? argc) (sub1 argc))]))

;; tail-recipe : symbol? exact-nonnegative-integer? -> list?
;;   Select the supplied tail or rebuild the remaining constructor operands.
(define (tail-recipe layout offset)
  (case layout
    [(pair-fields-from-operands) (list 'argument offset)]
    [(list-elements-from-operands) (list 'list-tail offset)]
    [(list*-prefix-and-tail-from-operands) (list 'list*-tail offset)]))

;; accessor-recipe : (or/c list? #f) exact-nonnegative-integer? (or/c exact-nonnegative-integer? #f) boolean? -> (or/c list? #f)
;;   Prove the result at this arity, using the index or proper-list proof when needed.
(define (accessor-recipe rule argc index proper?)
  (match rule
    [(list layout 'element offset)
     (define count (known-element-count layout argc))
     (define i (if (eq? offset 'index) index offset))
     (and count i (< i count) (list 'argument i))]
    [(list layout (and kind (or 'tail 'proper-tail)) offset)
     (define count (known-element-count layout argc))
     (and count (<= offset count) (or (eq? kind 'tail) proper?)
          (tail-recipe layout offset))]
    [(list 'vector-elements-from-operands 'length) (list 'constant argc)]
    [(list 'vector-elements-from-operands 'empty) (list 'constant (zero? argc))]
    [#f #f]))

;; current-primitive-accessor-result-mode : (parameter/c (or/c 'legacy 'compare 'metadata))
;;   Select independent comparison or metadata without adding a CLI flag.
(define current-primitive-accessor-result-mode
  (make-parameter 'metadata
    (lambda (mode)
      (unless (memq mode '(legacy compare metadata))
        (raise-argument-error 'current-primitive-accessor-result-mode "(or/c 'legacy 'compare 'metadata)" mode))
      mode)))

;; primitive-accessor-result-ref : any/c any/c exact-nonnegative-integer? (-> (or/c list? #f))
;;                                  [#:index (or/c exact-nonnegative-integer? #f)] [#:proper? boolean?]
;;                                  [#:rules hash?] -> (or/c list? #f)
;;   Compare the exact selected result or refusal with the independent lookup.
;; Index and properness default to no proof. Rules defaults to the live projection.
(define (primitive-accessor-result-ref constructor accessor argc legacy
                                       #:index [index #f] #:proper? [proper? #f] #:rules [rules pilot-rules])
  (define key (list constructor accessor))
  (define adopted? (hash-has-key? rules key))
  (case (current-primitive-accessor-result-mode)
    [(legacy) (legacy)]
    [(compare)
     (define previous (legacy))
     (when adopted?
       (define proposed (accessor-recipe (hash-ref rules key) argc index proper?))
       (unless (equal? previous proposed)
         (error 'primitive-accessor-result
                "accessor disagreement for ~s at arity ~a, index ~s: legacy ~s, metadata ~s"
                key argc index previous proposed)))
     previous]
    [(metadata)
     (if adopted? (accessor-recipe (hash-ref rules key) argc index proper?) (legacy))]))
