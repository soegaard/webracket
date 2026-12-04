#lang racket/base

;; See docs/primitive-semantics.md. Only three predicates of core make-vector's
;; normal result and three predicates each of core box, box-immutable and vector are
;; adopted. These are result facts; each consumer retains its reviewed
;; constructor-evaluation policy.
(require "primitive-semantics.rkt")

(provide make-primitive-result-predicate-table primitive-result-predicate-ref
         primitive-result-predicate-binding-key current-primitive-result-predicate-mode)

;; A tagged answer distinguishes a known false result from absence of a proof.
;; These are reviewed predicate meanings, not a generic subtype inference rule.
(define reviewed-refinements
  (hash '((core make-vector) (core vector?)) '(constant #t)
        '((core make-vector) (core mutable-vector?)) '(constant #t)
        '((core make-vector) (core immutable-vector?)) '(constant #f)))
(define box-answers
  (for/fold ([answers reviewed-refinements])
            ([predicate '(box? mutable-box? immutable-box?)]
             [answer '((constant #t) (constant #t) (constant #f))])
    (hash-set answers (list '(core box) (list 'core predicate)) answer)))
(define constructor-answers
  (for/fold ([answers box-answers])
            ([predicate '(box? mutable-box? immutable-box?)]
             [answer '((constant #t) (constant #f) (constant #t))])
    (hash-set answers (list '(core box-immutable) (list 'core predicate)) answer)))
(define reviewed-answers
  (for/fold ([answers constructor-answers])
            ([predicate '(vector? mutable-vector? immutable-vector?)]
             [answer '((constant #t) (constant #t) (constant #f))])
    (hash-set answers (list '(core vector) (list 'core predicate)) answer)))

;; make-primitive-result-predicate-table : hash? -> immutable-hash?
;;   Project the reviewed constructor result types into twelve predicate answers.
(define (make-primitive-result-predicate-table table)
  ;; supported-result? : symbol? (listof list?) (listof symbol?) [(or/c symbol? #f)] -> boolean?
  ;;   Require reviewed signatures and ownership; optional rest-type defaults to #f.
  ;; Only the explicit vector projection permits a rest argument of type any.
  (define (supported-result? name expected-layouts result-types [rest-type #f])
    (define key   (list 'core name))
    (define entry (primitive-semantics-ref table key))
    (unless entry (error 'primitive-result-predicate "missing approved declaration: ~s" key))
    (define signatures (primitive-semantics-signatures entry))
    (define layouts
      (map (lambda (signature) (map primitive-argument-type (primitive-signature-arguments signature))) signatures))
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
                (for/or ([result-type (in-list result-types)])
                  (equal? (primitive-signature-results signature) (list 'values result-type)))))))
  (define supported
    (hash '(core make-vector)
          (supported-result? 'make-vector '((exact-nonnegative-integer) (exact-nonnegative-integer any)) '(mutable-vector))
          '(core box)
          (supported-result? 'box '((any)) '(box mutable-box))
          '(core box-immutable)
          (supported-result? 'box-immutable '((any)) '(box immutable-box))
          '(core vector)
          (supported-result? 'vector '(()) '(vector mutable-vector) 'any)))
  (define mutable-box-supported? (supported-result? 'box '((any)) '(mutable-box)))
  (define immutable-box-supported? (supported-result? 'box-immutable '((any)) '(immutable-box)))
  (define mutable-vector-supported? (supported-result? 'vector '(()) '(mutable-vector) 'any))
  ;; Allocation annotations cannot establish a result type or authorize call
  ;; deletion. Generic box/vector results prove only their type predicates;
  ;; mutability predicates need the stronger reviewed result types.
  (for/hash ([(pair answer) (in-hash reviewed-answers)])
    (define supported?
      (cond [(and (equal? (car pair) '(core box))
                  (member (cadr pair) '((core mutable-box?) (core immutable-box?))))
             mutable-box-supported?]
            [(and (equal? (car pair) '(core box-immutable))
                  (member (cadr pair) '((core mutable-box?) (core immutable-box?))))
             immutable-box-supported?]
            [(and (equal? (car pair) '(core vector))
                  (member (cadr pair) '((core mutable-vector?) (core immutable-vector?))))
             mutable-vector-supported?]
            [else (hash-ref supported (car pair))]))
    (values pair (and supported? answer))))

(define pilot-answers (make-primitive-result-predicate-table primitive-semantics-table))

;; current-primitive-result-predicate-mode : (parameter/c (or/c 'legacy 'compare 'metadata))
;;   Select independent comparison or metadata without adding a CLI flag.
(define current-primitive-result-predicate-mode
  (make-parameter 'metadata
    (lambda (mode)
      (unless (memq mode '(legacy compare metadata))
        (raise-argument-error 'current-primitive-result-predicate-mode "(or/c 'legacy 'compare 'metadata)" mode))
      mode)))

;; primitive-result-predicate-ref : any/c any/c (-> (or/c list? #f)) [#:answers hash?] -> (or/c list? #f)
;;   Require equality for vector and both boxes; permit only the three make-vector refinements.
;; Unadopted pairs retain the legacy fallback; unsupported adopted facts do not.
;; Optional answers defaults to the live projection and supports negative controls.
(define (primitive-result-predicate-ref constructor predicate legacy #:answers [answers pilot-answers])
  (define key      (list constructor predicate))
  (define adopted? (hash-has-key? answers key))
  (define proposed (hash-ref answers key #f))
  (case (current-primitive-result-predicate-mode)
    [(legacy) (legacy)]
    [(compare)
     (define previous (legacy))
     (define reviewed-refinement?
       (and (eq? previous #f) proposed (equal? proposed (hash-ref reviewed-refinements key #f))))
     (when (and adopted? (not (equal? previous proposed)) (not reviewed-refinement?))
       (error 'primitive-result-predicate "predicate disagreement for ~s: legacy ~s, metadata ~s"
              key previous proposed))
     previous]
    [(metadata) (if adopted? proposed (legacy))]))

;; primitive-result-predicate-binding-key : any/c (symbol? -> (or/c identifier? #f)) -> (or/c list? #f)
;;   Recognize the constructor and predicates by binding identity, including renames.
(define (primitive-result-predicate-binding-key id canonical-identifier)
  (and (identifier? id)
       (pair? (identifier-binding id))
       (for/or ([name '(make-vector vector vector? mutable-vector? immutable-vector? box box-immutable box? mutable-box? immutable-box?)])
         (define canonical (canonical-identifier name))
         (and canonical (free-identifier=? id canonical) (list 'core name)))))
