#lang racket/base

;; See docs/primitive-semantics.md. Project only the listed predicates of
;; reviewed normal results. Each consumer retains its own evaluation policy.
(require racket/list racket/match
         "primitive-constructor-result.rkt"
         "primitive-semantics.rkt")

(provide make-primitive-result-predicate-table primitive-result-predicate-ref
         primitive-result-predicate-binding-key current-primitive-result-predicate-mode)

;; These three make-vector folds originally extended the simplifier instead of
;; migrating an existing answer. All other pairs need exact agreement.
(define reviewed-refinements
  (hash '((core make-vector) (core vector?)) '(constant #t)
        '((core make-vector) (core mutable-vector?)) '(constant #t)
        '((core make-vector) (core immutable-vector?)) '(constant #f)))
;; Only these constructor/predicate pairs are adopted.
(define predicate-groups
  '([(box box-immutable) box? mutable-box? immutable-box?]
    [(make-vector vector) vector? mutable-vector? immutable-vector?]
    [(string make-string string-copy string->immutable-string) mutable-string? immutable-string?]
    [(bytes) mutable-bytes? immutable-bytes?]))

(define constructors (append-map car predicate-groups))
(define binding-names (append constructors (append-map cdr predicate-groups)))

;; Each row gives the result types that prove the predicate true or false.
;; A tagged answer distinguishes a false result from absence of a proof.
(define predicate-types
  '([box?              (box mutable-box immutable-box) ()]
    [mutable-box?      (mutable-box)      (immutable-box)]
    [immutable-box?    (immutable-box)    (mutable-box)]
    [vector?           (vector mutable-vector) ()]
    [mutable-vector?   (mutable-vector)   ()]
    [immutable-vector? ()                 (mutable-vector)]
    [mutable-string?   (mutable-string)   (immutable-string)]
    [immutable-string? (immutable-string) (mutable-string)]
    [mutable-bytes?    (mutable-bytes)    ()]
    [immutable-bytes?  ()                 (mutable-bytes)]))

;; predicate-answer : (or/c symbol? #f) symbol? -> (or/c list? #f)
;;   Return a tagged answer only for an explicitly reviewed result type.
(define (predicate-answer type predicate)
  (match-define (list _ positive negative) (assq predicate predicate-types))
  (cond [(memq type positive) '(constant #t)]
        [(memq type negative) '(constant #f)]
        [else #f]))

;; make-primitive-result-predicate-table : hash? -> immutable-hash?
;;   Project reviewed constructor result types into the admitted predicate answers.
(define (make-primitive-result-predicate-table table)
  (define types
    (for/hasheq ([name (in-list constructors)])
      (values name (reviewed-constructor-result-type table name 'primitive-result-predicate))))
  (for*/hash ([group (in-list predicate-groups)]
              [name (in-list (car group))]
              [predicate (in-list (cdr group))])
    (values (list (list 'core name) (list 'core predicate))
            (predicate-answer (hash-ref types name) predicate))))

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
;;   Require exact old/new agreement except for the three reviewed make-vector refinements.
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
       (for/or ([name (in-list binding-names)])
         (define canonical (canonical-identifier name))
         (and canonical (free-identifier=? id canonical) (list 'core name)))))
