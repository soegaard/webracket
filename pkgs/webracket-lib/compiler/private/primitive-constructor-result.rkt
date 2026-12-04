#lang racket/base

;; The two constructor result adapters share this inventory of reviewed calling
;; shapes. They choose which predicates to answer. The simplifier decides what
;; evaluation each rewrite must retain.
(require racket/match
         "primitive-semantics.rkt")

(provide reviewed-constructors reviewed-constructor-result-type)

;; Each row gives the primitive, its fixed argument layouts, its rest type
;; (or #f), and the admitted types for its single normal result.
(define interfaces
  '([make-vector               ((exact-nonnegative-integer) (exact-nonnegative-integer any)) #f (mutable-vector)]
    [box                       ((any))                         #f     (box mutable-box)]
    [box-immutable             ((any))                         #f     (box immutable-box)]
    [vector                    (())                            any    (vector mutable-vector)]
    [vector-immutable          (())                            any    (immutable-vector)]
    [vector->immutable-vector  ((vector))                      #f     (immutable-vector)]
    [string                    (())                            char   (mutable-string)]
    [make-string               ((exact-nonnegative-integer) (exact-nonnegative-integer char)) #f (mutable-string)]
    [string-copy               ((string))                      #f     (mutable-string)]
    [string->immutable-string  ((string))                      #f     (immutable-string)]
    [string-append-immutable   (())                            string (immutable-string)]
    [symbol->immutable-string  ((symbol))                      #f     (immutable-string)]
    [keyword->immutable-string ((keyword))                     #f     (immutable-string)]
    [bytes                     (())                            byte   (mutable-bytes)]
    [make-bytes                ((exact-nonnegative-integer) (exact-nonnegative-integer byte)) #f (mutable-bytes)]
    [bytes->immutable-bytes    ((bytes))                       #f     (immutable-bytes)]))

(define reviewed-constructors (map car interfaces))

;; reviewed-constructor-result-type : hash? symbol? symbol? -> (or/c symbol? #f)
;;   Require the reviewed core binding, lowering, and signatures for a normal result.
(define (reviewed-constructor-result-type table name who)
  (match-define (list _ expected-layouts rest-type result-types) (assq name interfaces))
  (define key   (list 'core name))
  (define entry (primitive-semantics-ref table key))
  (unless entry (error who "missing approved declaration: ~s" key))
  (define signatures (primitive-semantics-signatures entry))
  (define layouts
    (for/list ([signature (in-list signatures)])
      (map primitive-argument-type (primitive-signature-arguments signature))))
  (and (equal? (primitive-semantics-binding entry) key)
       (eq? (primitive-semantics-lowering entry) name)
       (= (length signatures) (length expected-layouts))
       (andmap (lambda (layout) (member layout layouts)) expected-layouts)
       (match (primitive-signature-results (car signatures))
         [(list 'values type)
          (and (memq type result-types)
               (for/and ([signature (in-list signatures)])
                 (define rest (primitive-signature-rest signature))
                 (and (if rest-type
                          (and rest (eq? (primitive-argument-type rest) rest-type))
                          (not rest))
                      (not (primitive-signature-last signature))
                      (null? (primitive-signature-keywords signature))
                      (equal? (primitive-signature-results signature) (list 'values type))))
               type)]
         [_ #f])))
