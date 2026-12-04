#lang racket/base

(provide make-vector-predicate-cases module-make-vector-predicate-cases)

;; label-rows : symbol? list? -> list?
;;   Give shared semantic scenarios distinct names for each predicate.
(define (label-rows predicate rows)
  (for/list ([row (in-list rows)])
    (cons (string->symbol (format "~a/~a" predicate (car row))) (cdr row))))

;; cases-for : symbol? boolean? boolean? -> list?
;;   Supply independent expected results for mutable, immutable and non-vector values.
(define (cases-for predicate mutable-result immutable-result)
  (label-rows predicate
    `((repro (runtime-apply (lambda (n fill) (,predicate (make-vector n fill))) '(2 seven)) (returned ,mutable-result))
      (default (runtime-apply (lambda (n) (,predicate (make-vector n))) '(2)) (returned ,mutable-result))
      (empty (,predicate (make-vector 0)) (returned ,mutable-result))
      (empty-fill (,predicate (make-vector 0 'seven)) (returned ,mutable-result))
      (negative (,predicate (make-vector -1)) contract)
      (type (,predicate (make-vector #f)) contract)
      (inexact (,predicate (make-vector 2.0)) contract)
      ;; Exceeds both host and target limits without attempting a huge allocation.
      (oversized (,predicate (make-vector 18446744073709551616)) failure)
      (constructor-zero (,predicate (runtime-apply make-vector '())) arity)
      (constructor-many (,predicate (runtime-apply make-vector '(1 2 3))) arity)
      (predicate-zero (runtime-apply ,predicate '()) arity)
      (predicate-many (runtime-apply ,predicate (list (make-vector 0) (make-vector 0))) arity)
      (size-zero-values (,predicate (make-vector (values))) arity)
      (size-many-values (,predicate (make-vector (values 1 2))) arity)
      (fill-zero-values (,predicate (make-vector 0 (values))) arity)
      (fill-many-values (,predicate (make-vector 0 (values 1 2))) arity)
      (effects
       (let ([events '()])
         (define result (,predicate (make-vector (begin (set! events (cons 'size events)) 0)
                                                (begin (set! events (cons 'fill events)) 'seven))))
         (list result (reverse events))) (returned (,mutable-result (size fill))))
      (invalid-size-effects
       (let ([events '()])
         (define result
           (observe-single-result
            (lambda () (,predicate (make-vector (begin (set! events (cons 'size events)) -1)
                                               (begin (set! events (cons 'fill events)) 'seven))))))
         (list result (reverse events))) (returned (contract (size fill))))
      (error-order
       (let ([events '()])
         (define result
           (observe-single-result
            (lambda () (,predicate (make-vector (begin (set! events (cons 'size events)) (car #f))
                                               (begin (set! events (cons 'fill events)) 'seven))))))
         (list result (reverse events))) (returned (contract (size))))
      (unknown
       (let ([calls 0])
         (define (produce) (set! calls (add1 calls)) 2)
         (define result (runtime-apply (lambda (produce) (,predicate (make-vector (produce)))) (list produce)))
         (list result calls)) (returned (,mutable-result 1)))
      (unknown-many
       (let ([calls 0])
         (define (produce) (set! calls (add1 calls)) (values 1 2))
         (define result
           (observe-single-result
            (lambda () (runtime-apply (lambda (produce) (,predicate (make-vector (produce)))) (list produce)))))
         (list result calls)) (returned (arity 1)))
      (output
       (let ([port (open-output-string)])
         (define result
           (parameterize ([current-output-port port])
             (,predicate (make-vector (begin (display "n") 0) (begin (display "f") 7)))))
         (list result (map char->integer (string->list (get-output-string port))))) (returned (,mutable-result (110 102))))
      (self-read (letrec ([x (,predicate (make-vector x))]) x) contract)
      (forward-read (letrec ([x (,predicate (make-vector later))] [later 0]) x) contract)
      (unused-error (begin (,predicate (make-vector -1)) 42) contract)
      (shadow-immutable
       (let ([make-vector (lambda (n) (vector-immutable n))]) (,predicate (make-vector 2))) (returned ,immutable-result))
      (shadow-mutable
       (let ([make-vector (lambda (n) (vector n))]) (,predicate (make-vector 2))) (returned ,mutable-result))
      (shadow-other
       (let ([make-vector (lambda (n) (box n))]) (,predicate (make-vector 2))) (returned #f))
      (shadow-many
       (let ([make-vector (lambda (n) (values 1 2))]) (,predicate (make-vector 2))) arity)
      (shadow-predicate
       (let ([calls 0])
         (define (,predicate value) (set! calls (add1 calls)) (vector-length value))
         (define result (,predicate (make-vector 2))) (list result calls)) (returned (2 1)))
      (shadow-predicate-many
       (let ([,predicate (lambda (value) (values 1 2))])
         (let ([result (,predicate (make-vector 2))]) result)) arity)
      (shadow-predicate-tail-many
       (let ([,predicate (lambda (value) (values 1 2))]) (,predicate (make-vector 2))) (returned 1 2))
      (outer-value-count (let ([value (,predicate (make-vector (values)))]) value) arity))))

(define make-vector-predicate-cases
  (append (cases-for 'vector? #t #t)
          (cases-for 'mutable-vector? #t #f)
          (cases-for 'immutable-vector? #f #t)))

;; module-cases-for : symbol? boolean? boolean? -> list?
;;   Exercise renamed core bindings and unrelated imported constructors/predicates.
(define (module-cases-for predicate mutable-result immutable-result)
  (define renamed (string->symbol (format "renamed-~a" predicate)))
  (define foreign (string->symbol (format "predicate-provider:~a" predicate)))
  (label-rows predicate
    `((renamed (,renamed (renamed-make-vector 2 'seven)) (returned ,mutable-result))
      (renamed-empty (,renamed (renamed-make-vector 0)) (returned ,mutable-result))
      (renamed-error (,renamed (renamed-make-vector -1)) contract)
      (renamed-values (,renamed (renamed-make-vector 0 (values 1 2))) arity)
      (provider-constructor
       (let ([before mutability-provider:calls])
         (define result (,predicate (mutability-provider:make-vector 2)))
         (list result (- mutability-provider:calls before))) (returned (,immutable-result 1)))
      (provider-predicate
       (let ([before predicate-provider:calls])
         (define result (,foreign (make-vector 2)))
         (list result (- predicate-provider:calls before))) (returned (foreign-predicate 1))))))

(define module-make-vector-predicate-cases
  (append (module-cases-for 'vector? #t #t)
          (module-cases-for 'mutable-vector? #t #f)
          (module-cases-for 'immutable-vector? #f #t)))
