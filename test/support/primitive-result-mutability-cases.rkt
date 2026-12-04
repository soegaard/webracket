#lang racket/base

(provide result-mutability-cases module-result-mutability-cases)

;; Each row supplies a label, expression and independent expected outcome.
;; The containing suite provides observe-single-result and runtime-apply.
(define result-mutability-cases
  '((mutable-vector-default
     (runtime-apply (lambda (n) (immutable? (make-vector n))) '(2)) (returned #f))
    (mutable-vector-fill
     (runtime-apply (lambda (n fill) (immutable? (make-vector n fill))) '(2 seven)) (returned #f))
    (mutable-vector-empty (immutable? (make-vector 0)) (returned #f))
    (mutable-vector-empty-fill (immutable? (make-vector 0 'seven)) (returned #f))
    (mutable-vector-content
     (let ([v (make-vector 2)]) (vector-set! v 1 7) (list (immutable? v) (vector->list v))) (returned (#f (0 7))))
    (mutable-vector-fill-identity
     (let* ([fill (box 7)] [v (make-vector 2 fill)])
       (list (immutable? v) (eq? fill (vector-ref v 0)) (eq? fill (vector-ref v 1)))) (returned (#f #t #t)))
    (mutable-vector-fresh
     (let ([a (make-vector 1)] [b (make-vector 1)])
       (vector-set! a 0 7) (list (eq? a b) (vector-ref b 0))) (returned (#f 0)))
    (mutable-vector-negative (immutable? (make-vector -1)) contract)
    (mutable-vector-negative-fill (immutable? (make-vector -1 'seven)) contract)
    (mutable-vector-bad-type (immutable? (make-vector #f)) contract)
    (mutable-vector-inexact-size (immutable? (make-vector 2.0)) contract)
    ;; This exceeds both host and target limits and cannot attempt a huge allocation.
    (mutable-vector-oversized (immutable? (make-vector 18446744073709551616)) failure)
    (mutable-vector-zero-call (immutable? (runtime-apply make-vector '())) arity)
    (mutable-vector-many-call (immutable? (runtime-apply make-vector '(1 2 3))) arity)
    (mutable-vector-zero-size-values (immutable? (make-vector (values))) arity)
    (mutable-vector-many-size-values (immutable? (make-vector (values 1 2))) arity)
    (mutable-vector-zero-fill-values (immutable? (make-vector 0 (values))) arity)
    (mutable-vector-many-fill-values (immutable? (make-vector 0 (values 1 2))) arity)
    (mutable-vector-effects
     (let ([events '()])
       (define result (immutable? (make-vector (begin (set! events (cons 'size events)) 0)
                                               (begin (set! events (cons 'fill events)) 'seven))))
       (list result (reverse events))) (returned (#f (size fill))))
    (mutable-vector-invalid-size-effects
     (let ([events '()])
       (define result
         (observe-single-result
          (lambda () (immutable? (make-vector (begin (set! events (cons 'size events)) -1)
                                              (begin (set! events (cons 'fill events)) 'seven))))))
       (list result (reverse events))) (returned (contract (size fill))))
    (mutable-vector-size-error-order
     (let ([events '()])
       (define result
         (observe-single-result
          (lambda () (immutable? (make-vector (begin (set! events (cons 'size events)) (car #f))
                                              (begin (set! events (cons 'fill events)) 'seven))))))
       (list result (reverse events))) (returned (contract (size))))
    (mutable-vector-unknown-producer
     (let ([calls 0])
       (define (produce) (set! calls (add1 calls)) 2)
       (define result (runtime-apply (lambda (produce) (immutable? (make-vector (produce)))) (list produce)))
       (list result calls)) (returned (#f 1)))
    (mutable-vector-unknown-many
     (let ([calls 0])
       (define (produce) (set! calls (add1 calls)) (values 1 2))
       (define result
         (observe-single-result
          (lambda () (runtime-apply (lambda (produce) (immutable? (make-vector (produce)))) (list produce)))))
       (list result calls)) (returned (arity 1)))
    (mutable-vector-output
     (let ([port (open-output-string)])
       (define result
         (parameterize ([current-output-port port])
           (immutable? (make-vector (begin (display "n") 0) (begin (display "f") 7)))))
       (list result (map char->integer (string->list (get-output-string port))))) (returned (#f (110 102))))
    (mutable-vector-self-read (letrec ([x (immutable? (make-vector x))]) x) contract)
    (mutable-vector-forward-read (letrec ([x (immutable? (make-vector later))] [later 0]) x) contract)
    (mutable-vector-unused-error (begin (immutable? (make-vector -1)) 42) contract)
    (mutable-vector-shadow-immutable
     (let ([make-vector (lambda (n) (vector-immutable n))]) (immutable? (make-vector 2))) (returned #t))
    (mutable-vector-shadow-mutable
     (let ([make-vector (lambda (n) (vector n))]) (immutable? (make-vector 2))) (returned #f))
    (mutable-vector-shadow-many
     (let ([make-vector (lambda (n) (values 1 2))]) (immutable? (make-vector 2))) arity)
    (mutable-vector-shadow-effects
     (let ([calls 0])
       (define (make-vector n) (set! calls (add1 calls)) (vector-immutable n))
       (define result (immutable? (make-vector 0))) (list result calls)) (returned (#t 1)))))

(define module-result-mutability-cases
  '((mutable-vector-renamed (immutable? (renamed-make-vector 2 'seven)) (returned #f))
    (mutable-vector-renamed-empty (immutable? (renamed-make-vector 0)) (returned #f))
    (mutable-vector-renamed-error (immutable? (renamed-make-vector -1)) contract)
    (mutable-vector-provider
     (let ([before mutability-provider:calls])
       (define result (immutable? (mutability-provider:make-vector 2)))
       (list result (- mutability-provider:calls before))) (returned (#t 1)))))
