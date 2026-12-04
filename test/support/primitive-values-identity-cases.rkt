#lang racket/base

(provide values-identity-cases module-values-identity-cases)

;; Each row supplies a label, expression and independent expected outcome.
;; The containing suite provides observe-single-result and runtime-apply.
(define values-identity-cases
  '((values-identity-number (values 7) (returned 7))
    (values-identity-false (values #f) (returned #f))
    (values-identity-null (values '()) (returned ()))
    (values-identity-nested (values (values (values 7))) (returned 7))
    (values-identity-argument (runtime-apply (lambda (x) (values x)) (list 7)) (returned 7))
    (values-identity-box
     (let ([b (box 1)]) (define result (values b)) (set-box! result 2) (list (eq? b result) (unbox b)))
     (returned (#t 2)))
    (values-identity-vector
     (let ([v (vector 1)]) (define result (values v)) (vector-set! result 0 2)
       (list (eq? v result) (vector-ref v 0))) (returned (#t 2)))
    (values-identity-procedure
     (let ([f (lambda (x) (+ x 1))]) (list (eq? f (values f)) ((values f) 2))) (returned (#t 3)))
    (values-identity-fresh
     (let ([f (lambda () (values (box 1)))]) (eq? (f) (f))) (returned #f))
    (values-identity-zero (values (values)) arity)
    (values-identity-many (values (values 1 2)) arity)
    (values-identity-unknown-zero
     (values (runtime-apply (lambda () (values)) '())) arity)
    (values-identity-unknown-many
     (values (runtime-apply (lambda () (values 1 2)) '())) arity)
    (values-identity-unknown-single
     (values (runtime-apply (lambda () 7) '())) (returned 7))
    (values-identity-trivial-binding
     (runtime-apply (lambda (produce) (let ([x (values (produce))]) x)) (list (lambda () 7))) (returned 7))
    (values-identity-binding
     (runtime-apply (lambda (produce) (let ([x (values (produce))]) (list x x))) (list (lambda () 7)))
     (returned (7 7)))
    (values-identity-binding-zero
     (runtime-apply (lambda (produce) (let ([x (values (produce))]) (list x x))) (list (lambda () (values)))) arity)
    (values-identity-binding-many
     (runtime-apply (lambda (produce) (let ([x (values (produce))]) (list x x))) (list (lambda () (values 1 2)))) arity)
    (values-identity-unused-zero
     (runtime-apply (lambda (produce) (let ([x (values (produce))]) 42)) (list (lambda () (values)))) arity)
    (values-identity-unused-many
     (runtime-apply (lambda (produce) (let ([x (values (produce))]) 42)) (list (lambda () (values 1 2)))) arity)
    (values-identity-effects
     (let ([calls 0])
       (define result (values (begin (set! calls (add1 calls)) 7)))
       (list result calls)) (returned (7 1)))
    (values-identity-binding-effects
     (let ([calls 0])
       (define (produce) (set! calls (add1 calls)) 7)
       (define result (runtime-apply (lambda (produce) (let ([x (values (produce))]) (list x x))) (list produce)))
       (list result calls)) (returned ((7 7) 1)))
    (values-identity-error (values (car #f)) contract)
    (values-identity-error-order
     (let ([events '()])
       (define result
         (observe-single-result
          (lambda ()
            (let ([x (values (begin (set! events (cons 'argument events)) (car #f)))])
              (set! events (cons 'body events)) x))))
       (list result (reverse events))) (returned (contract (argument))))
    (values-identity-arity-order
     (let ([events '()])
       (define result
         (observe-single-result
          (lambda ()
            (let ([x (values (begin0 (values 1 2) (set! events (cons 'tail events))))])
              (set! events (cons 'body events)) (list x x)))))
       (list result (reverse events))) (returned (arity (tail))))
    (values-identity-begin0
     (let ([events '()])
       (define result (values (begin0 7 (set! events (cons 'tail events)))))
       (list result events)) (returned (7 (tail))))
    (values-identity-output
     (let ([port (open-output-string)])
       (parameterize ([current-output-port port]) (values (begin (display "a") 7)) (display "b"))
       (map char->integer (string->list (get-output-string port)))) (returned (97 98)))
    (values-identity-zero-results (call-with-values (lambda () (values)) list) (returned ()))
    (values-identity-many-results (call-with-values (lambda () (values 1 2)) list) (returned (1 2)))
    (values-identity-first-class (runtime-apply values '(7)) (returned 7))
    (values-identity-first-class-many (call-with-values (lambda () (runtime-apply values '(1 2))) list) (returned (1 2)))
    (values-identity-self-read (letrec ([x (values x)]) x) contract)
    (values-identity-forward-read (letrec ([x (values later)] [later 1]) x) contract)
    (values-identity-shadow
     (let ([calls 0]) (define (values x) (set! calls (add1 calls)) (list x x))
       (define result (values 7)) (list result calls)) (returned ((7 7) 1)))
    (values-identity-shadow-many
     (let ([core-values values] [calls 0])
       (define (values x) (set! calls (add1 calls)) (core-values x x))
       (define result (call-with-values (lambda () (values 7)) list))
       (list result calls)) (returned ((7 7) 1)))
    (values-identity-shadow-binding
     (let ([core-values values] [calls 0])
       (define (values x) (set! calls (add1 calls)) (core-values x x))
       (define result (observe-single-result (lambda () (let ([x (values 7)]) (list x x)))))
       (list result calls)) (returned (arity 1)))))

(define module-values-identity-cases
  '((values-identity-renamed (renamed-values 7) (returned 7))
    (values-identity-renamed-object (let ([b (box 7)]) (eq? (renamed-values b) b)) (returned #t))
    (values-identity-renamed-zero (renamed-values (values)) arity)
    (values-identity-renamed-many (renamed-values (values 1 2)) arity)
    (values-identity-renamed-binding
     (runtime-apply (lambda (produce) (let ([x (renamed-values (produce))]) (list x x))) (list (lambda () 7)))
     (returned (7 7)))
    (values-identity-renamed-binding-many
     (runtime-apply (lambda (produce) (let ([x (renamed-values (produce))]) (list x x))) (list (lambda () (values 1 2)))) arity)
    (values-identity-foreign (foreign:values 7) (returned (7 7)))
    (values-identity-foreign-binding (let ([x (foreign:values 7)]) (list x x)) (returned ((7 7) (7 7))))
    (values-identity-foreign-many
     (let ([before count-provider:calls])
       (define result (call-with-values (lambda () (count-provider:values 7)) list))
       (list result (- count-provider:calls before))) (returned ((left right) 1)))
    (values-identity-foreign-binding-many
     (let ([before count-provider:calls])
       (define result (observe-single-result (lambda () (let ([x (count-provider:values 7)]) (list x x)))))
       (list result (- count-provider:calls before))) (returned (arity 1)))))
