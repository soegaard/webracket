#lang racket/base

(provide box-mutability-cases module-box-mutability-cases)

(define box-mutability-cases
  '((repro (runtime-apply (lambda (x) (immutable? (box x))) '(seven)) (returned #f))
    (false (immutable? (box #f)) (returned #f))
    (empty (immutable? (box '())) (returned #f))
    (mutable-content (immutable? (box (vector 1))) (returned #f))
    (immutable-content (immutable? (box (box-immutable 1))) (returned #f))
    (operand-zero (immutable? (box (values))) arity)
    (operand-many (immutable? (box (values 1 2))) arity)
    (constructor-zero (immutable? (runtime-apply box '())) arity)
    (constructor-many (immutable? (runtime-apply box '(1 2))) arity)
    (predicate-zero (runtime-apply immutable? '()) arity)
    (predicate-many (runtime-apply immutable? (list (box 1) (box 2))) arity)
    (effects
     (let ([events '()])
       (define result (immutable? (box (begin (set! events (cons 'operand events)) 7))))
       (set! events (cons 'after events))
       (list result (reverse events))) (returned (#f (operand after))))
    (operand-error
     (let ([events '()])
       (define result
         (observe-single-result
          (lambda ()
            (immutable? (box (begin (set! events (cons 'operand events)) (car #f))))
            (set! events (cons 'after events)))))
       (list result (reverse events))) (returned (contract (operand))))
    (unknown
     (let ([calls 0])
       (define (produce) (set! calls (add1 calls)) 7)
       (define result (runtime-apply (lambda (produce) (immutable? (box (produce)))) (list produce)))
       (list result calls)) (returned (#f 1)))
    (unknown-many
     (let ([calls 0])
       (define (produce) (set! calls (add1 calls)) (values 1 2))
       (define result (observe-single-result
                       (lambda () (runtime-apply (lambda (produce) (immutable? (box (produce)))) (list produce)))))
       (list result calls)) (returned (arity 1)))
    (output
     (let ([port (open-output-string)])
       (define result (parameterize ([current-output-port port]) (immutable? (box (begin (display "x") 7)))))
       (list result (map char->integer (string->list (get-output-string port))))) (returned (#f (120))))
    (self-read (letrec ([x (immutable? (box x))]) x) contract)
    (forward-read (letrec ([x (immutable? (box later))] [later 7]) x) contract)
    (unused-error (begin (immutable? (box (car #f))) 42) contract)
    (unused-many (begin (immutable? (box (values 1 2))) 42) arity)
    (outer-single-value (let ([result (immutable? (box (values)))]) result) arity)
    (shadow-constructor (let ([box (lambda (x) (vector-immutable x))]) (immutable? (box 7))) (returned #t))
    (shadow-immutable (let ([box (lambda (x) (box-immutable x))]) (immutable? (box 7))) (returned #t))
    (shadow-constructor-many (let ([box (lambda (x) (values x x))]) (immutable? (box 7))) arity)
    (shadow-predicate
     (let ([calls 0])
       (define (immutable? value) (set! calls (add1 calls)) (unbox value))
       (define result (immutable? (box 7)))
       (list result calls)) (returned (7 1)))
    (shadow-predicate-many
     (let ([immutable? (lambda (value) (values 1 2))]) (let ([result (immutable? (box 7))]) result)) arity)
    (shadow-predicate-tail-many
     (let ([immutable? (lambda (value) (values 1 2))]) (immutable? (box 7))) (returned 1 2))
    (immutable-constructor (immutable? (box-immutable 7)) (returned #t))
    (mutation
     (let ([a (box 7)] [b (box 7)])
       (set-box! a 8)
       (list (immutable? a) (eq? a b) (unbox a) (unbox b))) (returned (#f #f 8 7)))
    (classify-mutable (and (member 'mutable-box (car (describe (box 7)))) #t) (returned #t))
    (classify-immutable (and (member 'mutable-box (car (describe (box-immutable 7)))) #t) (returned #f))
    (classify-vector (and (member 'mutable-box (car (describe (vector 7)))) #t) (returned #f))
    (classify-number (and (member 'mutable-box (car (describe 7))) #t) (returned #f))))

(define module-box-mutability-cases
  '((renamed (renamed-immutable? (renamed-box 7)) (returned #f))
    (renamed-constructor (immutable? (renamed-box 7)) (returned #f))
    (renamed-predicate (renamed-immutable? (box 7)) (returned #f))
    (renamed-zero (renamed-immutable? (renamed-box (values))) arity)
    (renamed-many (renamed-immutable? (renamed-box (values 1 2))) arity)
    (renamed-effects
     (let ([calls 0])
       (define result (renamed-immutable? (renamed-box (begin (set! calls (add1 calls)) 7))))
       (list result calls)) (returned (#f 1)))
    (foreign-many (immutable? (foreign:box 7)) arity)
    (provider-constructor
     (let ([before box-mutability-provider:calls])
       (define result (immutable? (box-mutability-provider:box 7)))
       (list result (- box-mutability-provider:calls before))) (returned (#t 1)))
    (provider-predicate
     (let ([before box-mutability-provider:calls])
       (define result (box-mutability-provider:immutable? (box 7)))
       (list result (- box-mutability-provider:calls before))) (returned (foreign-predicate 1)))))
