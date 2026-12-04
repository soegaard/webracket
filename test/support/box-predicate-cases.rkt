#lang racket/base

(provide box-predicate-cases module-box-predicate-cases)

(define box-predicate-cases
  '((repro (runtime-apply (lambda (x) (box? (box x))) '(seven)) (returned #t))
    (false (box? (box #f)) (returned #t))
    (empty (box? (box '())) (returned #t))
    (mutable-content (box? (box (vector 1))) (returned #t))
    (immutable-content (box? (box (box-immutable 1))) (returned #t))
    (operand-zero (box? (box (values))) arity)
    (operand-many (box? (box (values 1 2))) arity)
    (constructor-zero (box? (runtime-apply box '())) arity)
    (constructor-many (box? (runtime-apply box '(1 2))) arity)
    (predicate-zero (runtime-apply box? '()) arity)
    (predicate-many (runtime-apply box? (list (box 1) (box 2))) arity)
    (effects
     (let ([events '()])
       (define result (box? (box (begin (set! events (cons 'operand events)) 7))))
       (set! events (cons 'after events))
       (list result (reverse events))) (returned (#t (operand after))))
    (operand-error
     (let ([events '()])
       (define result
         (observe-single-result
          (lambda ()
            (box? (box (begin (set! events (cons 'operand events)) (car #f))))
            (set! events (cons 'after events)))))
       (list result (reverse events))) (returned (contract (operand))))
    (unknown
     (let ([calls 0])
       (define (produce) (set! calls (add1 calls)) 7)
       (define result (runtime-apply (lambda (produce) (box? (box (produce)))) (list produce)))
       (list result calls)) (returned (#t 1)))
    (unknown-zero
     (let ([calls 0])
       (define (produce) (set! calls (add1 calls)) (values))
       (define result (observe-single-result
                       (lambda () (runtime-apply (lambda (produce) (box? (box (produce)))) (list produce)))))
       (list result calls)) (returned (arity 1)))
    (unknown-many
     (let ([calls 0])
       (define (produce) (set! calls (add1 calls)) (values 1 2))
       (define result (observe-single-result
                       (lambda () (runtime-apply (lambda (produce) (box? (box (produce)))) (list produce)))))
       (list result calls)) (returned (arity 1)))
    (output
     (let ([port (open-output-string)])
       (define result (parameterize ([current-output-port port]) (box? (box (begin (display "x") 7)))))
       (list result (map char->integer (string->list (get-output-string port))))) (returned (#t (120))))
    (self-read (letrec ([x (box? (box x))]) x) contract)
    (forward-read (letrec ([x (box? (box later))] [later 7]) x) contract)
    (unused-error (begin (box? (box (car #f))) 42) contract)
    (unused-many (begin (box? (box (values 1 2))) 42) arity)
    (outer-single-value (let ([result (box? (box (values)))]) result) arity)
    (shadow-constructor (let ([box (lambda (x) x)]) (box? (box 7))) (returned #f))
    (shadow-immutable (let ([box (lambda (x) (box-immutable x))]) (box? (box 7))) (returned #t))
    (shadow-constructor-many (let ([box (lambda (x) (values x x))]) (box? (box 7))) arity)
    (shadow-predicate
     (let ([calls 0])
       (define (box? value) (set! calls (add1 calls)) (unbox value))
       (define result (box? (box 7)))
       (list result calls)) (returned (7 1)))
    (shadow-predicate-many
     (let ([box? (lambda (value) (values 1 2))]) (let ([result (box? (box 7))]) result)) arity)
    (shadow-predicate-tail-many
     (let ([box? (lambda (value) (values 1 2))]) (box? (box 7))) (returned 1 2))
    (non-box-constructor (box? (vector 7)) (returned #f))
    (immutable-constructor (box? (box-immutable 7)) (returned #t))
    (mutable-identity
     (let ([a (box 7)] [b (box 7)]) (set-box! a 8) (list (eq? a b) (unbox a) (unbox b))) (returned (#f 8 7)))))

(define module-box-predicate-cases
  '((renamed (renamed-box? (renamed-box 7)) (returned #t))
    (renamed-constructor (box? (renamed-box 7)) (returned #t))
    (renamed-predicate (renamed-box? (box 7)) (returned #t))
    (renamed-zero (renamed-box? (renamed-box (values))) arity)
    (renamed-many (renamed-box? (renamed-box (values 1 2))) arity)
    (renamed-effects
     (let ([calls 0])
       (define result (renamed-box? (renamed-box (begin (set! calls (add1 calls)) 7))))
       (list result calls)) (returned (#t 1)))
    (foreign-many (box? (foreign:box 7)) arity)
    (provider-constructor
     (let ([before box-provider:calls])
       (define result (box? (box-provider:box 7)))
       (list result (- box-provider:calls before))) (returned (#f 1)))
    (provider-predicate
     (let ([before box-provider:calls])
       (define result (box-provider:box? (box 7)))
       (list result (- box-provider:calls before))) (returned (foreign-predicate 1)))))
