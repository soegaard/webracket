#lang racket/base

(provide fixnum-repeatability-cases module-fixnum-repeatability-cases)

;; Each row supplies a label, expression and independent expected outcome.
;; The containing suite provides observe-single-result and runtime-apply.
(define fixnum-repeatability-cases
  '((repeat-fixnum-repro
     (runtime-apply (lambda (x) (boolean=? (fixnum? x) (fixnum? x))) (list 7)) (returned #t))
    (repeat-fixnum-boundaries
     (map (lambda (x) (runtime-apply (lambda (x) (boolean=? (fixnum? x) (fixnum? x))) (list x)))
          (list -536870913 -536870912 536870911 536870912 0 0.0 -0.0 +nan.0 #f #t 'x "x" (box 7)))
     (returned (#t #t #t #t #t #t #t #t #t #t #t #t #t)))
    (repeat-fixnum-three
     (runtime-apply boolean=? (list (fixnum? 7) (fixnum? 7) (fixnum? 7))) arity)
    (repeat-fixnum-nested
     (runtime-apply (lambda (x) (boolean=? (not (fixnum? x)) (not (fixnum? x)))) (list 7)) (returned #t))
    (repeat-fixnum-compound
     (runtime-apply (lambda (x) (boolean=? (if x (fixnum? x) #f) (if x (fixnum? x) #f))) (list 7)) (returned #t))
    (repeat-fixnum-binding
     (runtime-apply (lambda (x) (boolean=? (let ([y x]) (fixnum? x)) (let ([y x]) (fixnum? x)))) (list 7)) (returned #t))
    (repeat-fixnum-mutation
     (let ([calls 0])
       (define result (boolean=? (fixnum? (begin (set! calls (add1 calls)) (if (= calls 1) 7 #f)))
                                 (fixnum? (begin (set! calls (add1 calls)) (if (= calls 1) 7 #f)))))
       (list result calls)) (returned (#f 2)))
    (repeat-fixnum-begin0-mutation
     (let ([x 7] [calls 0])
       (define result (boolean=? (fixnum? (begin0 x (set! x #f) (set! calls (add1 calls))))
                                 (fixnum? (begin0 x (set! x #f) (set! calls (add1 calls))))))
       (list result calls)) (returned (#f 2)))
    (repeat-fixnum-vector
     (let ([v (vector #f)])
       (define result (boolean=? (fixnum? (vector-ref v 0))
                                 (fixnum? (begin (vector-set! v 0 7) (vector-ref v 0)))))
       (list result (vector-ref v 0))) (returned (#f 7)))
    (repeat-fixnum-box
     (let ([b (box #f)])
       (define result (boolean=? (fixnum? (unbox b)) (fixnum? (begin (set-box! b 7) (unbox b)))))
       (list result (unbox b))) (returned (#f 7)))
    (repeat-fixnum-callback
     (let ([calls 0])
       (define (produce) (set! calls (add1 calls)) (if (= calls 1) 7 #f))
       (define result (runtime-apply (lambda (produce) (boolean=? (fixnum? (produce)) (fixnum? (produce)))) (list produce)))
       (list result calls)) (returned (#f 2)))
    (repeat-fixnum-output
     (let ([port (open-output-string)])
       (define result
         (parameterize ([current-output-port port])
           (boolean=? (fixnum? (begin (display "a") 7)) (fixnum? (begin (display "a") 7)))))
       (list result (map char->integer (string->list (get-output-string port))))) (returned (#t (97 97))))
    (repeat-fixnum-zero (boolean=? (fixnum? (values)) (fixnum? (values))) arity)
    (repeat-fixnum-many (boolean=? (fixnum? (values 1 2)) (fixnum? (values 1 2))) arity)
    (repeat-fixnum-zero-call (runtime-apply fixnum? '()) arity)
    (repeat-fixnum-many-call (runtime-apply fixnum? '(1 2)) arity)
    (repeat-fixnum-contract (boolean=? (fixnum? (car #f)) (fixnum? (car #f))) contract)
    (repeat-fixnum-error-order
     (let ([events '()])
       (define result
         (observe-single-result
          (lambda ()
            (boolean=? (fixnum? (begin (set! events (cons 'left events)) (car #f)))
                       (fixnum? (begin (set! events (cons 'right events)) 7))))))
       (list result (reverse events))) (returned (contract (left))))
    (repeat-fixnum-zero-callback
     (let ([calls 0])
       (define (produce) (set! calls (add1 calls)) (values))
       (define result
         (observe-single-result
          (lambda () (runtime-apply (lambda (produce) (boolean=? (fixnum? (produce)) (fixnum? (produce)))) (list produce)))))
       (list result calls)) (returned (arity 1)))
    (repeat-fixnum-many-callback
     (let ([calls 0])
       (define (produce) (set! calls (add1 calls)) (values 7 #f))
       (define result
         (observe-single-result
          (lambda () (runtime-apply (lambda (produce) (boolean=? (fixnum? (produce)) (fixnum? (produce)))) (list produce)))))
       (list result calls)) (returned (arity 1)))
    (repeat-fixnum-shadow
     (let ([calls 0])
       (define (fixnum? x) (set! calls (add1 calls)) (= calls 1))
       (define result (boolean=? (fixnum? 7) (fixnum? 7)))
       (list result calls)) (returned (#f 2)))
    (repeat-fixnum-shadow-truthy
     (let ([calls 0])
       (define (fixnum? x) (set! calls (add1 calls)) 'truthy)
       (define result (observe-single-result (lambda () (boolean=? (fixnum? 7) (fixnum? 7)))))
       (list result calls)) (returned (contract 2)))
    (repeat-fixnum-shadow-many
     (let ([calls 0])
       (define (fixnum? x) (set! calls (add1 calls)) (values 7 #f))
       (define result (observe-single-result (lambda () (boolean=? (fixnum? 7) (fixnum? 7)))))
       (list result calls)) (returned (arity 1)))
    (repeat-fixnum-self-read (letrec ([x (boolean=? (fixnum? x) (fixnum? x))]) x) contract)
    (repeat-fixnum-forward-read (letrec ([x (boolean=? (fixnum? later) (fixnum? later))] [later 7]) x) contract)
    (repeat-fixnum-conditional-self
     (letrec ([x (boolean=? (if #t (fixnum? x) #f) (if #t (fixnum? x) #f))]) x) contract)
    (repeat-fixnum-distinct-bindings
     (let ([left #f] [right 7]) (boolean=? (fixnum? left) (fixnum? right))) (returned #f))
    (repeat-fixnum-fresh-operands (boolean=? (fixnum? (box 7)) (fixnum? (box 7))) (returned #t))))

(define module-fixnum-repeatability-cases
  '((repeat-fixnum-renamed
     (runtime-apply (lambda (x) (boolean=? (renamed-fixnum? x) (renamed-fixnum? x))) (list 7)) (returned #t))
    (repeat-fixnum-renamed-effects
     (let ([calls 0])
       (define result (boolean=? (renamed-fixnum? (begin (set! calls (add1 calls)) (if (= calls 1) 7 #f)))
                                 (renamed-fixnum? (begin (set! calls (add1 calls)) (if (= calls 1) 7 #f)))))
       (list result calls)) (returned (#f 2)))
    (repeat-fixnum-renamed-zero (boolean=? (renamed-fixnum? (values)) (renamed-fixnum? (values))) arity)
    (repeat-fixnum-renamed-many (boolean=? (renamed-fixnum? (values 7 #f)) (renamed-fixnum? (values 7 #f))) arity)
    (repeat-fixnum-provider
     (let ([before repeat-provider:fixnum-calls])
       (define result (boolean=? (repeat-provider:fixnum? 7) (repeat-provider:fixnum? 7)))
       (list result (- repeat-provider:fixnum-calls before))) (returned (#f 2)))
    (repeat-fixnum-provider-three
     (let ([before repeat-provider:fixnum-calls])
       (define result
         (observe-single-result
          (lambda () (runtime-apply boolean=? (list (repeat-provider:fixnum? 7) (repeat-provider:fixnum? 7)
                                                   (repeat-provider:fixnum? 7))))))
       (list result (- repeat-provider:fixnum-calls before))) (returned (arity 3)))))
