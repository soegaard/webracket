#lang racket/base

(provide box-kind-predicate-cases module-box-kind-predicate-cases)

;; label-rows : symbol? list? -> list?
;;   Give shared scenarios distinct names for the two box predicates.
(define (label-rows predicate rows)
  (for/list ([row (in-list rows)])
    (cons (string->symbol (format "~a/~a" predicate (car row))) (cdr row))))

;; cases-for : symbol? boolean? boolean? -> list?
;;   Specify expected results independently of the compiler's metadata.
(define (cases-for predicate mutable-result immutable-result)
  (label-rows predicate
    `((repro (runtime-apply (lambda (x) (,predicate (box x))) '(seven)) (returned ,mutable-result))
      (false (,predicate (box #f)) (returned ,mutable-result))
      (empty (,predicate (box '())) (returned ,mutable-result))
      (mutable-content (,predicate (box (vector 1))) (returned ,mutable-result))
      (immutable-content (,predicate (box (box-immutable 1))) (returned ,mutable-result))
      (operand-zero (,predicate (box (values))) arity)
      (operand-many (,predicate (box (values 1 2))) arity)
      (constructor-zero (,predicate (runtime-apply box '())) arity)
      (constructor-many (,predicate (runtime-apply box '(1 2))) arity)
      (predicate-zero (runtime-apply ,predicate '()) arity)
      (predicate-many (runtime-apply ,predicate (list (box 1) (box 2))) arity)
      (effects
       (let ([events '()])
         (define result (,predicate (box (begin (set! events (cons 'operand events)) 7))))
         (set! events (cons 'after events))
         (list result (reverse events))) (returned (,mutable-result (operand after))))
      (operand-error
       (let ([events '()])
         (define result
           (observe-single-result
            (lambda ()
              (,predicate (box (begin (set! events (cons 'operand events)) (car #f))))
              (set! events (cons 'after events)))))
         (list result (reverse events))) (returned (contract (operand))))
      (unknown
       (let ([calls 0])
         (define (produce) (set! calls (add1 calls)) 7)
         (define result (runtime-apply (lambda (produce) (,predicate (box (produce)))) (list produce)))
         (list result calls)) (returned (,mutable-result 1)))
      (unknown-zero
       (let ([calls 0])
         (define (produce) (set! calls (add1 calls)) (values))
         (define result (observe-single-result
                         (lambda () (runtime-apply (lambda (produce) (,predicate (box (produce)))) (list produce)))))
         (list result calls)) (returned (arity 1)))
      (unknown-many
       (let ([calls 0])
         (define (produce) (set! calls (add1 calls)) (values 1 2))
         (define result (observe-single-result
                         (lambda () (runtime-apply (lambda (produce) (,predicate (box (produce)))) (list produce)))))
         (list result calls)) (returned (arity 1)))
      (output
       (let ([port (open-output-string)])
         (define result (parameterize ([current-output-port port]) (,predicate (box (begin (display "x") 7)))))
         (list result (map char->integer (string->list (get-output-string port))))) (returned (,mutable-result (120))))
      (self-read (letrec ([x (,predicate (box x))]) x) contract)
      (forward-read (letrec ([x (,predicate (box later))] [later 7]) x) contract)
      (unused-error (begin (,predicate (box (car #f))) 42) contract)
      (unused-many (begin (,predicate (box (values 1 2))) 42) arity)
      (outer-single-value (let ([result (,predicate (box (values)))]) result) arity)
      (shadow-vector (let ([box (lambda (x) (vector-immutable x))]) (,predicate (box 7))) (returned #f))
      (shadow-immutable (let ([box (lambda (x) (box-immutable x))]) (,predicate (box 7))) (returned ,immutable-result))
      (shadow-mutable (let ([box (lambda (x) (let ([b (box-immutable x)]) (box (unbox b))))]) (,predicate (box 7))) (returned ,mutable-result))
      (shadow-constructor-many (let ([box (lambda (x) (values x x))]) (,predicate (box 7))) arity)
      (shadow-predicate
       (let ([calls 0])
         (define (,predicate value) (set! calls (add1 calls)) (unbox value))
         (define result (,predicate (box 7)))
         (list result calls)) (returned (7 1)))
      (shadow-predicate-many
       (let ([,predicate (lambda (value) (values 1 2))]) (let ([result (,predicate (box 7))]) result)) arity)
      (shadow-predicate-tail-many
       (let ([,predicate (lambda (value) (values 1 2))]) (,predicate (box 7))) (returned 1 2))
      (immutable-constructor (,predicate (box-immutable 7)) (returned ,immutable-result))
      (quoted-box (,predicate '#&7) (returned ,immutable-result))
      (non-box (,predicate 7) (returned #f))
      (mutation
       (let ([a (box 7)] [b (box 7)])
         (set-box! a 8)
         (list (,predicate a) (,predicate b) (eq? a b) (unbox a) (unbox b)))
       (returned (,mutable-result ,mutable-result #f 8 7))))))

(define box-kind-predicate-cases
  (append (cases-for 'mutable-box? #t #f)
          (cases-for 'immutable-box? #f #t)))

;; module-cases-for : symbol? boolean? boolean? -> list?
;;   Exercise renamed core bindings and unrelated imported providers.
(define (module-cases-for predicate mutable-result immutable-result)
  (define renamed (string->symbol (format "renamed-~a" predicate)))
  (define foreign (string->symbol (format "box-kind-provider:~a" predicate)))
  (label-rows predicate
    `((renamed (,renamed (renamed-box 7)) (returned ,mutable-result))
      (renamed-constructor (,predicate (renamed-box 7)) (returned ,mutable-result))
      (renamed-predicate (,renamed (box 7)) (returned ,mutable-result))
      (renamed-zero (,renamed (renamed-box (values))) arity)
      (renamed-many (,renamed (renamed-box (values 1 2))) arity)
      (renamed-effects
       (let ([calls 0])
         (define result (,renamed (renamed-box (begin (set! calls (add1 calls)) 7))))
         (list result calls)) (returned (,mutable-result 1)))
      (foreign-many (,predicate (foreign:box 7)) arity)
      (provider-constructor
       (let ([before box-kind-provider:calls])
         (define result (,predicate (box-kind-provider:box 7)))
         (list result (- box-kind-provider:calls before))) (returned (,immutable-result 1)))
      (provider-predicate
       (let ([before box-kind-provider:calls])
         (define result (,foreign (box 7)))
         (list result (- box-kind-provider:calls before))) (returned (foreign-predicate 1))))))

(define module-box-kind-predicate-cases
  (append (module-cases-for 'mutable-box? #t #f)
          (module-cases-for 'immutable-box? #f #t)))
