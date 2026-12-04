#lang racket/base

(provide box-immutable-predicate-cases module-box-immutable-predicate-cases)

;; label-rows : symbol? list? -> list?
;;   Keep every fold's observations independently identifiable.
(define (label-rows predicate rows)
  (for/list ([row (in-list rows)])
    (cons (string->symbol (format "~a/~a" predicate (car row))) (cdr row))))

;; cases-for : symbol? boolean? boolean? -> list?
;;   State expected behavior independently of primitive metadata.
(define (cases-for predicate answer mutable-answer)
  (label-rows predicate
    `((repro (runtime-apply (lambda (x) (,predicate (box-immutable x))) '(seven)) (returned ,answer))
      (false (,predicate (box-immutable #f)) (returned ,answer))
      (empty (,predicate (box-immutable '())) (returned ,answer))
      (mutable-content (,predicate (box-immutable (vector 1))) (returned ,answer))
      (operand-zero (,predicate (box-immutable (values))) arity)
      (operand-many (,predicate (box-immutable (values 1 2))) arity)
      (constructor-zero (,predicate (runtime-apply box-immutable '())) arity)
      (constructor-many (,predicate (runtime-apply box-immutable '(1 2))) arity)
      (predicate-zero (runtime-apply ,predicate '()) arity)
      (predicate-many (runtime-apply ,predicate (list (box-immutable 1) (box-immutable 2))) arity)
      (effects
       (let ([events '()])
         (define result (,predicate (box-immutable (begin (set! events (cons 'operand events)) 7))))
         (set! events (cons 'after events))
         (list result (reverse events))) (returned (,answer (operand after))))
      (operand-error
       (let ([events '()])
         (define result
           (observe-single-result
            (lambda ()
              (,predicate (box-immutable (begin (set! events (cons 'operand events)) (car #f))))
              (set! events (cons 'after events)))))
         (list result (reverse events))) (returned (contract (operand))))
      (unknown
       (let ([calls 0])
         (define (produce) (set! calls (add1 calls)) 7)
         (define result (runtime-apply (lambda (produce) (,predicate (box-immutable (produce)))) (list produce)))
         (list result calls)) (returned (,answer 1)))
      (unknown-zero
       (let ([calls 0])
         (define (produce) (set! calls (add1 calls)) (values))
         (define result (observe-single-result
                         (lambda () (runtime-apply (lambda (produce) (,predicate (box-immutable (produce)))) (list produce)))))
         (list result calls)) (returned (arity 1)))
      (unknown-many
       (let ([calls 0])
         (define (produce) (set! calls (add1 calls)) (values 1 2))
         (define result (observe-single-result
                         (lambda () (runtime-apply (lambda (produce) (,predicate (box-immutable (produce)))) (list produce)))))
         (list result calls)) (returned (arity 1)))
      (output
       (let ([port (open-output-string)])
         (define result (parameterize ([current-output-port port]) (,predicate (box-immutable (begin (display "x") 7)))))
         (list result (map char->integer (string->list (get-output-string port))))) (returned (,answer (120))))
      (self-read (letrec ([x (,predicate (box-immutable x))]) x) contract)
      (forward-read (letrec ([x (,predicate (box-immutable later))] [later 7]) x) contract)
      (unused-error (begin (,predicate (box-immutable (car #f))) 42) contract)
      (unused-many (begin (,predicate (box-immutable (values 1 2))) 42) arity)
      (outer-single-value (let ([result (,predicate (box-immutable (values)))]) result) arity)
      (shadow-mutable (let ([box-immutable box]) (,predicate (box-immutable 7))) (returned ,mutable-answer))
      (shadow-constructor-many (let ([box-immutable (lambda (x) (values x x))]) (,predicate (box-immutable 7))) arity)
      (shadow-predicate
       (let ([calls 0])
         (define (,predicate value) (set! calls (add1 calls)) (unbox value))
         (define result (,predicate (box-immutable 7)))
         (list result calls)) (returned (7 1)))
      (shadow-predicate-many
       (let ([,predicate (lambda (value) (values 1 2))]) (let ([result (,predicate (box-immutable 7))]) result)) arity)
      (shadow-predicate-tail-many
       (let ([,predicate (lambda (value) (values 1 2))]) (,predicate (box-immutable 7))) (returned 1 2))
      (mutable-constructor (,predicate (box 7)) (returned ,mutable-answer))
      (quoted-box (,predicate '#&7) (returned ,answer))
      (non-box (,predicate 7) (returned #f))
      (contents
       (let* ([content (vector 7)] [b (box-immutable content)])
         (vector-set! content 0 8)
         (list (,predicate b) (eq? content (unbox b)) (vector-ref (unbox b) 0))) (returned (,answer #t 8)))
      (mutation-rejected
       (let ([b (box-immutable 7)])
         (define result (observe-single-result (lambda () (set-box! b 8))))
         (list (,predicate b) result (unbox b))) (returned (,answer contract 7))))))

(define box-immutable-predicate-cases
  (append (cases-for 'box? #t #t) (cases-for 'immutable? #t #f)
          (cases-for 'mutable-box? #f #t) (cases-for 'immutable-box? #t #f)))

;; module-cases-for : symbol? boolean? boolean? -> list?
;;   Cover real renamed imports and unrelated provider-owned bindings.
(define (module-cases-for predicate answer mutable-answer)
  (define renamed (string->symbol (format "renamed-~a" predicate)))
  (define foreign (string->symbol (format "immutable-box-provider:~a" predicate)))
  (label-rows predicate
    `((renamed (,renamed (renamed-box-immutable 7)) (returned ,answer))
      (renamed-constructor (,predicate (renamed-box-immutable 7)) (returned ,answer))
      (renamed-predicate (,renamed (box-immutable 7)) (returned ,answer))
      (renamed-zero (,renamed (renamed-box-immutable (values))) arity)
      (renamed-many (,renamed (renamed-box-immutable (values 1 2))) arity)
      (renamed-effects
       (let ([calls 0])
         (define result (,renamed (renamed-box-immutable (begin (set! calls (add1 calls)) 7))))
         (list result calls)) (returned (,answer 1)))
      (provider-constructor
       (let ([before immutable-box-provider:calls])
         (define result (,predicate (immutable-box-provider:box-immutable 7)))
         (list result (- immutable-box-provider:calls before))) (returned (,mutable-answer 1)))
      (provider-predicate
       (let ([before immutable-box-provider:calls])
         (define result (,foreign (box-immutable 7)))
         (list result (- immutable-box-provider:calls before))) (returned (foreign-predicate 1))))))

(define module-box-immutable-predicate-cases
  (append (module-cases-for 'box? #t #t) (module-cases-for 'immutable? #t #f)
          (module-cases-for 'mutable-box? #f #t) (module-cases-for 'immutable-box? #t #f)))
