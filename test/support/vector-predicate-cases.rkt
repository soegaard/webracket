#lang racket/base

(provide vector-predicate-cases module-vector-predicate-cases)

;; label-rows : symbol? list? -> list?
;;   Keep each migrated predicate's scenarios independently identifiable.
(define (label-rows predicate rows)
  (for/list ([row (in-list rows)])
    (cons (string->symbol (format "~a/~a" predicate (car row))) (cdr row))))

;; failing-operands : symbol? -> list?
;;   Check that every failing operand prevents all subsequent evaluations.
(define (failing-operands predicate)
  (for*/list ([index '(0 1 2)] [failure '((zero (values) arity) (many (values 1 2) arity) (error (car #f) contract))])
    (define operands
      (for/list ([name '(a b c)] [i '(0 1 2)])
        `(begin (set! events (cons ',name events)) ,(if (= i index) (cadr failure) i))))
    (list (string->symbol (format "operand-~a-~a" index (car failure)))
          `(let ([events '()])
             (define result
               (observe-single-result
                (lambda ()
                  (,predicate (vector ,@operands))
                  (set! events (cons 'after events)))))
             (list result (reverse events)))
          `(returned (,(caddr failure) ,(for/list ([name '(a b c)] [i '(0 1 2)] #:when (<= i index)) name))))))

;; cases-for : symbol? boolean? boolean? -> list?
;;   Specify expected results independently of the metadata and compiler.
(define (cases-for predicate answer immutable-answer)
  (label-rows predicate
    (append
     `((repro (runtime-apply (lambda (x y) (,predicate (vector x y))) '(seven #f)) (returned ,answer))
       (empty (,predicate (vector)) (returned ,answer))
       (empty-indirect (,predicate (runtime-apply vector '())) (returned ,answer))
       (one (,predicate (vector #f)) (returned ,answer))
       (many (,predicate (vector 0 1 2 3 4 5)) (returned ,answer))
       (many-indirect (,predicate (runtime-apply vector '(0 1 2 3 4 5))) (returned ,answer))
       (contents (,predicate (vector (box 7) '#(1) '() (void))) (returned ,answer))
       (predicate-zero (runtime-apply ,predicate '()) arity)
       (predicate-many (runtime-apply ,predicate (list (vector 1) (vector 2))) arity)
       (effects
        (let ([events '()])
          (define result (,predicate (vector (begin (set! events (cons 'a events)) 7)
                                            (begin (set! events (cons 'b events)) 8)
                                            (begin (set! events (cons 'c events)) 9))))
          (set! events (cons 'after events))
          (list result (reverse events))) (returned (,answer (a b c after))))
       (unknown
        (let ([calls 0])
          (define (produce) (set! calls (add1 calls)) calls)
          (define result (runtime-apply (lambda (produce) (,predicate (vector (produce) (produce) (produce)))) (list produce)))
          (list result calls)) (returned (,answer 3)))
       (unknown-zero
        (let ([calls 0])
          (define (produce) (set! calls (add1 calls)) (values))
          (define result (observe-single-result
                          (lambda () (runtime-apply (lambda (produce) (,predicate (vector 7 (produce) (produce)))) (list produce)))))
          (list result calls)) (returned (arity 1)))
       (unknown-many
        (let ([calls 0])
          (define (produce) (set! calls (add1 calls)) (values 1 2))
          (define result (observe-single-result
                          (lambda () (runtime-apply (lambda (produce) (,predicate (vector (produce) 7 (produce)))) (list produce)))))
          (list result calls)) (returned (arity 1)))
       (output
        (let ([port (open-output-string)])
          (define result (parameterize ([current-output-port port])
                           (,predicate (vector (begin (display "a") 7) (begin (display "b") 8)))))
          (list result (map char->integer (string->list (get-output-string port))))) (returned (,answer (97 98))))
       (self-read (letrec ([x (,predicate (vector 7 x))]) x) contract)
       (forward-read (letrec ([x (,predicate (vector later 7))] [later 8]) x) contract)
       (unused-error (begin (,predicate (vector 7 (car #f))) 42) contract)
       (unused-many (begin (,predicate (vector (values 1 2) 7)) 42) arity)
       (outer-single-value (let ([result (,predicate (vector 7 (values)))]) result) arity)
       (shadow-immutable
        (let ([vector (lambda args (apply vector-immutable args))]) (,predicate (vector 7 8))) (returned ,immutable-answer))
       (shadow-non-vector (let ([vector (lambda args (box args))]) (,predicate (vector 7))) (returned #f))
       (shadow-constructor-many (let ([vector (lambda args (values 1 2))]) (,predicate (vector 7))) arity)
       (shadow-predicate
        (let ([calls 0])
          (define (,predicate value) (set! calls (add1 calls)) (vector-ref value 0))
          (define result (,predicate (vector 7 8)))
          (list result calls)) (returned (7 1)))
       (shadow-predicate-many
        (let ([,predicate (lambda (value) (values 1 2))]) (let ([result (,predicate (vector 7))]) result)) arity)
       (shadow-predicate-tail-many
        (let ([,predicate (lambda (value) (values 1 2))]) (,predicate (vector 7))) (returned 1 2))
       (immutable-constructor (,predicate (vector-immutable 7 8)) (returned ,immutable-answer))
       (quoted-vector (,predicate '#(7 8)) (returned ,immutable-answer))
       (non-vector (,predicate 7) (returned #f))
       (retained-contents
        (let* ([content (box 7)] [v (vector content)])
          (set-box! content 8)
          (list (,predicate v) (eq? content (vector-ref v 0)) (unbox (vector-ref v 0)))) (returned (,answer #t 8)))
       (mutation
        (let ([a (vector 7)] [b (vector 7)])
          (vector-set! a 0 8)
          (list (,predicate a) (,predicate b) (eq? a b) (vector-ref a 0) (vector-ref b 0)))
        (returned (,answer ,answer #f 8 7))))
     (failing-operands predicate))))

(define vector-predicate-cases
  (append (cases-for 'vector? #t #t) (cases-for 'immutable? #f #t)
          (cases-for 'mutable-vector? #t #f) (cases-for 'immutable-vector? #f #t)))

;; module-cases-for : symbol? boolean? boolean? -> list?
;;   Check renames and unrelated imports, including zero and multiple operands.
(define (module-cases-for predicate answer immutable-answer)
  (define renamed (string->symbol (format "renamed-~a" predicate)))
  (define foreign (string->symbol (format "vector-provider:~a" predicate)))
  (label-rows predicate
    `((renamed (,renamed (renamed-vector 7 8)) (returned ,answer))
      (renamed-empty (,renamed (renamed-vector)) (returned ,answer))
      (renamed-many (,renamed (renamed-vector 0 1 2 3 4 5)) (returned ,answer))
      (renamed-constructor (,predicate (renamed-vector 7 8)) (returned ,answer))
      (renamed-predicate (,renamed (vector 7 8)) (returned ,answer))
      (renamed-zero-value (,renamed (renamed-vector 7 (values))) arity)
      (renamed-many-values (,renamed (renamed-vector (values 1 2) 7)) arity)
      (renamed-effects
       (let ([events '()])
         (define result (,renamed (renamed-vector (begin (set! events (cons 'a events)) 7)
                                                (begin (set! events (cons 'b events)) 8))))
         (list result (reverse events))) (returned (,answer (a b))))
      (provider-constructor
       (let ([before vector-provider:calls])
         (define result (,predicate (vector-provider:vector 7 8)))
         (list result (- vector-provider:calls before))) (returned (,immutable-answer 1)))
      (provider-predicate
       (let ([before vector-provider:calls])
         (define result (,foreign (vector 7 8)))
         (list result (- vector-provider:calls before))) (returned (foreign-predicate 1))))))

(define module-vector-predicate-cases
  (append (module-cases-for 'vector? #t #t) (module-cases-for 'immutable? #f #t)
          (module-cases-for 'mutable-vector? #t #f) (module-cases-for 'immutable-vector? #f #t)))
