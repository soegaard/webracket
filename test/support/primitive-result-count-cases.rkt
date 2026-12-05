#lang racket/base

(require "unary-predicate-cases.rkt")

(provide result-count-cases module-result-count-cases counted-predicate-names
         predicate-result-count-cases module-predicate-result-count-cases)

(define counted-predicate-names (append '(not fixnum?) unary-predicate-names))

(define predicate-result-count-cases
  (for*/list ([name (in-list counted-predicate-names)] [bindings '(() (unused) (x y))])
    (define count (length bindings))
    (list (string->symbol (format "predicate-count-~a-~a" name count))
          `(letrec-values ([,bindings (,name #f)]) 42)
          (if (= count 1) '(returned 42) 'arity))))

(define module-predicate-result-count-cases
  '((predicate-count-renamed-one (letrec-values ([(x) (unary:pair? #f)]) 42) (returned 42))
    (predicate-count-renamed-two (letrec-values ([(x y) (unary:pair? #f)]) 42) arity)
    (predicate-count-foreign-two
     (let ([before unary-provider:calls])
       (define result (letrec-values ([(x y) (unary-provider:pair? #f)]) 42))
       (list result (- unary-provider:calls before))) (returned (42 1)))
    (predicate-count-foreign-one
     (let ([before unary-provider:calls])
       (define outcome
         (observe-single-result (lambda () (letrec-values ([(x) (unary-provider:pair? #f)]) 42))))
       (list outcome (- unary-provider:calls before))) (returned (arity 1)))))

;; Each row supplies a label, expression and independent expected outcome.
;; The containing suite provides observe-single-result and runtime-apply.
(define result-count-cases
  (append
   (for*/list ([arguments '(0 1 2 4)] [bindings '(0 1 2 4)])
     (define names (for/list ([i (in-range bindings)]) (string->symbol (format "unused~a" i))))
     (list (string->symbol (format "values-count-~a-bindings-~a" arguments bindings))
           `(letrec-values ([,names (values ,@(for/list ([i (in-range arguments)]) i))]) 42)
           (if (= arguments bindings) '(returned 42) 'arity)))
   '((values-count-nested-single (letrec ([unused (values (values 7))]) 42) (returned 42))
     (values-count-argument-zero (letrec ([unused (values (values))]) 42) arity)
     (values-count-argument-many (letrec ([unused (values (values 1 2))]) 42) arity)
     (values-count-forward-read (letrec ([unused (values later)] [later 1]) 42) contract)
     (values-count-self-read (letrec ([unused (values unused)]) 42) contract)
     (values-count-argument-error (letrec ([unused (values (car #f))]) 42) contract)
     (values-count-prefix
      (letrec-values ([(x y) (begin (values) (values 1 2 3) (values 4 5))]) 42) (returned 42))
     (values-count-begin0
      (letrec-values ([(x y) (begin0 (values 1 2) (values) (values 3 4 5))]) 42) (returned 42))
     (values-count-conditional-match
      (runtime-apply (lambda (test) (letrec-values ([(x y) (if test (values 1 2) (values 3))]) 42))
                     (list #t)) (returned 42))
     (values-count-conditional-mismatch
      (runtime-apply (lambda (test) (letrec-values ([(x y) (if test (values 1 2) (values 3))]) 42))
                     (list #f)) arity)
     (values-count-effects
      (let ([events '()])
        (define result
          (letrec-values ([(x y) (values (begin (set! events (cons 'first events)) 1)
                                        (begin (set! events (cons 'second events)) 2))])
            (set! events (cons 'body events)) 42))
        (list result (reverse events))) (returned (42 (first second body))))
     (values-count-error-order
      (let ([events '()])
        (define result
          (observe-single-result
           (lambda ()
             (letrec-values ([(x y) (values (begin (set! events (cons 'first events)) 1)
                                           (begin (set! events (cons 'error events)) (car #f)))]
                             [(later) (begin (set! events (cons 'later events)) 3)])
               (set! events (cons 'body events)) 42))))
        (list result (reverse events))) (returned (contract (first error))))
     (values-count-arity-order
      (let ([events '()])
        (define result
          (observe-single-result
           (lambda ()
             (letrec-values ([(x y) (values (begin (set! events (cons 'argument events)) 1))]
                             [(later) (begin (set! events (cons 'later events)) 3)])
               (set! events (cons 'body events)) 42))))
        (list result (reverse events))) (returned (arity (argument))))
     (values-count-begin0-order
      (let ([events '()])
        (define result
          (observe-single-result
           (lambda ()
             (letrec-values ([(x) (begin0 (values 1 2) (set! events (cons 'tail events)))])
               (set! events (cons 'body events)) 42))))
        (list result (reverse events))) (returned (arity (tail))))
     (values-count-output
      (let ([port (open-output-string)])
        (parameterize ([current-output-port port])
          (letrec-values ([(x y) (values (begin (display "a") 1) (begin (display "b") 2))])
            (display "c")))
        (map char->integer (string->list (get-output-string port)))) (returned (97 98 99)))
     (values-count-identity-order
      (let ([first (box 1)] [second (box 2)])
        (letrec-values ([(a b) (values first second)])
          (list (eq? a first) (eq? b second) (eq? a b)))) (returned (#t #t #f)))
     (values-count-shadow-match
      (let ([core-values values] [calls 0])
        (define (values . args) (set! calls (add1 calls)) (core-values 8 9))
        (letrec-values ([(x y) (values 1)]) (list x y calls))) (returned (8 9 1)))
     (values-count-shadow-mismatch
      (let ([core-values values] [calls 0])
        (define (values . args) (set! calls (add1 calls)) (core-values 8 9))
        (define result (observe-single-result (lambda () (letrec ([unused (values 1)]) 42))))
        (list result calls)) (returned (arity 1))))))

(define module-result-count-cases
  '((values-count-renamed-zero (letrec-values ([() (renamed-values)]) 42) (returned 42))
    (values-count-renamed-many (letrec-values ([(x y) (renamed-values 1 2)]) 42) (returned 42))
    (values-count-renamed-mismatch (letrec-values ([(x) (renamed-values 1 2)]) 42) arity)
    (values-count-foreign-match
     (let ([before count-provider:calls])
       (letrec-values ([(x y) (count-provider:values 1)])
         (list x y (- count-provider:calls before)))) (returned (left right 1)))
    (values-count-foreign-single-mismatch
     (let ([before count-provider:calls])
       (define result (observe-single-result (lambda () (letrec ([unused (count-provider:values 1)]) 42))))
       (list result (- count-provider:calls before))) (returned (arity 1)))
    (values-count-foreign-zero-mismatch
     (let ([before count-provider:calls])
       (define result (observe-single-result (lambda () (letrec-values ([() (count-provider:values)]) 42))))
       (list result (- count-provider:calls before))) (returned (arity 1)))))
