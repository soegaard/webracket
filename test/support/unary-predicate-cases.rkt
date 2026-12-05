#lang racket/base

(require racket/list racket/match)

(provide unary-predicate-examples unary-predicate-names unary-predicate-alias
         unary-predicate-cases module-unary-predicate-cases)

;; The arguments and expected truth values are independent of the declarations.
(define unary-predicate-examples
  '((boolean? #f 0)
    (char? #\λ 955)
    (null? (quote ()) (cons 1 2))
    (void? (void) eof)
    (eof-object? eof (void))
    (pair? (cons 1 2) (quote ()))
    (string? (string #\a) (quote token))
    (bytes? (bytes 0 255) "ab")
    (symbol? (quote token) (quote #:token))
    (keyword? (quote #:token) (quote token))
    (vector? (vector) (box 7))
    (box? (box 7) (vector 7))
    (number? 2+3i (quote token))
    (real? +inf.0 2+3i)
    (rational? 1/2 +nan.0)
    (integer? -0.0 1.5)
    (exact-integer? 536870912 1.0)))

(define unary-predicate-names (map car unary-predicate-examples))

;; unary-predicate-alias : symbol? -> symbol?
;;   Name the core binding in fixtures that import it with a prefix or rename.
(define (unary-predicate-alias name)
  (string->symbol (format "unary:~a" name)))

;; unary-predicate-row : symbol? symbol? datum? datum? -> list?
;;   Pair an independently expected outcome with a labelled source expression.
(define (unary-predicate-row name context expression expected)
  (list (string->symbol (format "~a/~a" name context)) expression expected))

(define unary-predicate-cases
  (append
   (append-map
    (lambda (example)
      (match-define (list name yes no) example)
      (list
       (unary-predicate-row name 'true
         `(runtime-apply (lambda (x) (let ([r (,name x)]) r)) (list ,yes)) '(returned #t))
       (unary-predicate-row name 'false
         `(runtime-apply (lambda (x) (let ([r (,name x)]) r)) (list ,no)) '(returned #f))
       (unary-predicate-row name 'unused-recursive
         `(letrec ([unused (,name #f)]) 42) '(returned 42))
       (unary-predicate-row name 'initializer-effects
         `(let ([events '()])
            (define result
              (letrec ([unused (,name (begin (set! events '(operand)) #f))])
                (set! events (cons 'body events))
                42))
            (list result (reverse events))) '(returned (42 (operand body))))))
    unary-predicate-examples)
   '((pair?/operand-zero (let ([unused (pair? (values))]) 42) arity)
     (pair?/operand-many (let ([unused (pair? (values 1 2))]) 42) arity)
     (pair?/recursive-operand-zero (letrec ([unused (pair? (values))]) 42) arity)
     (pair?/recursive-operand-many (letrec ([unused (pair? (values 1 2))]) 42) arity)
     (pair?/recursive-binding-zero (letrec-values ([() (pair? #f)]) 42) arity)
     (pair?/recursive-binding-many (letrec-values ([(x y) (pair? #f)]) 42) arity)
     (pair?/recursive-forward (letrec ([unused (pair? later)] [later 7]) 42) contract)
     (pair?/recursive-self (letrec ([unused (pair? unused)]) 42) contract)
     (pair?/operand-error
      (let ([events '()])
        (define outcome
          (observe-single-result
           (lambda ()
             (let ([unused (pair? (begin (set! events '(operand)) (car #f)))])
               (set! events (cons 'body events))
               42))))
        (list outcome events)) (returned (contract (operand))))
     (pair?/shadowed-unused
      (let ([calls 0])
        (define (pair? x) (set! calls (add1 calls)) (values x x))
        (define result (begin (pair? #f) 42))
        (list result calls)) (returned (42 1)))
     (pair?/shadowed-binding
      (let ([pair? (lambda (x) (values x x))])
        (let ([unused (pair? #f)]) 42)) arity))))

(define module-unary-predicate-cases
  (append
   (for/list ([entry (in-list unary-predicate-examples)])
     (match-define (list name yes _) entry)
     (define alias (unary-predicate-alias name))
     (unary-predicate-row name 'renamed
       `(runtime-apply (lambda (x) (list (let ([r (,alias x)]) r)
                                       (let ([unused (,alias x)]) 42))) (list ,yes))
       '(returned (#t 42))))
   '((pair?/re-export (let ([r (unary-provider:core-pair? (cons 1 2))]) r) (returned #t))
     (pair?/foreign-binding
      (let ([before unary-provider:calls])
        (define result
          (observe-single-result
           (lambda () (let ([unused (unary-provider:pair? #f)]) 42))))
        (list result (- unary-provider:calls before))) (returned (arity 1))))))
