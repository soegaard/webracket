#lang racket/base

(provide reviewed-single-result-imports reviewed-single-result-cases)

(define reviewed-single-result-imports
  '((require (only-in webracket/primitives string-find))))

(define reviewed-single-result-cases
  '((reverse-trivial-let
     ((lambda (xs) (let ([x (reverse xs)]) x)) '(a b))
     (returned (b a)))
    (reverse-empty-trivial-let
     ((lambda (xs) (let ([x (reverse xs)]) x)) '())
     (returned ()))
    (string-find-trivial-let
     ((lambda (s needle) (let ([x (string-find s needle)]) x)) "aba" "a")
     (returned 0))
    (string-find-no-match-trivial-let
     ((lambda (s needle) (let ([x (string-find s needle)]) x)) "aba" "z")
     (returned #f))
    (reverse-trivial-let-contract
     ((lambda (xs) (let ([x (reverse xs)]) x)) '(a . b))
     contract)
    (string-find-trivial-let-haystack-contract
     ((lambda (s needle) (let ([x (string-find s needle)]) x)) #f "a")
     contract)
    (string-find-trivial-let-needle-contract
     ((lambda (s needle) (let ([x (string-find s needle)]) x)) "aba" #f)
     contract)
    (reverse-trivial-let-arity
     (let ([x (runtime-apply reverse '())]) x)
     arity)
    (string-find-trivial-let-arity
     (let ([x (runtime-apply string-find '("aba"))]) x)
     arity)
    (reverse-trivial-let-effects
     (let ([calls 0])
       (define result (let ([x (reverse (begin (set! calls (add1 calls)) '(a b)))]) x))
       (list result calls))
     (returned ((b a) 1)))
    (string-find-trivial-let-effects
     (let ([events '()])
       (define result
         (let ([x (string-find (begin (set! events (cons 'haystack events)) "aba")
                               (begin (set! events (cons 'needle events)) "b"))])
           x))
       (list result (reverse events)))
     (returned (1 (haystack needle))))
    (reverse-trivial-let-zero-operand-values
     (let ([x (reverse (values))]) x)
     arity)
    (reverse-trivial-let-multiple-operand-values
     (let ([x (reverse (values '(a) '(b)))]) x)
     arity)
    (string-find-trivial-let-zero-operand-values
     (let ([x (string-find "aba" (values))]) x)
     arity)
    (string-find-trivial-let-multiple-operand-values
     (let ([x (string-find (values "aba" "aca") "a")]) x)
     arity)
    (reverse-shadowed-result-count
     (let ([reverse (lambda (x) (values x x))])
       (let ([x (reverse '())]) x))
     arity)
    (string-find-shadowed-result-count
     (let ([string-find (lambda (s needle) (values s needle))])
       (let ([x (string-find "aba" "a")]) x))
     arity)))
