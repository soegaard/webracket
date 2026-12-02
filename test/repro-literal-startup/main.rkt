#lang webracket/base

(require "constants.rkt")

(unless (and (= (length sample) 8)
             (eq? (car sample) 'alpha)
             (eq? (car (reverse sample)) 'theta)
             (eq? sample (get-sample))
             (eq? (cdr sample) (cdr (get-sample)))
             (= (length long-sample) 512)
             (= (list-ref long-sample 0) 0)
             (= (list-ref long-sample 127) 127)
             (= (list-ref long-sample 128) 128)
             (= (list-ref long-sample 511) 511)
             (eq? nested (get-nested))
             (eq? (vector-ref nested 0) (vector-ref (get-nested) 0))
             (equal? (unbox (vector-ref nested 1)) '(third fourth))
             (equal? (hash-ref (vector-ref nested 2) 'key) '(fifth sixth))
             (immutable? nested)
             (immutable? (vector-ref nested 1))
             (immutable? (vector-ref nested 2))
             (not (eq? (fresh-pair) (fresh-pair))))
  (error 'literal-startup "constant value, sharing, or mutability changed"))

;; User bindings with a literal-like name must keep ordinary initialization.
(define counter 0)
;; step : natural? -> natural?
;;   Require each effect to happen once and in source order.
(define (step n)
  (unless (= counter n) (error 'literal-startup "initialization order"))
  (set! counter (add1 counter))
  n)
(define _quote0 (cons (step 0) (step 1)))
(define-values (left right) (values (step 2) (step 3)))
(define-values () (begin (step 4) (values)))
(unless (and (= counter 5) (equal? _quote0 '(0 . 1)) (= left 2) (= right 3))
  (error 'literal-startup "ordinary initializers changed"))
(displayln (list 'literal-startup-ok version))
