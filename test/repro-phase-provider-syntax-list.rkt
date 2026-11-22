#lang webracket/base

(require (for-syntax racket/base racket/list))

(define-syntax (answer stx)
  (define n 0)
  (for-each (lambda (x) (set! n (+ n x))) (list 20 22))
  (datum->syntax stx n))

(displayln (answer))
