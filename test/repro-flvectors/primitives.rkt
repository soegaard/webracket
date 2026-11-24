#lang webracket/base

(require racket/flonum)

(define values (flvector 1.0 -0.0 3.5))
(displayln (flvector-length values))
(flvector-set! values 2 7.0)
(displayln (list (flvector? values) (vector? values) (flvector-ref values 2)))
