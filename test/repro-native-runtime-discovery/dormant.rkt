#lang webracket/base

(define value 41)
(displayln (add1 value))
(module+ test
  (displayln (regexp-quote "a+b")))
