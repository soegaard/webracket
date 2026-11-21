#lang webracket/base
(require webracket/define-key)

(define/key (bad-unknown x #:a [a 1])
  (+ x a))

(bad-unknown 1 #:unknown 2)
