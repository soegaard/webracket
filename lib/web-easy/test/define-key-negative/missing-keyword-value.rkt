#lang webracket/base
(require webracket/define-key)

(define/key (bad-missing x #:a [a 1])
  (+ x a))

(bad-missing 1 #:a)
