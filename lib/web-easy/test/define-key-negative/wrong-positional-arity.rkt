#lang webracket/base
(require webracket/define-key)

(define/key (bad-arity x y #:a [a 1])
  (+ x y a))

(bad-arity 1)
