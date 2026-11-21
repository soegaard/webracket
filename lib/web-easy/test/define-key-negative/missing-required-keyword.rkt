#lang webracket/base
(require webracket/define-key)

(define/key (bad-required x #:k k)
  (+ x k))

(bad-required 1)
