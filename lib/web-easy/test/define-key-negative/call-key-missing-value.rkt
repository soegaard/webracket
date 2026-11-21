#lang webracket/base
(require webracket/define-key)

(define (id . xs)
  xs)

(call/key id 1 #:a)
