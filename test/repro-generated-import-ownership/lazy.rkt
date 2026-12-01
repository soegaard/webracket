#lang webracket/base
(require (for-syntax racket/base racket/lazy-require))
(begin-for-syntax
  (lazy-require [racket/list (last)]))
(define-syntax (last-value stx)
  (datum->syntax stx (last '(1 2 3))))
(displayln (last-value))
