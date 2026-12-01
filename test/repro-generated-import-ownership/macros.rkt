#lang racket/base
(require (for-syntax racket/base racket/lazy-require))
(provide compute-last require-payload)
(begin-for-syntax
  (lazy-require [racket/list (last)]))
(define-syntax (compute-last stx)
  (datum->syntax stx (last '(1 2 3))))
;; A user template must retain its genuine runtime dependency and initializer.
(define-syntax-rule (require-payload)
  (begin (require app/payload) (displayln payload-value)))
