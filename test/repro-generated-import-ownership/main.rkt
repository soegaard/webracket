#lang webracket/base
(require app/macros racket/match racket/list racket/include)
(include "included/body.rktl")
(provide answer)
(define (answer)
  (match '(1 2) [(list a b) (+ a b (- (included-answer) 3))]))
(require-payload)
(displayln (compute-last))
(displayln (answer))
