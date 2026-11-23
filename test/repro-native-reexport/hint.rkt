#lang webracket/base

(require racket/performance-hint)

(define-inline (answer x) (+ x 2))
(displayln (answer 40))
