#lang webracket/base
(require racket/match)
(displayln (match '(1 2) [(list a b) (+ a b)]))
