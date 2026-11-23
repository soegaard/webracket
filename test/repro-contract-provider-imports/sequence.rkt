#lang webracket/base

(require racket/sequence)

(displayln (sequence->list (in-range 3)))
