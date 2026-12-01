#lang webracket/base
(require racket/list racket/include (for-syntax racket/base))
(begin-for-syntax
  (define (skip-language src in)
    (read-line in)
    (read-syntax src in)))
(include/reader "included/reader-body.rktl" skip-language)
(displayln (reader-answer))
