#lang webracket/base
(with-handlers ([exn:fail:contract? (lambda (e) (displayln (exn-message e)))])
  (for/list ([x #f]) x))
