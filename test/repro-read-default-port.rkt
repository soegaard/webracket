#lang webracket/base
(require (only-in webracket/primitives read))

(displayln (procedure-arity read))
(parameterize ([current-input-port (open-input-string "17")])
  (displayln (read)))
