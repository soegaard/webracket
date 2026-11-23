#lang webracket/base
(require "lib/macros.rktl"
         (rename-in "lib/facade.rktl" [operator read-operator])
         "lib/lower.rktl")
(displayln (read-operator (lower "=")))
(displayln (text-operator "<"))
(displayln (let ([relation-operator (lambda (value) 'captured)])
             (text-operator ">")))
