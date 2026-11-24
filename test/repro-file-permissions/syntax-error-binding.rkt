#lang webracket/base
(require (only-in '#%kernel do-raise-syntax-error))
(displayln (procedure? do-raise-syntax-error))
