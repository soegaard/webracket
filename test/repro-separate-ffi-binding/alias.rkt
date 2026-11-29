#lang webracket/base
(require (rename-in "library.rkt" [lookup renamed]))
(provide (rename-out [renamed lookup]) answer)
