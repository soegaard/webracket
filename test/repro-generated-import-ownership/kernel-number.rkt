#lang webracket/base
(require (prefix-in kernel: racket/kernel))
(displayln (kernel:string->number "42"))
