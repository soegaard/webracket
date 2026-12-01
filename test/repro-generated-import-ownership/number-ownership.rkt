#lang webracket/base
(require (prefix-in kernel: racket/kernel)
         (prefix-in user: "number-user.rkt"))
(define convert kernel:string->number)
(displayln (list (string->number "42")
                 (kernel:string->number "42")
                 (convert "10" 16)
                 (user:string->number "42")))
