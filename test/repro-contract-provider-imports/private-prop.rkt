#lang webracket/base

(require (only-in racket/contract/private/prop
                 contract-struct-stronger? contract-struct-equivalent?
                 trust-me prop:any/c?))

(displayln (and (procedure? contract-struct-stronger?)
                (procedure? contract-struct-equivalent?)
                (symbol? trust-me)
                (not (eq? trust-me prop:any/c?))))
