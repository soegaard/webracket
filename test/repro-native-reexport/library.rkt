#lang racket/base

(require (only-in '#%unsafe unsafe-car unsafe-assert-unreachable))
(provide answer (rename-out [unsafe-car first] [unsafe-assert-unreachable stop]))

;; answer : -> exact-integer?
;;   Supply an ordinary export beside supported and unsupported native aliases.
(define (answer) 42)
