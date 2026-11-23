#lang racket/base
(provide format)
;; format : any/c -> any/c
;;   An ordinary user binding must retain its own module owner.
(define (format value) value)
