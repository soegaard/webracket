#lang webracket/base
(provide unsafe-ffi-primitive)

;; unsafe-ffi-primitive : symbol? -> procedure?
;;   A user's same-name binding must keep its own implementation.
(define (unsafe-ffi-primitive name) (lambda () name))
