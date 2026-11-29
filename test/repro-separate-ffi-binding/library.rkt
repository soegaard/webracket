#lang webracket/base
(require (only-in webracket/primitives unsafe-ffi-primitive))
(provide (rename-out [unsafe-ffi-primitive lookup]) answer)

(displayln "ffi-wrapper-init")
;; answer : -> exact-integer?
;;   Supply an implementation-only edit without changing exported bindings.
(define (answer) 41)
