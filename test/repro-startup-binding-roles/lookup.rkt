#lang webracket/base

;; Control: register one FFI lookup without loading the complete DOM provider.
(require (only-in webracket/private/ffi unsafe-ffi-primitive))
(define js-document (unsafe-ffi-primitive 'js-document))
(displayln (list 'lookup-startup-ok (procedure? js-document)))
