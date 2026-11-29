#lang webracket/base
(require (only-in webracket/primitives unsafe-ffi-primitive))
(with-handlers ([exn:fail:contract? (lambda (exn) (displayln (exn-message exn)))])
  (unsafe-ffi-primitive 'missing-ffi-binding))
