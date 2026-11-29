#lang webracket/base
(require (only-in webracket/primitives external? [unsafe-ffi-primitive lookup]))

;; The same placeholder leaked through the primitives facade and renamed imports.
(define create-element (lookup 'js-create-element))
(displayln (external? (create-element "section")))
