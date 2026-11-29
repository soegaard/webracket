#lang webracket/base
(require (only-in webracket/unsafe/document js-create-element)
         (only-in webracket/primitives external?))

;; Original failure: this imported procedure was a compiled host placeholder.
(displayln (external? (js-create-element "main")))
