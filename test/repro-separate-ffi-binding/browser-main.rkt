#lang webracket/base
(require "initializer.rkt"
         (prefix-in again: "initializer.rkt")
         "alias.rkt"
         (only-in webracket/primitives external?))
(displayln tag)
(displayln (equal? tag again:tag))
(displayln (external? ((lookup 'js-create-element) "section")))
(displayln (answer))
