#lang webracket/base
;; Share the public components with the host-compatible mock backend.
(require "../mock-web-easy.rkt")

(with-class "x" (text "hello"))
