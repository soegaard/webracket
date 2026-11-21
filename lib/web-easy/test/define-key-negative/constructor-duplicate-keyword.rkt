#lang webracket/base
;; Share the public components with the host-compatible mock backend.
(require "../mock-web-easy.rkt")

(choice '("a" "b")
        "a"
        (lambda (_v) (void))
        #:id "choice-a"
        #:id "choice-b")
