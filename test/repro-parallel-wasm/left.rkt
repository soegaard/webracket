#lang webracket/base
(require "shared.rkt")
(provide left shared)
;; left : -> exact-integer?
;;   Read a live value supplied by the diamond's shared dependency.
(define (left) (answer))
(js-log "left-init")
