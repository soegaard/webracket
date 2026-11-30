#lang webracket/base
(provide answer shared)
(define shared (box 'shared))
;; answer : -> exact-integer?
;;   Supply an implementation edit without changing the module interface.
(define (answer) 41)
(js-log "shared-init")
