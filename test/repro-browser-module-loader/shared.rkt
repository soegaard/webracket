#lang racket/base
(provide bump)
(displayln "shared-init")
(define value (box 0))
;; bump : -> exact-integer?
;;   Observe one shared module instance across a diamond dependency graph.
(define (bump) (set-box! value (add1 (unbox value))) (unbox value))
