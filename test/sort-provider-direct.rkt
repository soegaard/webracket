#lang racket/base

(require racket/list)
(provide sort-direct)

;; sort-direct : list? procedure? -> list?
;;   Reproduce a public sort call from an imported native Racket module.
(define (sort-direct xs less-than?)
  (sort xs less-than?))
