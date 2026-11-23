#lang racket/base

(require racket/list "../helper.rkt")
(provide sentinel)
(define sentinel answer)

;; Replaying the parent's relative import must use the same compiled helper.
(module+ test
  (displayln (ormap values (list #f 2))))
