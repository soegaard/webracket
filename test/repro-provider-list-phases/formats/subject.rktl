#lang racket/base

(require racket/list)
(provide sentinel)
(define sentinel (andmap negative? '(-1 -2)))

;; test-case expands through the native syntax/contract runtime submodule.
(module+ test
  (require rackunit)
  (test-case "dormant predicate"
    (define origins '("old"))
    (define fresh '("new"))
    (check-false (ormap (lambda (id) (member id origins string=?)) fresh))))
