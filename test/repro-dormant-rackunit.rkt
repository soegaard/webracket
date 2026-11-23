#lang webracket/base

(displayln 42)

;; Expanding this submodule needs RackUnit; running its parent does not.
(module+ test
  (require rackunit)
  (check-equal? 1 1))
