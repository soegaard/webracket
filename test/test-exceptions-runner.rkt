#lang racket/base

(require rackunit
         "no-stdlib-result-tree-support.rkt")

;; This fixture includes legacy library helpers, so it requires --stdlib.
(test-case "test-exceptions with legacy stdlib has no false leaves"
  (check-legacy-stdlib-result-tree "test/test-exceptions.rkt"))

(module+ main
  (void))
