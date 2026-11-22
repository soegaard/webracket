#lang racket/base

(require rackunit
         "no-stdlib-result-tree-support.rkt")

;; These fixtures deliberately compose providers. Keep them out of test-basics.
;; Each test case runs independently, so a provider failure does not hide others.
(for ([path (in-list '("test/test-regexp-provider-basics.rkt"
                      "test/test-regexp-errors.rkt"
                      "test/test-regexp-printing.rkt"))])
  (test-case (string-append "regexp provider: " path)
    (check-provider-result-tree path #:provider 'regexp)))

(for ([path (in-list '("test/test-format-errors.rkt"
                      "test/test-format-provider.rkt"
                      "test/test-format-regexp-provider.rkt"))])
  (test-case (string-append "format provider: " path)
    (check-provider-result-tree path #:provider 'io-format)))

(module+ main
  (void))
