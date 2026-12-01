#lang racket/base
(begin
  (require (prefix-in reader: racket/list)
           (for-syntax racket/base racket/list))
  (define-syntax (reader-answer stx)
    (datum->syntax stx (last '(1 2 3)))))
