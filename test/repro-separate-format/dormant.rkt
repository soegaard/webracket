#lang webracket/base
(displayln 42)
(module+ test
  (require rackunit)
  (check-equal? (format "~x" 255) "ff")
  (error 'dormant "must not run"))
