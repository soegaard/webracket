#lang racket/base
(require setup/cross-system "value.rkt"
         (for-syntax racket/base setup/dirs))
(provide answer host-ready?)
(displayln 'facade-init)
(define-syntax (host-ready? stx)
  (datum->syntax stx (procedure? get-installation-name)))
(module+ test
  (require rackunit)
  (displayln 'dormant-test-ran)
  (check-equal? (answer) 42))
