#lang webracket/base

(require racket/contract "shadow.rkt" (for-syntax racket/base))
(define-syntax (host-helper? stx)
  (datum->syntax stx (procedure? check-tail-contract)))
(define/contract (answer x) (-> integer? integer?) (+ x 2))
(displayln (host-helper?))
(displayln (answer 40))
(displayln (module-name-fixup 20 22))
