#lang racket/base

;; An ordinary import also supplies phase-1 bindings. The predicate must
;; recognize the native delay transformer's own delayer structure type.
(require racket/private/promise
         (for-syntax racket/base))

(define-syntax (native-delay? stx)
  (datum->syntax stx (delayer? (syntax-local-value #'delay))))

(displayln (native-delay?))
(displayln (force (delay 42)))
