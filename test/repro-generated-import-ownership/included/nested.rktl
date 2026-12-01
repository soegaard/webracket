(require (prefix-in nested: (lib "list.rkt" "racket"))
         (for-syntax racket/base racket/list))
(define-syntax (included-answer stx)
  (datum->syntax stx (last '(1 2 3))))
