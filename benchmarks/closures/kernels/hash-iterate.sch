;; Adapted from Racket hash/iterate.rkt, for-each:eq (see LICENSE-MIT.txt).
;; iterate-table : natural? natural? -> hash?
;;   Traverse the same immutable table repeatedly with the original callback.
(define (iterate-table j q)
  (let ([ht (for/hasheq ([i (in-range j)]) (values i i))])
    (for ([i (in-range q)])
      (hash-for-each ht (lambda (k v) 'ok)))
    ht))
