;; Adapted from Racket hash/remove.rkt, add+remove:eq (see LICENSE-MIT.txt).
;; add-remove : natural? -> hash?
;;   Insert and remove the same symbol in a persistent eq? table.
(define (add-remove n)
  (let loop ([ht (hasheq)] [i n])
    (if (zero? i)
        ht
        (loop (hash-remove (hash-set ht 'a i) 'a)
              (sub1 i)))))
