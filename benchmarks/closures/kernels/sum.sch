;; sum : natural? -> natural?
;;   Accumulate the integers from n down through zero in a tail loop.
(define (sum n)
  (let loop ([i n] [total 0])
    (if (< i 0)
        total
        (loop (- i 1) (+ i total)))))
