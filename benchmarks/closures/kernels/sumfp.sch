;; sumfp : flonum? -> flonum?
;;   Use the same countdown as sum with flonum induction and accumulation.
(define (sumfp n)
  (let loop ([i n] [total 0.0])
    (if (< i 0.0)
        total
        (loop (- i 1.0) (+ i total)))))
