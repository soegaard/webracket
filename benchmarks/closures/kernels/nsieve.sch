;; sieve : positive-integer? -> natural?
;;   Count primes below limit, crossing out multiples starting at twice each prime.
(define (sieve limit)
  (define flags (make-vector limit #t))
  (let loop ([i 2] [count 0])
    (cond
      [(>= i limit) count]
      [(vector-ref flags i)
       (let clear ([j (+ i i)])
         (when (< j limit)
           (vector-set! flags j #f)
           (clear (+ j i))))
       (loop (+ i 1) (+ count 1))]
      [else (loop (+ i 1) count)])))
