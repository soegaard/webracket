;; cycle-length : positive-integer? -> positive-integer?
;;   Count both endpoints of the Collatz sequence, as in Racket's collatz-q.
(define (cycle-length n)
  (cond
    [(= n 1)  1]
    [(odd? n) (+ 1 (cycle-length (+ (* 3 n) 1)))]
    [else     (+ 1 (cycle-length (quotient n 2)))]))

;; collatz : positive-integer? -> list?
;;   Sum all lengths and retain the first record holder and its length.
(define (collatz limit)
  (let loop ([i 1] [total 0] [start 0] [longest 0])
    (if (> i limit)
        (list total start longest)
        (let ([n (cycle-length i)])
          (if (> n longest)
              (loop (+ i 1) (+ total n) i n)
              (loop (+ i 1) (+ total n) start longest))))))
