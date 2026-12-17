;; Adapted from Racket shootout/fibo.rkt (see LICENSE-MIT.txt).

;; fib : natural? -> positive-integer?
;;   Use two unit base cases and compute the smaller subtree first.
(define (fib n)
  (cond [(< n 2) 1]
        [else (+ (fib (- n 2)) (fib (- n 1)))]))
