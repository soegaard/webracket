;; fib : natural? -> natural?
;;   Compute Fibonacci numbers by direct recursion with exact arithmetic.
(define (fib n)
  (if (< n 2)
      n
      (+ (fib (- n 1)) (fib (- n 2)))))
