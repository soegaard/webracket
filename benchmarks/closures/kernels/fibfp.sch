;; fibfp : flonum? -> flonum?
;;   Use the same recursive tree as fib with flonum operands throughout.
(define (fibfp n)
  (if (< n 2.0)
      n
      (+ (fibfp (- n 1.0)) (fibfp (- n 2.0)))))
