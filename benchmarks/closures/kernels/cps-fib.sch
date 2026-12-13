;; cps-fib : natural? -> natural?
;;   Pass the second recursive call and the addition as explicit continuations.
(define (cps-fib n)
  ;; fib : natural? procedure? -> natural?
  ;;   Deliver each Fibonacci number to its waiting caller in tail position.
  (define (fib i k)
    (if (< i 2)
        (k i)
        (fib (- i 1)
             (lambda (a)
               (fib (- i 2) (lambda (b) (k (+ a b))))))))
  (fib n (lambda (x) x)))
