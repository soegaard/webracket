;; integers-from : integer? -> pair?
;;   Represent an infinite stream as a head and a thunk computing the tail.
(define (integers-from n)
  (cons n (lambda () (integers-from (+ n 1)))))

;; without-multiples : integer? pair? -> pair?
;;   Skip divisible heads now and retain the filter for the next demand.
(define (without-multiples p stream)
  (if (= (remainder (car stream) p) 0)
      (without-multiples p ((cdr stream)))
      (cons (car stream)
            (lambda () (without-multiples p ((cdr stream)))))))

;; prime-prefix : positive-integer? -> list?
;;   Add one filter per prime and return the final prime and the prefix sum.
(define (prime-prefix count)
  (let sieve ([left count] [stream (integers-from 2)] [sum 0])
    (let ([p (car stream)])
      (if (= left 1)
          (list p (+ sum p))
          (sieve (- left 1) (without-multiples p ((cdr stream))) (+ sum p))))))
