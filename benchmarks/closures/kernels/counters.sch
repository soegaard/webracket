;; make-counter : integer? -> pair?
;;   Return independent read and update closures sharing one mutable binding.
(define (make-counter initial)
  (let ([value initial])
    (cons (lambda (delta) (set! value (+ value delta)))
          (lambda () value))))

;; counters : integer? -> integer?
;;   Retain the closures in a vector and update every counter before reading.
(define (counters n)
  (let ([v (make-vector n)])
    (do ([i 0 (+ i 1)]) ((= i n))
      (vector-set! v i (make-counter i)))
    (do ([i 0 (+ i 1)]) ((= i n))
      ((car (vector-ref v i)) (+ i 1)))
    (let sum ([i 0] [total 0])
      (if (= i n)
          total
          (sum (+ i 1) (+ total ((cdr (vector-ref v i)))))))))
