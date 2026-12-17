;; Adapted from Racket shootout/ary.rkt (see LICENSE-MIT.txt).

;; ary : exact-positive-integer? -> list?
;;   Accumulate the source vector backwards 1,000 times and return both ends.
(define (ary n)
  (let* ((x (make-vector n 0))
         (y (make-vector n 0))
         (last (- n 1)))
    (do ((i 0 (+ i 1)))
        ((= i n))
      (vector-set! x i (+ i 1)))
    (do ((k 0 (+ k 1)))
        ((= k 1000))
      (do ((i last (- i 1)))
          ((< i 0))
        (vector-set! y i (+ (vector-ref x i) (vector-ref y i)))))
    (list (vector-ref y 0) (vector-ref y last))))
