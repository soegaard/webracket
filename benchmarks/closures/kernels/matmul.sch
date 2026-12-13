;; make-matrix : integer? procedure? -> vector?
;;   Fill row-major storage from a function of row and column.
(define (make-matrix n entry)
  (let ([v (make-vector (* n n))])
    (do ([i 0 (+ i 1)]) ((= i n) v)
      (do ([j 0 (+ j 1)]) ((= j n))
        (vector-set! v (+ (* i n) j) (entry i j))))))

;; dot : vector? vector? integer? integer? integer? -> flonum?
;;   Multiply a contiguous row by a strided column.
(define (dot a b n i j)
  (let ([row (* i n)])
    (let loop ([k 0] [sum 0.0])
      (if (= k n)
          sum
          (loop (+ k 1)
                (+ sum (* (vector-ref a (+ row k))
                          (vector-ref b (+ (* k n) j)))))))))

;; check-product : positive-integer? -> boolean?
;;   Check every entry using the closed form for sum_k (i-k)(k+j)/32.
;;   At n = 32 all intermediate values are exactly representable in binary64.
(define (check-product n)
  (let* ([a (make-matrix n (lambda (i k) (* 0.125 (+ 0.0 (- i k)))))]
         [b (make-matrix n (lambda (k j) (* 0.25 (+ 0.0 (+ k j)))))]
         [c (make-matrix n (lambda (i j) (dot a b n i j)))]
         [sum-k (quotient (* n (- n 1)) 2)]
         [sum-kk (quotient (* n (- n 1) (- (* 2 n) 1)) 6)])
    (let rows ([i 0])
      (or (= i n)
          (let columns ([j 0])
            (if (= j n)
                (rows (+ i 1))
                (and (= (* 32.0 (vector-ref c (+ (* i n) j)))
                        (- (+ (* n i j) (* (- i j) sum-k)) sum-kk))
                     (columns (+ j 1)))))))))
