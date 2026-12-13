;; sparse-operator : positive-integer? -> procedure?
;;   Store a block diagonal matrix of 16×16 lower triangles in compressed
;;   sparse row format. Each block contains 136 nonzero entries.
(define (sparse-operator blocks)
  (define n (* 16 blocks))
  (define starts (make-vector (+ n 1) 0))
  (define columns (make-vector (* 136 blocks)))
  (define weights (make-vector (* 136 blocks)))
  (do ([row 0 (+ row 1)]) ((= row n))
    (let* ([start (vector-ref starts row)]
           [width (+ 1 (modulo row 16))]
           [base (- (+ row 1) width)])
      (do ([k 0 (+ k 1)]) ((= k width))
        (vector-set! columns (+ start k) (+ base k))
        (vector-set! weights (+ start k) (* 0.5 (+ k 1))))
      (vector-set! starts (+ row 1) (+ start width))))
  (lambda (input)
    (let ([output (make-vector n)])
      (do ([row 0 (+ row 1)]) ((= row n) output)
        (let ([end (vector-ref starts (+ row 1))])
          (let dot ([i (vector-ref starts row)] [sum 0.0])
            (if (= i end)
                (vector-set! output row sum)
                (dot (+ i 1)
                     (+ sum (* (vector-ref weights i)
                               (vector-ref input (vector-ref columns i))))))))))))

;; sparse-mv : procedure? positive-integer? -> boolean?
;;   Multiply a ramp by the operator. Check every row against the sums
;;   of k and k² for k from 1 to the row width, without reading the matrix.
(define (sparse-mv multiply n)
  (define input (make-vector n))
  (do ([i 0 (+ i 1)]) ((= i n)) (vector-set! input i (+ i 1.0)))
  (let ([output (multiply input)])
    (let check ([row 0])
      (or (= row n)
          (let* ([w (+ 1 (modulo row 16))]
                 [base (- (+ row 1) w)]
                 [sum (quotient (* w (+ w 1)) 2)]
                 [squares (quotient (* sum (+ (* 2 w) 1)) 3)])
            (and (= (* 2.0 (vector-ref output row)) (+ (* base sum) squares))
                 (check (+ row 1))))))))
