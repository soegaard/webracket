;; moment-input : positive-integer? -> vector?
;;   Repeat the squares of 1 through 128 scaled by 1/128 in permuted order.
(define (moment-input n)
  (define xs (make-vector n))
  (do ([i 0 (+ i 1)]) ((= i n) xs)
    (let ([x (+ 1 (modulo (* 37 i) 128))])
      (vector-set! xs i (/ (* 1.0 x x) 128.0)))))

;; check-moments : vector? -> boolean?
;;   Reduce the same sample with different projections and check its statistics.
(define (check-moments xs)
  (define n (vector-length xs))
  ;; total : procedure? -> real?
  ;;   Apply a projection to each sample without building an intermediate vector.
  (define (total project)
    (let loop ([i 0] [sum 0.0])
      (if (= i n) sum (loop (+ i 1) (+ sum (project (vector-ref xs i)))))))
  (define mean (/ (total (lambda (x) x)) n))
  (define mad (/ (total (lambda (x) (abs (- x mean)))) n))
  (define variance
    (/ (total (lambda (x) (let ([d (- x mean)]) (* d d)))) (- n 1)))
  (define sd (sqrt variance))
  (define skew
    (/ (total (lambda (x) (let ([d (- x mean)]) (* d d d)))) (* n variance sd)))
  (define excess
    (- (/ (total (lambda (x) (let ([d (- x mean)]) (* d d d d))))
          (* n variance variance))
       3.0))
  (and (= mean 43.16796875)
       (= mad 33.088623046875)
       (= variance 1477.75)
       (< (abs (- sd 38.44151401805)) 1e-9)
       (< (abs (- skew 0.63450087377)) 1e-9)
       (< (abs (+ excess 0.862455704897)) 1e-9)))
