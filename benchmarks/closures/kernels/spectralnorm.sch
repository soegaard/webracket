;; spectral-norm : positive-integer? -> real?
;;   Estimate the largest singular value by power iteration on AᵀA.
(define (spectral-norm n)
  (define u (make-vector n 1.0))
  (define v (make-vector n 0.0))
  (define tmp (make-vector n 0.0))
  ;; entry : natural? natural? -> real?
  ;;   Compute one entry of the implicit matrix.
  (define (entry i j)
    (define s (+ i j))
    (/ 1.0 (+ (* 0.5 s (+ s 1)) i 1)))
  ;; multiply! : procedure? vector? vector? -> void?
  ;;   Apply a matrix given its entry function.
  (define (multiply! at src dst)
    (do ([i 0 (+ i 1)]) ((= i n))
      (vector-set! dst i
                   (let row ([j 0] [sum 0.0])
                     (if (= j n)
                         sum
                         (row (+ j 1) (+ sum (* (at i j) (vector-ref src j)))))))))
  ;; power! : vector? vector? -> void?
  ;;   Use the same scratch vector for every forward and transposed product.
  (define (power! src dst)
    (multiply! entry src tmp)
    (multiply! (lambda (i j) (entry j i)) tmp dst))
  (do ([k 0 (+ k 1)]) ((= k 10))
    (power! u v)
    (power! v u))
  (let dot ([i 0] [uv 0.0] [vv 0.0])
    (if (= i n)
        (sqrt (/ uv vv))
        (let ([x (vector-ref u i)] [y (vector-ref v i)])
          (dot (+ i 1) (+ uv (* x y)) (+ vv (* y y)))))))
