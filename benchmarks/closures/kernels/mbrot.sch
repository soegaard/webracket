;; escape-count : flonum? flonum? -> integer?
;;   Iterate z <- z² + c from c, stopping at radius four or 64 steps.
(define (escape-count real imag)
  (let iterate ([x real] [y imag] [steps 0])
    (let ([xx (* x x)] [yy (* y y)])
      (if (or (= steps 64) (> (+ xx yy) 16.0))
          steps
          (iterate (+ (- xx yy) real)
                   (+ (* 2.0 (* x y)) imag)
                   (+ steps 1))))))

;; mandelbrot : integer? -> integer?
;;   Sum the escape counts over the entire square, without a pixel buffer.
(define (mandelbrot n)
  (let rows ([j 0] [sum 0])
    (if (= j n)
        sum
        (let ([imag (+ -0.5 (* j 0.005))])
          (let columns ([i 0] [total sum])
            (if (= i n)
                (rows (+ j 1) total)
                (let ([real (+ -1.0 (* i 0.005))])
                  (columns (+ i 1) (+ total (escape-count real imag))))))))))
