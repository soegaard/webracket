;; complex-escape : complex? -> natural?
;;   Use complex arithmetic for the recurrence with the same radius as mbrot.
(define (complex-escape c)
  (let loop ([z c] [steps 0])
    (let ([x (real-part z)] [y (imag-part z)])
      (if (or (= steps 64) (> (+ (* x x) (* y y)) 16.0))
          steps
          (loop (+ (* z z) c) (+ steps 1))))))

;; complex-mandelbrot : natural? -> natural?
;;   Check every point of the same grid as the two-real-coordinate kernel.
(define (complex-mandelbrot n)
  (let rows ([j 0] [sum 0])
    (if (= j n)
        sum
        (let columns ([i 0] [total sum])
          (if (= i n)
              (rows (+ j 1) total)
              (let* ([point (make-rectangular i j)]
                     [c (+ -1.0-0.5i (* point 0.005))])
                (columns (+ i 1) (+ total (complex-escape c)))))))))
