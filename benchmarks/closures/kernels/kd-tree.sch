;; build-index : integer? integer? integer? integer? integer? -> procedure?
;;   Split the 8×8×8 cube along successive axes until each leaf is a cell.
(define (build-index width axis x0 y0 z0)
  (if (= width 1)
      (let ([id (+ (* 64 x0) (* 8 y0) z0)])
        (lambda (x y z) id))
      (let* ([half (quotient width 2)]
             [pivot (+ half (case axis [(0) x0] [(1) y0] [else z0]))]
             [next-axis (if (= axis 2) 0 (+ axis 1))]
             [next-width (if (= axis 2) half width)]
             [lo (build-index next-width next-axis x0 y0 z0)]
             [hi (build-index next-width next-axis
                              (if (= axis 0) pivot x0)
                              (if (= axis 1) pivot y0)
                              (if (= axis 2) pivot z0))])
        ;; Each interior procedure retains two children, an axis and a pivot.
        (lambda (x y z)
          (if (< (case axis [(0) x] [(1) y] [else z]) pivot)
              (lo x y z)
              (hi x y z))))))

;; check-index : -> boolean?
;;   Query all 512 cells of the 8×8×8 cube and check their row-major indices.
(define (check-index)
  (let ([lookup (build-index 8 0 0 0 0)])
    (let loop ([i 0])
      (or (= i 512)
          (and (= i (lookup (quotient i 64) (modulo (quotient i 8) 8) (modulo i 8)))
               (loop (+ i 1)))))))
