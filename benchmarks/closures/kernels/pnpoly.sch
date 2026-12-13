;; The R7RS pnpoly polygon and probes. Each coordinate pair uses the same index.
(define xs '#(0.0 1.0 1.0 0.0 0.0 1.0 -0.5 -1.0 -1.0 -2.0
              -2.5 -2.0 -1.5 -0.5 1.0 1.0 0.0 -0.5 -1.0 -0.5))
(define ys '#(0.0 0.0 1.0 1.0 2.0 3.0 2.0 3.0 0.0 -0.5
              -1.0 -1.5 -2.0 -2.0 -1.5 -1.0 -0.5 -1.0 -1.0 -0.5))
(define px '#(0.5 0.5 -0.5 0.75 0.0 -0.5 -1.0 -1.5 -2.25 0.5 0.5 -0.5))
(define py '#(0.5 1.5 1.5 2.25 2.01 2.5 -0.5 0.5 -1.0 -0.25 -1.25 -2.5))

;; inside? : vector? vector? flonum? flonum? -> boolean?
;;   Toggle parity at crossings of the horizontal ray to the right of (x,y).
(define (inside? vx vy x y)
  (let edges ([i 0] [j (- (vector-length vx) 1)] [odd? #f])
    (if (= i (vector-length vx))
        odd?
        (let ([yi (vector-ref vy i)] [yj (vector-ref vy j)])
          (if (and (not (eq? (> yi y) (> yj y)))
                   (let ([xi (vector-ref vx i)] [xj (vector-ref vx j)])
                     (< x (+ xi (/ (* (- xj xi) (- y yi)) (- yj yi))))))
              (edges (+ i 1) i (not odd?))
              (edges (+ i 1) i odd?))))))

;; pnpoly : -> integer?
;;   Encode every classification in input order, first probe in the high bit.
(define (pnpoly)
  (let probes ([i 0] [bits 0])
    (if (= i (vector-length px))
        bits
        (probes (+ i 1)
                (+ (* 2 bits) (if (inside? xs ys (vector-ref px i) (vector-ref py i)) 1 0))))))
