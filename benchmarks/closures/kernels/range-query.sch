;; rectangle : integer? integer? integer? integer? -> procedure?
;;   Retain the four bounds in a binary point predicate.
(define (rectangle left right bottom top)
  (lambda (x y)
    (and (<= left x) (<= x right) (<= bottom y) (<= y top))))

;; rectangle-index : -> vector?
;;   Build a predicate for every ordered pair of corners on an 8×8 grid.
(define (rectangle-index)
  (let ([index (make-vector 4096)])
    (do ([i 0 (+ i 1)]) ((= i 4096) index)
      (let ([x1 (modulo i 8)] [y1 (modulo (quotient i 8) 8)]
            [x2 (modulo (quotient i 64) 8)] [y2 (quotient i 512)])
        (vector-set! index i
                     (rectangle (min x1 x2) (max x1 x2) (min y1 y2) (max y1 y2)))))))

;; range-query : -> boolean?
;;   Count covering rectangles for each point and check the two axes independently.
(define (range-query)
  ;; spans : integer? -> integer?
  ;;   Count ordered endpoint pairs spanning x, counting (x,x) only once.
  (define (spans x) (- (* 2 (+ x 1) (- 8 x)) 1))
  (let ([index (rectangle-index)])
    (let points ([p 0])
      (or (= p 64)
          (let ([x (modulo p 8)] [y (quotient p 8)])
            (let count ([i 0] [hits 0])
              (if (= i 4096)
                  (and (= hits (* (spans x) (spans y)))
                       (points (+ p 1)))
                  (count (+ i 1) (if ((vector-ref index i) x y) (+ hits 1) hits)))))))))
