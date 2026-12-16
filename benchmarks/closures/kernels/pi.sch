;; Fixed-point iterations from the R7RS pi benchmark.

;; sq : integer? -> integer?
;;   Square a scaled integer without leaving exact arithmetic.
(define (sq n) (* n n))

;; root : natural? -> natural?
;;   Take the integer part of a square root.
(define (root n)
  (let-values ([(q r) (integer-sqrt/remainder n)]) q))

;; fourth-root : natural? -> natural?
;;   Take the integer part of a fourth root.
(define (fourth-root n) (root (root n)))

;; brent-salamin : positive-integer? -> integer?
;;   Iterate arithmetic and geometric means until they agree at this scale.
(define (brent-salamin one)
  (let loop ([a one] [b (root (quotient (sq one) 2))] [t (quotient one 4)] [x 1])
    (cond
      [(= a b) (quotient (sq (+ a b)) (* 4 t))]
      [else
       (define next (quotient (+ a b) 2))
       (loop next (root (* a b))
             (- t (quotient (* x (sq (- next a))) one))
             (* 2 x))])))

;; borwein2 : positive-integer? -> integer?
;;   Compute scaled pi by the quadratic Borwein iteration.
(define (borwein2 one)
  (define unit2 (sq one))
  (define sqrt2 (root (* 2 unit2)))
  (define fourth2 (fourth-root (* 2 (sq unit2))))
  (let loop ([x (quotient (* one (+ sqrt2 one)) (* 2 fourth2))]
             [y fourth2]
             [p (+ (* 2 one) sqrt2)])
    (define next (quotient (* p (+ x one)) (+ y one)))
    (cond
      [(= x one) next]
      [else
       (define r (root (* one x)))
       (loop (quotient (* one (+ x one)) (* 2 r))
             (quotient (* one (+ (* x y) unit2)) (* (+ y one) r))
             next)])))

;; borwein4 : positive-integer? -> integer?
;;   Compute scaled pi by the quartic Borwein iteration.
(define (borwein4 one)
  (define unit2 (sq one))
  (define unit4 (sq unit2))
  (define sqrt2 (root (* 2 unit2)))
  (let loop ([y (- sqrt2 one)] [a (- (* 6 one) (* 4 sqrt2))] [x 8])
    (cond
      [(zero? y) (quotient unit2 a)]
      [else
       (define r (fourth-root (- unit4 (sq (sq y)))))
       (define z (quotient (* one (- one r)) (+ one r)))
       (define factor (quotient (sq (quotient (sq (+ one z)) one)) one))
       (define correction (* x (* z (+ one (+ z (quotient (sq z) one))))))
       (loop z (quotient (- (* factor a) correction) one) (* 4 x))])))

;; pi-results : positive-integer? -> list?
;;   Return the quadratic estimate and the two signed differences.
(define (pi-results digits)
  (define one (expt 10 digits))
  (define bs (brent-salamin one))
  (define b2 (borwein2 one))
  (define b4 (borwein4 one))
  (list b2 (- bs b2) (- b4 b2)))
