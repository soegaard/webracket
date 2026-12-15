;; solar-system : -> vector?
;;   Start each run with fresh Shootout positions, yearly velocities and masses.
(define (solar-system)
  (define solar-mass (* 4.0 3.141592653589793 3.141592653589793))
  ;; planet : real? real? real? real? real? real? real? -> vector?
  ;;   Pack position, velocity and mass in that order.
  (define (planet x y z vx vy vz mass)
    (vector x y z (* 365.24 vx) (* 365.24 vy) (* 365.24 vz) (* solar-mass mass)))
  (define sun (planet 0.0 0.0 0.0 0.0 0.0 0.0 1.0))
  (define bodies
    (vector sun
            (planet 4.841431442464721 -1.1603200440274284 -0.10362204447112311
                    0.001660076642744037 0.007699011184197404 -0.0000690460016972063
                    0.0009547919384243266)
            (planet 8.34336671824458 4.124798564124305 -0.4035234171143214
                    -0.002767425107268624 0.004998528012349172 2.30417297573763929e-5
                    0.0002858859806661308)
            (planet 12.894369562139131 -15.111151401698631 -0.22330757889265574
                    0.002964601375647616 0.0023784717395948095 -0.000029658956854023756
                    0.00004366244043351563)
            (planet 15.379697114850916 -25.919314609987964 0.17925877295037118
                    0.0026806777249038932 0.001628241700382423 -0.00009515922545197159
                    0.000051513890204661145)))
  ;; Set the Sun's velocity so that total momentum is zero.
  (do ([axis 3 (+ axis 1)]) ((= axis 6) bodies)
    (let loop ([i 1] [p 0.0])
      (if (= i (vector-length bodies))
          (vector-set! sun axis (/ (- 0.0 p) solar-mass))
          (let ([body (vector-ref bodies i)])
            (loop (+ i 1) (+ p (* (vector-ref body axis) (vector-ref body 6)))))))))

;; visit-pairs : vector? procedure? -> void?
;;   Supply each unordered pair and its separation to the visitor.
(define (visit-pairs bodies visit)
  (define n (vector-length bodies))
  (do ([i 0 (+ i 1)]) ((= i n))
    (do ([j (+ i 1) (+ j 1)]) ((= j n))
      (let* ([a (vector-ref bodies i)] [b (vector-ref bodies j)]
             [x (- (vector-ref a 0) (vector-ref b 0))]
             [y (- (vector-ref a 1) (vector-ref b 1))]
             [z (- (vector-ref a 2) (vector-ref b 2))])
        (visit a b (sqrt (+ (* x x) (* y y) (* z z))))))))

;; energy : vector? -> real?
;;   Sum kinetic energy and the gravitational potential of each pair.
(define (energy bodies)
  (define sum 0.0)
  (do ([i 0 (+ i 1)]) ((= i (vector-length bodies)))
    (let ([body (vector-ref bodies i)])
      (do ([k 3 (+ k 1)]) ((= k 6))
        (let ([v (vector-ref body k)])
          (set! sum (+ sum (* 0.5 (vector-ref body 6) v v)))))))
  (visit-pairs bodies
    (lambda (a b r)
      (set! sum (- sum (/ (* (vector-ref a 6) (vector-ref b 6)) r)))))
  sum)

;; advance! : vector? real? -> void?
;;   Apply equal and opposite impulses before advancing all positions.
(define (advance! bodies dt)
  (visit-pairs bodies
    (lambda (a b r)
      (define scale (/ dt (* r r r)))
      (do ([k 0 (+ k 1)]) ((= k 3))
        (let ([delta (* scale (- (vector-ref a k) (vector-ref b k)))]
              [v (+ k 3)])
          (vector-set! a v (- (vector-ref a v) (* delta (vector-ref b 6))))
          (vector-set! b v (+ (vector-ref b v) (* delta (vector-ref a 6))))))))
  (do ([i 0 (+ i 1)]) ((= i (vector-length bodies)))
    (let ([body (vector-ref bodies i)])
      (do ([k 0 (+ k 1)]) ((= k 3))
        (vector-set! body k (+ (vector-ref body k) (* dt (vector-ref body (+ k 3)))))))))

;; check-orbits : -> boolean?
;;   Check the two published energy values for 1,000 time steps.
(define (check-orbits)
  (define bodies (solar-system))
  (define start (energy bodies))
  (do ([i 0 (+ i 1)]) ((= i 1000))
    (advance! bodies 0.01))
  (and (< (abs (+ start 0.169075164)) 1e-9)
       (< (abs (+ (energy bodies) 0.169087605)) 1e-9)))
