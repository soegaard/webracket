;; check-series : -> boolean?
;;   Accumulate the nine Shootout series in one loop and check all 10,000-term sums.
(define (check-series)
  ;; close? : real? real? -> boolean?
  ;;   Allow for rounding in the sums and the transcendental functions.
  (define (close? actual expected) (< (abs (- actual expected)) 1e-9))
  (let loop ([i 1] [sign 1.0]
             [geometric 0.0] [roots 0.0] [telescoping 0.0]
             [flint 0.0] [cookson 0.0] [harmonic 0.0]
             [zeta 0.0] [alternating 0.0] [gregory 0.0])
    (cond
      [(> i 10000)
       (and (close? geometric 3.0) (close? roots 198.54464544952376)
            (close? telescoping 0.9999000099990001)
            (close? flint 30.31451083301389) (close? cookson 42.994898135937994)
            (close? harmonic 9.787606036044382) (close? zeta 1.6448340718480599)
            (close? alternating 0.6930971830599453) (close? gregory 0.7853731633975108))]
      [else
       (define k (* 1.0 i))
       (define square (* k k))
       (define cube (* square k))
       (define s (sin k))
       (define c (cos k))
       (loop (+ i 1) (- sign)
             (+ geometric (expt (/ 2.0 3.0) (- k 1.0)))
             (+ roots (/ 1.0 (sqrt i)))
             (+ telescoping (/ 1.0 (* k (+ k 1.0))))
             (+ flint (/ 1.0 (* cube (* s s))))
             (+ cookson (/ 1.0 (* cube (* c c))))
             (+ harmonic (/ 1.0 k))
             (+ zeta (/ 1.0 square))
             (+ alternating (/ sign k))
             (+ gregory (/ sign (- (* 2.0 k) 1.0))))])))
