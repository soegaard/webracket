;; Adapted from Racket common/collatz.sch (see LICENSE-MIT.txt).

;; cycle-length : positive-integer? -> positive-integer?
;;   Count both endpoints, using exact division on the even branch.
(define (cycle-length n)
  (cond [(= n 1)  1]
        [(odd? n) (+ 1 (cycle-length (+ 1 (* 3 n))))]
        [(even? n) (+ 1 (cycle-length (/ n 2)))]))

;; collatz-div : positive-integer? -> (or/c #f positive-integer?)
;;   Visit each starting value below stop and return the last length.
(define (collatz-div stop)
  (let loop ([i 1] [v #f])
    (if (= i stop) v (loop (+ i 1) (cycle-length i)))))
