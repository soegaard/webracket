;; Adapted from Racket common/collatz-q.sch (see LICENSE-MIT.txt).

;; cycle-length : positive-integer? -> positive-integer?
;;   Count both endpoints, using quotient on the even branch.
(define (cycle-length n)
  (cond [(= n 1)  1]
        [(odd? n) (+ 1 (cycle-length (+ 1 (* 3 n))))]
        [(even? n) (+ 1 (cycle-length (quotient n 2)))]))

;; collatz-q : positive-integer? -> (or/c #f positive-integer?)
;;   Visit each starting value below stop and return the last length.
(define (collatz-q stop)
  (let loop ([i 1] [v #f])
    (if (= i stop) v (loop (+ i 1) (cycle-length i)))))
