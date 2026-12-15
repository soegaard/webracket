;; compose : integer? integer? integer? integer? integer? integer? integer? integer?
;;           -> (values integer? integer? integer? integer?)
;;   Multiply two linear fractional transformations and return the four coefficients.
(define (compose a b c d e f g h)
  (values (+ (* a e) (* b g)) (+ (* a f) (* b h))
          (+ (* c e) (* d g)) (+ (* c f) (* d h))))

;; pidigits : natural? -> list?
;;   Emit a digit when both endpoint estimates agree, otherwise refine the interval.
(define (pidigits n)
  (let loop ([k 1] [a 1] [b 0] [c 0] [d 1] [left n] [digits '()])
    ;; estimate : positive-integer? -> integer?
    ;;   Evaluate the current transformation at one endpoint.
    (define (estimate x) (quotient (+ (* a x) b) (+ (* c x) d)))
    (cond
      [(zero? left) (reverse digits)]
      [else
       (define y (estimate 3))
       (cond
         [(= y (estimate 4))
          (let-values ([(p q r s) (compose 10 (* -10 y) 0 1 a b c d)])
            (loop k p q r s (- left 1) (cons y digits)))]
         [else
          (define odd (+ (* 2 k) 1))
          (let-values ([(p q r s) (compose a b c d k (* 2 odd) 0 odd)])
            (loop (+ k 1) p q r s left digits))])])))
