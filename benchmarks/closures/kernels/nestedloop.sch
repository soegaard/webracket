;; Two forms of Racket's six-deep nestedloop benchmark.

;; imperative-loops : positive-integer? -> natural?
;;   Count visits to the inner loop using a shared mutable accumulator.
(define (imperative-loops n)
  (define total 0)
  (do ([a n (- a 1)]) ((zero? a))
    (do ([b n (- b 1)]) ((zero? b))
      (do ([c n (- c 1)]) ((zero? c))
        (do ([d n (- d 1)]) ((zero? d))
          (do ([e n (- e 1)]) ((zero? e))
            (do ([f n (- f 1)]) ((zero? f))
              (set! total (+ total 1))))))))
  total)

;; functional-loops : positive-integer? -> natural?
;;   Pass the count through tail calls to enclosing loops.
(define (functional-loops n)
  (let outer ([a n] [total 0])
    (if (zero? a) total
        (let second ([b n] [total total])
          (if (zero? b) (outer (- a 1) total)
              (let third ([c n] [total total])
                (if (zero? c) (second (- b 1) total)
                    (let fourth ([d n] [total total])
                      (if (zero? d) (third (- c 1) total)
                          (let fifth ([e n] [total total])
                            (if (zero? e) (fourth (- d 1) total)
                                (let inner ([f n] [total total])
                                  (if (zero? f)
                                      (fifth (- e 1) total)
                                      (inner (- f 1) (+ total 1)))))))))))))))
