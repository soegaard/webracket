;; Adapted from Racket shootout/sieve.rkt (see LICENSE-MIT.txt).

;; sieve : natural? -> natural?
;;   Refill the same flag vector before each pass and return the last count.
(define (sieve n)
  (let ([count 0] [flags (make-vector 8192)])
    (let loop ([iter n])
      (if (> iter 0)
          (begin
            (do ([i 0 (+ i 1)]) ((>= i 8192)) (vector-set! flags i #t))
            (set! count 0)
            (do ([i 2 (+ 1 i)]) ((>= i 8192))
              (if (vector-ref flags i)
                  (begin
                    (do ([k (+ i i) (+ k i)]) ((>= k 8192))
                      (vector-set! flags k #f))
                    (set! count (+ 1 count)))
                  #t))
            (loop (- iter 1)))
          #t))
    count))
