;; Adapted from Racket shootout/random.rkt by Jens Axel Sogaard,
;; with output changes by Brent Fulgham (see LICENSE-MIT.txt).

;; random-sample : positive-integer? -> flonum?
;;   Restart the captured generator state on each invocation.
(define (random-sample n)
  (define IM 139968)
  (define IA   3877)
  (define IC  29573)
  (define gen_random
    (let ([LAST 42])
      (lambda (max)
        (set! LAST (modulo (+ (* LAST IA) IC) IM))
        (/ (* max LAST) IM))))
  (let loop ([iter n])
    (if (> iter 1)
        (begin (gen_random 100.0)
               (loop (- iter 1)))
        #t))
  (gen_random 100.0))
