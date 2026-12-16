;; Binary splitting from the R7RS Chudnovsky benchmark.
(define ch-cube (expt 640320 3))

;; split-series : natural? positive-integer? -> list?
;;   Combine the products and weighted sum for terms a+1 through b.
(define (split-series a b)
  (cond
    [(= (- b a) 1)
     (define g (* (- (* 6 b) 5) (- (* 2 b) 1) (- (* 6 b) 1)))
     (list g
           (quotient (* ch-cube (expt b 3)) 24)
           (* (expt -1 b) g (+ (* 545140134 b) 13591409)))]
    [else
     (define mid (quotient (+ a b) 2))
     (define left (split-series a mid))
     (define right (split-series mid b))
     (list (* (car left) (car right))
           (* (cadr left) (cadr right))
           (+ (* (caddr left) (cadr right)) (* (caddr right) (car left))))]))

;; chudnovsky : positive-integer? -> integer?
;;   Compute pi truncated to digits decimal places with two extra terms.
(define (chudnovsky digits)
  (define terms (+ 2 (quotient digits 14)))
  (define-values (root remainder) (integer-sqrt/remainder (* 640320 (expt 100 digits))))
  (define parts (split-series 0 terms))
  (define p (cadr parts))
  (quotient (* p 640320 root) (* 12 (+ (caddr parts) (* p 13591409)))))
