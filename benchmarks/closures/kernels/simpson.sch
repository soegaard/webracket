;; quadratic : flonum? flonum? flonum? -> procedure?
;;   Retain the three coefficients in a unary function.
(define (quadratic a b c)
  (lambda (x) (+ (* (+ (* a x) b) x) c)))

;; simpson-sum : procedure? positive-integer? -> flonum?
;;   Compute the weighted sum on [0,1] before division by 3n for even n.
(define (simpson-sum f n)
  (let ([step (/ 1.0 n)])
    (let loop ([i 1] [sum (+ (f 0.0) (f 1.0))])
      (if (= i n)
          sum
          (let ([weight (if (odd? i) 4.0 2.0)])
            (loop (+ i 1) (+ sum (* weight (f (* step i))))))))))

;; check-integrals : positive-integer? -> boolean?
;;   Test every coefficient triple in {1,2,3,4} against the exact integral.
(define (check-integrals n)
  (let ([fs (make-vector 64)])
    (do ([i 0 (+ i 1)]) ((= i 64))
      (vector-set! fs i (quadratic (+ 1.0 (quotient i 16))
                                   (+ 1.0 (modulo (quotient i 4) 4))
                                   (+ 1.0 (modulo i 4)))))
    (let check ([i 0])
      (or (= i 64)
          (let ([a (+ 1 (quotient i 16))]
                [b (+ 1 (modulo (quotient i 4) 4))]
                [c (+ 1 (modulo i 4))])
            (and (= (* 2.0 (simpson-sum (vector-ref fs i) n))
                    (* n (+ (* 2 a) (* 3 b) (* 6 c))))
                 (check (+ i 1))))))))
