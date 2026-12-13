;; bezout : natural? natural? -> (values natural? integer? integer?)
;;   Return gcd(a,b) and coefficients x,y such that ax + by = gcd(a,b).
(define (bezout a b)
  (if (zero? b)
      (values a 1 0)
      (call-with-values
       (lambda () (bezout b (remainder a b)))
       (lambda (g x y) (values g y (- x (* (quotient a b) y)))))))

;; egcd : positive-integer? positive-integer? -> (or/c #f natural?)
;;   Check the identity and divisibility at every input and sum all gcds.
(define (egcd n modulus)
  (let loop ([i n] [sum 0])
    (if (zero? i)
        sum
        (call-with-values
         (lambda () (bezout modulus i))
         (lambda (g x y)
           (and (> g 0)
                (= (+ (* modulus x) (* i y)) g)
                (zero? (remainder modulus g))
                (zero? (remainder i g))
                (loop (- i 1) (+ sum g))))))))
