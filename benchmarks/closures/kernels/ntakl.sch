;; listn : natural? -> list?
;;   Match the descending inputs of takl.
(define (listn n)
  (if (= n 0) '() (cons n (listn (- n 1)))))

;; shorterp : list? list? -> boolean?
;;   Express the two stopping conditions as separate branches.
(define (shorterp x y)
  (cond [(null? y) #f]
        [(null? x) #t]
        [else (shorterp (cdr x) (cdr y))]))

;; mas : list? list? list? -> list?
;;   Use the same Takeuchi recurrence as takl.
(define (mas x y z)
  (if (shorterp y x)
      (mas (mas (cdr x) y z)
           (mas (cdr y) z x)
           (mas (cdr z) x y))
      z))
