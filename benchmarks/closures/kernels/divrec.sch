;; divrec : list? -> list?
;;   Take alternate elements of an even-length list in input order.
(define (divrec xs)
  (if (null? xs)
      '()
      (cons (car xs) (divrec (cddr xs)))))
