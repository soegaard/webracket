;; diviter : list? -> list?
;;   Take alternate elements of an even-length list in reverse order.
(define (diviter xs)
  (let loop ([xs xs] [acc '()])
    (if (null? xs)
        acc
        (loop (cddr xs) (cons (car xs) acc)))))
