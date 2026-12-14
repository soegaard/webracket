;; index-vector : natural? -> vector?
;;   Fill the source vector in ascending order.
(define (index-vector n)
  (define source (make-vector n))
  (do ([i 0 (+ i 1)]) ((= i n) source)
    (vector-set! source i i)))

;; copy-backward : vector? -> vector?
;;   Copy each entry into fresh storage, starting with the last index.
(define (copy-backward source)
  (define n (vector-length source))
  (define target (make-vector n))
  (do ([i (- n 1) (- i 1)]) ((< i 0) target)
    (vector-set! target i (vector-ref source i))))

;; array1 : exact-positive-integer? -> list?
;;   Observe the length and entries at both ends and in the middle.
(define (array1 n)
  (define v (copy-backward (index-vector n)))
  (list (vector-length v) (vector-ref v 0)
        (vector-ref v (quotient n 2)) (vector-ref v (- n 1))))
