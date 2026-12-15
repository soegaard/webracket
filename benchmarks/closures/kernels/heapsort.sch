;; heap-sort! : vector? procedure? -> void?
;;   Build a heap in place and repeatedly move its root to the sorted suffix.
(define (heap-sort! data before?)
  (define n (vector-length data))
  ;; sift! : natural? natural? real? -> void?
  ;;   Move the larger child into each hole until value fits.
  (define (sift! hole end value)
    (define left (+ (* 2 hole) 1))
    (cond
      [(>= left end) (vector-set! data hole value)]
      [else
       (define right (+ left 1))
       (define child (if (and (< right end)
                              (before? (vector-ref data left) (vector-ref data right)))
                         right left))
       (define next (vector-ref data child))
       (cond
         [(before? value next)
          (vector-set! data hole next)
          (sift! child end value)]
         [else (vector-set! data hole value)])]))
  (do ([i (- (quotient n 2) 1) (- i 1)]) ((< i 0))
    (sift! i n (vector-ref data i)))
  (do ([i (- n 1) (- i 1)]) ((zero? i))
    (let ([value (vector-ref data i)])
      (vector-set! data i (vector-ref data 0))
      (sift! 0 i value))))

;; heapsort : positive-integer? -> boolean?
;;   A full-period generator visits every residue once for a power-of-two size.
(define (heapsort n)
  (define data (make-vector n))
  (do ([i 0 (+ i 1)] [x 42 (modulo (+ (* 3877 x) 29573) n)]) ((= i n))
    (vector-set! data i (/ (* 1.0 x) n)))
  (heap-sort! data <)
  (let check ([i 0])
    (or (= i n)
        (and (= (* n (vector-ref data i)) i) (check (+ i 1))))))
