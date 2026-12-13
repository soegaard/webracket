;; flips : vector? vector? -> natural?
;;   Reverse prefixes of a scratch copy until the leading element is zero.
(define (flips perm scratch)
  (do ([i 0 (+ i 1)]) ((= i (vector-length perm)))
    (vector-set! scratch i (vector-ref perm i)))
  (let count ([n 0])
    (let ([k (vector-ref scratch 0)])
      (if (zero? k)
          n
          (begin
            (do ([i 0 (+ i 1)] [j k (- j 1)]) ((>= i j))
              (let ([x (vector-ref scratch i)])
                (vector-set! scratch i (vector-ref scratch j))
                (vector-set! scratch j x)))
            (count (+ n 1)))))))

;; fannkuch : positive-integer? -> list?
;;   Enumerate permutations by rotating prefixes. Check the alternating
;;   checksum as well as the largest number of flips (Fannkuch Redux).
(define (fannkuch n)
  (define perm (make-vector n))
  (define scratch (make-vector n))
  (define rotations (make-vector n 0))
  ;; advance! : natural? -> boolean?
  ;;   Carry into the next longer prefix after a complete rotation.
  (define (advance! k)
    (and (< k n)
         (let ([first (vector-ref perm 0)] [r (vector-ref rotations k)])
           (do ([i 0 (+ i 1)]) ((= i k))
             (vector-set! perm i (vector-ref perm (+ i 1))))
           (vector-set! perm k first)
           (if (= r k)
               (begin (vector-set! rotations k 0) (advance! (+ k 1)))
               (begin (vector-set! rotations k (+ r 1)) #t)))))
  (do ([i 0 (+ i 1)]) ((= i n)) (vector-set! perm i i))
  (let visit ([sign 1] [checksum 0] [best 0])
    (let* ([f (flips perm scratch)]
           [sum (+ checksum (* sign f))]
           [peak (max best f)])
      (if (advance! 1)
          (visit (- 0 sign) sum peak)
          (list sum peak)))))
