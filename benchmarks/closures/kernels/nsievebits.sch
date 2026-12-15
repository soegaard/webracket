;; sieve : positive-integer? -> natural?
;;   Perform the same sieve as nsieve with eight flags per byte.
(define (sieve limit)
  (define flags (make-bytes (quotient (+ limit 7) 8) 255))
  ;; mask : natural? -> byte?
  ;;   Select the bit for i within its byte.
  (define (mask i) (arithmetic-shift 1 (bitwise-and i 7)))
  (let loop ([i 2] [count 0])
    (cond
      [(>= i limit) count]
      [(not (zero? (bitwise-and (bytes-ref flags (arithmetic-shift i -3)) (mask i))))
       (let clear ([j (+ i i)])
         (when (< j limit)
           (let ([k (arithmetic-shift j -3)])
             (bytes-set! flags k (bitwise-and (bytes-ref flags k) (bitwise-not (mask j)))))
           (clear (+ j i))))
       (loop (+ i 1) (+ count 1))]
      [else (loop (+ i 1) count)])))
