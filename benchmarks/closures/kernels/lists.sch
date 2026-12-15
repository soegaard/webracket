;; transfer! : vector? -> vector?
;;   Pop each cell and enqueue it at the tail of a fresh chain.
(define (transfer! source)
  (define sentinel (vector 0 '()))
  (let loop ([xs source] [last sentinel])
    (cond
      [(null? xs) (vector-ref sentinel 1)]
      [else
       (define next (vector-ref xs 1))
       (vector-set! xs 1 '())
       (vector-set! last 1 xs)
       (loop next xs)])))

;; reverse-chain! : vector? -> vector?
;;   Reverse a nonempty chain by redirecting each link.
(define (reverse-chain! xs)
  (let loop ([rest xs] [out '()])
    (if (null? rest)
        out
        (let ([next (vector-ref rest 1)])
          (vector-set! rest 1 out)
          (loop next rest)))))

;; lists : positive-integer? -> natural?
;;   Compare the transferred copy with the independently reversed original.
(define (lists n)
  (define original
    (let build ([i n] [xs '()])
      (if (zero? i) xs (build (- i 1) (vector i xs)))))
  (define copy
    (let loop ([xs original] [acc '()])
      (if (null? xs)
          (reverse-chain! acc)
          (loop (vector-ref xs 1) (vector (vector-ref xs 0) acc)))))
  (define moved (transfer! (reverse-chain! (transfer! copy))))
  (let check ([xs (reverse-chain! original)] [ys moved] [i n])
    (cond
      [(zero? i) (if (and (null? xs) (null? ys)) n 0)]
      [(and (= (vector-ref xs 0) i) (= (vector-ref ys 0) i))
       (check (vector-ref xs 1) (vector-ref ys 1) (- i 1))]
      [else 0])))
