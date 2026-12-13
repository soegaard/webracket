;; exchange! : vector? integer? integer? -> void?
;;   Swap a pair of entries in a mutable vector.
(define (exchange! v i j)
  (let ([a (vector-ref v i)])
    (vector-set! v i (vector-ref v j))
    (vector-set! v j a)))

;; shuffled-range : integer? -> vector?
;;   Create a fresh deterministic permutation for every sort.
(define (shuffled-range n)
  (let ([v (make-vector n)])
    (let fill ([i 0] [seed 17])
      (if (= i n)
          v
          (let ([next (modulo (+ (* seed 109) 1021) 65536)])
            (vector-set! v i i)
            (exchange! v i (modulo next (+ i 1)))
            (fill (+ i 1) next))))))

;; quicksort! : vector? procedure? -> void?
;;   Partition in place and pass all key comparisons through less?.
(define (quicksort! v less?)
  (let sort-range ([lo 0] [hi (- (vector-length v) 1)])
    (when (< lo hi)
      (let ([pivot (vector-ref v hi)])
        (let partition ([i lo] [boundary lo])
          (cond
            [(= i hi)
             (exchange! v boundary hi)
             (sort-range lo (- boundary 1))
             (sort-range (+ boundary 1) hi)]
            [(less? (vector-ref v i) pivot)
             (exchange! v i boundary)
             (partition (+ i 1) (+ boundary 1))]
            [else (partition (+ i 1) boundary)]))))))

;; check-sort : integer? -> boolean?
;;   Verify every key and its multiplicity using the known permutation.
(define (check-sort n)
  (let ([v (shuffled-range n)])
    (quicksort! v <)
    (let check ([i 0])
      (or (= i n) (and (= i (vector-ref v i)) (check (+ i 1)))))))
