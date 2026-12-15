;; binarytrees : natural? -> list?
;;   Keep a tree alive across pairs of short-lived trees with opposite root keys.
(define (binarytrees depth)
  ;; grow : integer? natural? -> vector?
  ;;   Expand a key into its two consecutive child keys.
  (define (grow key d)
    (if (zero? d)
        (vector key)
        (let ([right (* 2 key)] [next (- d 1)])
          (vector key (grow (- right 1) next) (grow right next)))))
  ;; check : vector? -> integer?
  ;;   Add left descendants and subtract right descendants recursively.
  (define (check tree)
    (if (= (vector-length tree) 1)
        (vector-ref tree 0)
        (+ (vector-ref tree 0) (- (check (vector-ref tree 1)) (check (vector-ref tree 2))))))
  (define stretch (check (grow 0 (+ depth 1))))
  (define retained (grow 0 depth))
  (let level ([d 4] [count (expt 2 depth)] [results (list stretch)])
    (cond
      [(> d depth) (reverse (cons (check retained) results))]
      [else
       (define total
         (let pairs ([i 0] [sum 0])
           (if (= i count)
               sum
               (pairs (+ i 1) (+ sum (check (grow i d)) (check (grow (- 0 i) d)))))))
       (level (+ d 2) (quotient count 4) (cons total results))])))
