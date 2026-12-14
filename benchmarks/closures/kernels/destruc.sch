;; R7RS destruc with two-slot vectors as mutable cells on all three engines.

;; cell-count : (or/c vector? null?) -> natural?
;;   Count cells in a chain.
(define (cell-count xs)
  (let loop ([p xs] [n 0])
    (if (null? p) n (loop (vector-ref p 1) (+ n 1)))))

;; extend-chain! : (or/c vector? null?) natural? -> vector?
;;   Ensure a head cell exists and append m fresh cells at the tail.
(define (extend-chain! xs m)
  (define head (if (null? xs) (vector '() '()) xs))
  (let tail ([p head])
    (if (null? (vector-ref p 1))
        (let fill ([n m] [cells '()])
          (if (zero? n)
              (vector-set! p 1 cells)
              (fill (- n 1) (vector '() cells))))
        (tail (vector-ref p 1))))
  head)

;; stamp! : vector? natural? integer? -> vector?
;;   Write the first n cells and return the next cell.
(define (stamp! p n value)
  (if (zero? n)
      p
      (begin
        (vector-set! p 0 value)
        (stamp! (vector-ref p 1) (- n 1) value))))

;; destructive : positive-integer? positive-integer? -> list?
;;   Repeatedly split and splice adjacent chains, returning every final value.
(define (destructive rounds width)
  (define chains (make-vector 10 '()))
  (do ([i rounds (- i 1)]) ((zero? i))
    (if (null? (vector-ref chains 0))
        (do ([j 0 (+ j 1)]) ((= j 10))
          (vector-set! chains j (extend-chain! (vector-ref chains j) width)))
        (do ([j 0 (+ j 1)]) ((= j 9))
          (let* ([left (vector-ref chains j)]
                 [right (vector-ref chains (+ j 1))]
                 [dest (stamp! right (quotient (cell-count right) 2) i)]
                 [half (quotient (cell-count left) 2)])
            (if (zero? half)
                (begin
                  (vector-set! chains j '())
                  (vector-set! dest 1 '()))
                (let* ([last (stamp! left (- half 1) i)]
                       [suffix (vector-ref last 1)])
                  (vector-set! last 1 '())
                  (vector-set! dest 1 suffix)))))))
  (map (lambda (head)
         (let copy ([p head])
           (if (null? p) '() (cons (vector-ref p 0) (copy (vector-ref p 1))))))
       (vector->list chains)))
