;; A bounded version of Andrew Wright's R7RS matrix search. Fix the first
;; row and column to +1, and count row sets before symmetry reduction.

;; sign-rows : natural? -> list?
;;   Enumerate sign rows of the given width in descending lexical order.
(define (sign-rows n)
  (if (zero? n)
      '(())
      (let ([tails (sign-rows (- n 1))])
        (append (map (lambda (xs) (cons 1 xs)) tails)
                (map (lambda (xs) (cons -1 xs)) tails)))))

;; independent? : list? -> boolean?
;;   Test square matrices by elimination with integer row operations.
(define (independent? rows)
  (define n (length rows))
  (define a (list->vector (map list->vector rows)))
  (let column ([k 0])
    (or (= k n)
        (let pivot ([i k])
          (and (< i n)
               (let* ([row (vector-ref a i)] [p (vector-ref row k)])
                 (cond
                   [(zero? p) (pivot (+ i 1))]
                   [else
                    (vector-set! a i (vector-ref a k))
                    (vector-set! a k row)
                    (do ([j (+ k 1) (+ j 1)]) ((= j n))
                      (let* ([target (vector-ref a j)] [q (vector-ref target k)])
                        (do ([c (+ k 1) (+ c 1)]) ((= c n))
                          (vector-set! target c
                                       (- (* p (vector-ref target c))
                                          (* q (vector-ref row c)))))))
                    (column (+ k 1))])))))))

;; admits-row? : list? list? natural? -> boolean?
;;   Only subsets containing the candidate row need another rank test.
(define (admits-row? row rows width)
  (let subsets ([xs rows] [chosen (list row)] [need (- width 1)])
    (cond
      [(zero? need) (independent? chosen)]
      [(null? xs) #t]
      [else (and (subsets (cdr xs) (cons (car xs) chosen) (- need 1))
                 (subsets (cdr xs) chosen need))])))

;; matrix-search : positive-integer? -> list?
;;   Count feasible sets of width, width+1 and width+2 rows.
(define (matrix-search width)
  (define rows (map (lambda (xs) (cons 1 xs)) (sign-rows (- width 1))))
  (define counts (make-vector 3 0))
  (let search ([choices (cdr rows)] [selected (list (car rows))] [size 1])
    (when (>= size width)
      (let ([index (- size width)])
        (vector-set! counts index (+ 1 (vector-ref counts index)))))
    (when (< size (+ width 2))
      (let loop ([xs choices])
        (unless (null? xs)
          (when (admits-row? (car xs) selected width)
            (search (cdr xs) (cons (car xs) selected) (+ size 1)))
          (loop (cdr xs))))))
  (vector->list counts))
