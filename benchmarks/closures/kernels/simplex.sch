;; Two-phase primal simplex for the linear program in R7RS simplex.
;; Columns 0..3 are decision variables, 4..6 are slacks/surplus,
;; 7..8 are artificial variables and column 9 is the right-hand side.

;; subtract-row! : vector? vector? real? -> void?
;;   Eliminate a basic variable from a constraint or the objective.
(define (subtract-row! dst src factor)
  (do ((j 0 (+ j 1))) ((= j 10))
    (vector-set! dst j (- (vector-ref dst j) (* factor (vector-ref src j))))))

;; pivot! : vector? vector? integer? integer? -> void?
;;   Normalize a pivot row, clear its column, and record the entering variable.
(define (pivot! rows basis i j)
  (let* ((row (vector-ref rows i)) (pivot (vector-ref row j)))
    (do ((k 0 (+ k 1))) ((= k 10))
      (vector-set! row k (/ (vector-ref row k) pivot)))
    (do ((k 0 (+ k 1))) ((= k 5))
      (unless (= k i)
        (let ((other (vector-ref rows k)))
          (subtract-row! other row (vector-ref other j)))))
    (vector-set! basis i j)))

;; entering : vector? -> (or/c integer? #f)
;;   Find the most negative reduced cost, excluding artificial variables.
(define (entering objective)
  (let loop ((j 0) (best #f) (cost -1e-10))
    (if (= j 7) best
        (let ((c (vector-ref objective j)))
          (if (< c cost) (loop (+ j 1) j c) (loop (+ j 1) best cost))))))

;; leaving : vector? integer? -> integer?
;;   Find the first constraint that limits the increase in variable j.
(define (leaving rows j)
  (let loop ((i 0) (best #f) (limit #f))
    (if (= i 4) (or best (error "Unbounded objective"))
        (let* ((row (vector-ref rows i))
               (c (vector-ref row j))
               (ratio (and (> c 1e-10) (/ (vector-ref row 9) c))))
          (if (and ratio (or (not limit) (< ratio limit)))
              (loop (+ i 1) i ratio)
              (loop (+ i 1) best limit))))))

;; optimize! : vector? vector? vector? -> real?
;;   Express the objective in the current basis and pivot to optimality.
(define (optimize! rows basis objective)
  (vector-set! rows 4 objective)
  (do ((i 0 (+ i 1))) ((= i 4))
    (subtract-row! objective (vector-ref rows i) (vector-ref objective (vector-ref basis i))))
  (let loop ()
    (let ((j (entering objective)))
      (if j
          (begin (pivot! rows basis (leaving rows j) j) (loop))
          (vector-ref objective 9)))))

;; simplex : -> (or/c list? #f)
;;   Check feasibility and objective value before returning the final basis.
(define (simplex)
  (let ((rows (vector (vector 1.0 0.0  2.0  0.0 1.0 0.0  0.0 0.0 0.0 740.0)
                      (vector 0.0 2.0  0.0 -7.0 0.0 1.0  0.0 0.0 0.0   0.0)
                      (vector 0.0 1.0 -1.0  2.0 0.0 0.0 -1.0 1.0 0.0   0.5)
                      (vector 1.0 1.0  1.0  1.0 0.0 0.0  0.0 0.0 1.0   9.0)
                      #f))
        (basis (vector 4 5 7 8)))
    (and (< (abs (optimize! rows basis (vector 0.0 0.0 0.0 0.0 0.0 0.0 0.0 1.0 1.0 0.0))) 1e-9)
         (< (abs (- (optimize! rows basis (vector -1.0 -1.0 -3.0 0.5 0.0 0.0 0.0 0.0 0.0 0.0))
                    17.025)) 1e-9)
         (vector->list basis))))
