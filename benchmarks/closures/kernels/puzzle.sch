;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; File:         puzzle.sch
; Description:  PUZZLE benchmark
; Author:       Richard Gabriel, after Forrest Baskett
; Created:      12-Apr-85
; Modified:     12-Apr-85 14:20:23 (Bob Shaw)
;               11-Aug-87 (Will Clinger)
;               22-Jan-88 (Will Clinger)
; Language:     Scheme
; Status:       Public Domain
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; cell : natural? natural? natural? -> natural?
;;   Address a cell in a padded cube with row and plane strides 8 and 64.
(define (cell x y z) (+ x (* 8 y) (* 64 z)))

;; piece : positive-integer? positive-integer? positive-integer? -> vector?
;;   Store just the occupied offsets of one orientation in ascending order.
(define (piece width height depth)
  (let ([offsets (make-vector (* width height depth))])
    (do ([z 0 (+ z 1)]) ((= z depth) offsets)
      (do ([y 0 (+ y 1)]) ((= y height))
        (do ([x 0 (+ x 1)]) ((= x width))
          (vector-set! offsets (+ x (* width (+ y (* height z)))) (cell x y z)))))))

(define shapes
  (vector (piece 4 2 1) (piece 2 1 4) (piece 1 4 2)
          (piece 2 4 1) (piece 4 1 2) (piece 1 2 4)
          (piece 3 1 1) (piece 1 3 1) (piece 1 1 3)
          (piece 2 2 1) (piece 2 1 2) (piece 1 2 2)
          (piece 2 2 2)))
(define classes '#(0 0 0 0 0 0 1 1 1 2 2 2 3))

;; puzzle : -> (or/c #f natural?)
;;   Pack a 5×5×5 cube. Count search nodes including the completed board.
(define (puzzle)
  (define board (make-vector 512 #t))
  (define stock (vector 13 3 1 1))
  (define trials 0)
  ;; fits? : vector? natural? -> boolean?
  ;;   Stop on the first occupied cell, including the surrounding padding.
  (define (fits? offsets start)
    (let scan ([k 0])
      (or (= k (vector-length offsets))
          (and (not (vector-ref board (+ start (vector-ref offsets k))))
               (scan (+ k 1))))))
  ;; mark! : vector? natural? boolean? -> void?
  ;;   Place or undo a piece at the current hole.
  (define (mark! offsets start occupied?)
    (do ([k 0 (+ k 1)]) ((= k (vector-length offsets)))
      (vector-set! board (+ start (vector-ref offsets k)) occupied?)))
  ;; search : natural? -> boolean?
  ;;   Fill the first free cell, restoring both board and stock on failure.
  (define (search start)
    (set! trials (+ trials 1))
    (let seek ([j start])
      (cond
        [(= j 512) #t]
        [(vector-ref board j) (seek (+ j 1))]
        [else
         (let try ([i 0])
           (and (< i (vector-length shapes))
                (let* ([kind (vector-ref classes i)]
                       [left (vector-ref stock kind)]
                       [offsets (vector-ref shapes i)])
                  (cond
                    [(or (zero? left) (not (fits? offsets j))) (try (+ i 1))]
                    [else
                     (mark! offsets j #t)
                     (vector-set! stock kind (- left 1))
                     (or (search (+ j 1))
                         (begin
                           (mark! offsets j #f)
                           (vector-set! stock kind left)
                           (try (+ i 1))))]))))])))
  (do ([z 1 (+ z 1)]) ((= z 6))
    (do ([y 1 (+ y 1)]) ((= y 6))
      (do ([x 1 (+ x 1)]) ((= x 6))
        (vector-set! board (cell x y z) #f))))
  (mark! (vector-ref shapes 0) (cell 1 1 1) #t)
  (vector-set! stock 0 12)
  (and (search (cell 1 1 1)) trials))
