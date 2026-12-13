;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; File:         triangle.sch
; Description:  TRIANGLE benchmark
; Author:       Richard Gabriel
; Created:      12-Apr-85
; Modified:     12-Apr-85 10:30:32 (Bob Shaw)
;               11-Aug-87 (Will Clinger)
;               22-Jan-88 (Will Clinger)
; Language:     Scheme
; Status:       Public Domain
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Each column is a directed jump from source over middle into target.
(define source '#(1 2 4 3 5 6 1 3 6 2 5 4 11 12 13 7 8 4
                  4 7 11 8 12 13 6 10 15 9 14 13 13 14 15 9 10 6))
(define middle '#(2 4 7 5 8 9 3 6 10 5 9 8 12 13 14 8 9 5
                  2 4 7 5 8 9 3 6 10 5 9 8 12 13 14 8 9 5))
(define target '#(4 7 11 8 12 13 6 10 15 9 14 13 13 14 15 9 10 6
                  1 2 4 3 5 6 1 3 6 2 5 4 11 12 13 7 8 4))

;; triangle : integer? -> list?
;;   Count solutions by final hole, restoring the board after each jump.
(define (triangle first-move)
  (let ([board (make-vector 16 #t)] [wins (make-vector 16 0)])
    ;; try-jump : integer? integer? -> void?
    ;;   Explore every legal continuation of this move, including transpositions.
    (define (try-jump i pegs)
      (let ([a (vector-ref source i)]
            [b (vector-ref middle i)]
            [c (vector-ref target i)])
        (when (and (vector-ref board a) (vector-ref board b) (not (vector-ref board c)))
          (vector-set! board a #f)
          (vector-set! board b #f)
          (vector-set! board c #t)
          (if (= pegs 2)
              (vector-set! wins c (+ 1 (vector-ref wins c)))
              (do ([j 0 (+ j 1)]) ((= j 36))
                (try-jump j (- pegs 1))))
          (vector-set! board a #t)
          (vector-set! board b #t)
          (vector-set! board c #f))))
    (vector-set! board 5 #f)
    (try-jump first-move 14)
    (cdr (vector->list wins))))
