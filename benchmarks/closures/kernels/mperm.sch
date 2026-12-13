;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; File:         perm9.sch
;; Description:  memory system benchmark using Zaks's permutation generator
;; Author:       Lars Hansen, Will Clinger, and Gene Luks
;; Created:      18-Mar-94
;; Language:     Scheme
;; Status:       Public Domain
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; permutations : list? -> list?
;;   Keep every permutation, sharing the suffix beyond each prefix flip.
(define (permutations input)
  (let ([current input] [results (list input)])
    ;; flip! : positive-integer? -> void?
    ;;   Reverse the first n cells onto the original tail.
    (define (flip! n)
      (let copy ([xs current] [left n] [rev (list-tail current n)])
        (if (= left 0)
            (begin (set! current rev)
                   (set! results (cons rev results)))
            (copy (cdr xs) (- left 1) (cons (car xs) rev)))))
    ;; generate : natural? -> void?
    ;;   Generate each group of permutations before moving the next element.
    (define (generate n)
      (when (> n 1)
        (let loop ([left n])
          (generate (- n 1))
          (when (> left 1)
            (flip! n)
            (loop (- left 1))))))
    (generate (length input))
    results))

;; mperm : list? -> list?
;;   Traverse all retained cells, checking both count and permutation order.
(define (mperm input)
  (let rows ([xs (permutations input)] [count 0] [hash 0])
    (if (null? xs)
        (list count hash)
        (let digits ([ys (car xs)] [h hash])
          (if (null? ys)
              (rows (cdr xs) (+ count 1) h)
              (digits (cdr ys) (modulo (+ (* 31 h) (car ys)) 65521)))))))
