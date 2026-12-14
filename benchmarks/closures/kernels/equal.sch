;; Local adaptation of the R7RS equal benchmark. Original notice follows.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; Copyright 2007 William D Clinger.
;;
;; Permission to copy this software, in whole or in part, to use this
;; software for any lawful purpose, and to redistribute this software
;; is granted subject to the restriction that all copies made of this
;; software must include this copyright notice in full.
;;
;; I also request that you send me a copy of any improvements that you
;; make to this software so that they may be incorporated within it to
;; the benefit of the Scheme community.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;

;; branches : natural? procedure? -> list?
;;   Request one child per branch, allowing either fresh or shared children.
(define (branches n child)
  (let loop ([left n] [xs '()])
    (if (zero? left)
        xs
        (loop (- left 1) (cons (child) xs)))))

;; tree : natural? boolean? -> (or/c symbol? list?)
;;   Decrease the branching factor by one at each level.
(define (tree depth share?)
  (cond [(zero? depth) 'leaf]
        [share?
         (let ([child (tree (- depth 1) #t)])
           (branches depth (lambda () child)))]
        [else (branches depth (lambda () (tree (- depth 1) #f)))]))

;; spine : natural? symbol? -> any/c
;;   Bury a leaf under successive car links of improper pairs.
(define (spine depth leaf)
  (let loop ([n depth] [x leaf])
    (if (zero? n) x (loop (- n 1) (cons x 'end)))))

;; check-equality : natural? -> boolean?
;;   Compare shared and fresh trees, flat vectors and deep pairs with a late mismatch.
(define (check-equality depth)
  (let ([shared (tree depth #t)]
        [other (tree depth #t)]
        [fresh (tree depth #f)]
        [copy (tree depth #f)]
        [v (make-vector 1024 'a)]
        [w (make-vector 1024 'a)]
        [a (spine 256 'a)]
        [b (spine 256 'a)]
        [c (spine 256 'b)])
    (and (equal? shared other) (equal? fresh copy) (equal? shared fresh)
         (equal? v w) (equal? a b) (not (equal? a c)))))
