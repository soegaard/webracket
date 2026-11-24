#lang webracket/base

(require racket/flonum lib/vectors)

(define v (make-samples))
(define original (samples-copy v))
(change-first! v)
(displayln
 (list (flvector? v) (flvector-length v) (flvector-ref v 0)
       (samples-sum v) (equal? original (flvector 0.0 1.0 2.0))
       (equal? literal-sample (flvector 1.0 -0.0))
       (equal? (for/flvector #:length 5 #:fill -1.0 ([i (in-range 2)]) (exact->inexact i))
               (flvector 0.0 1.0 -1.0 -1.0 -1.0))
       (equal? (for*/flvector ([x (in-list '(1.0 2.0))] [y (in-list '(3.0 4.0))]) (fl+ x y))
               (flvector 4.0 5.0 5.0 6.0))
       (equal? (for/list ([x (in-flvector (flvector 1.0 2.0 3.0 4.0) 1 4 2)]) x) '(2.0 4.0))))
