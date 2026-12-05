#lang racket/base

(require racket/list racket/match)

(provide accessor-ordinals accessor-fold-examples accessor-cases module-accessor-cases)

(define accessor-ordinals '(first second third fourth fifth sixth seventh eighth ninth tenth))

;; Each row identifies one selector and immediate constructor, with an
;; expression using x, y, z and w and an independent expected value.
(define accessor-fold-examples
  (append
   '((unbox box (unbox (box x)) 11)
     (unbox box-immutable (unbox (box-immutable x)) 11)
     (vector-ref vector (vector-ref (vector x y) 1) 22)
     (vector-length vector (vector-length (vector x y)) 2)
     (vector-empty? vector (vector-empty? (vector x)) #f)
     (car cons (car (cons x y)) 11)
     (car list (car (list x y)) 11)
     (car list* (car (list* x y)) 11)
     (cdr cons (cdr (cons x y)) 22)
     (cdr list (cdr (list x y)) (22))
     (cdr list* (cdr (list* x y)) 22)
     (cadr list (cadr (list x y)) 22)
     (cadr list* (cadr (list* x y z)) 22)
     (caddr list (caddr (list x y z)) 33)
     (caddr list* (caddr (list* x y z w)) 33)
     (cadddr list (cadddr (list x y z w)) 44)
     (cadddr list* (cadddr (list* x y z w 55)) 44)
     (cddr list (cddr (list x y z w)) (33 44))
     (cddr list* (cddr (list* x y z w 55)) (33 44 . 55))
     (cdddr list (cdddr (list x y z w)) (44))
     (cdddr list* (cdddr (list* x y z w 55)) (44 . 55))
     (list-ref list (list-ref (list x y) 1) 22)
     (list-ref list* (list-ref (list* x y z) 1) 22))
   (for/list ([name (in-list accessor-ordinals)] [i (in-naturals)])
     `(,name list (,name (list ,@(make-list i 0) x)) 11))
   '((rest cons (rest (cons x '(22))) (22))
     (rest list (rest (list x y)) (22))
     (rest list* (rest (list* x y '(44))) (22 44)))))

;; accessor-example->case : list? -> list?
;;   Generate a runtime call with nonliteral constructor operands.
(define (accessor-example->case row)
  (match-define (list selector constructor body result) row)
  (list (string->symbol (format "accessor-~a-~a" selector constructor))
        `(runtime-apply (lambda (x y z w) ,body) '(11 22 33 44))
        `(returned ,result)))

(define accessor-cases
  (append
   (map accessor-example->case accessor-fold-examples)
   '((accessor-empty-vector (vector-empty? (vector)) (returned #t))
     (accessor-length-empty (vector-length (vector)) (returned 0))
     (accessor-empty-cdr (cdr (list)) contract)
     (accessor-unary-list*-car (car (list* 7)) contract)
     (accessor-unary-list*-pair (car (list* (cons #f 7))) (returned #f))
     (accessor-list*-tail-index (list-ref (list* 11 22) 1) contract)
     (accessor-list*-cadr-tail (cadr (list* 11 22)) contract)
     (accessor-list*-cddr-tail (cddr (list* 11 22)) contract)
     (accessor-dotted-rest-quote (rest '(10 . 20)) contract)
     (accessor-dotted-rest-cons (rest (cons 10 20)) contract)
     (accessor-dotted-rest-list* (rest (list* 10 20)) contract)
     (accessor-empty-rest (rest (list)) contract)
     (accessor-short-ordinal (tenth (list 1 2)) contract)
     (accessor-last-cdr (cdddr (list 1 2 3)) (returned ()))
     (accessor-negative-index (vector-ref (vector 1 2) -1) contract)
     (accessor-inexact-index (list-ref (list 1 2) 1.0) contract)
     (accessor-large-index (vector-ref (vector 1 2) 536870912) contract)
     (accessor-zero-values (vector-length (vector (values))) arity)
     (accessor-extra-values (car (cons 7 (values 1 2))) arity)
     (accessor-short-circuit
      (let ([seen '()])
        (define result
          (observe-single-result
            (lambda ()
              (cdr (cons (begin (set! seen '(head)) (values))
                         (begin (set! seen '(tail)) 7))))))
        (list result seen)) (returned (arity (head))))
     (accessor-effects
      (let ([seen '()])
        (define (mark tag value) (set! seen (cons tag seen)) value)
        (define result (car (cons (mark 'head 11) (mark 'tail 22))))
        (list result (reverse seen))) (returned (11 (head tail))))
     (accessor-bounds-effects
      (let ([seen '()])
        (define (mark tag value) (set! seen (cons tag seen)) value)
        (define result
          (observe-single-result
            (lambda () (vector-ref (vector (mark 'a 11) (mark 'b 22)) 2))))
        (list result (reverse seen))) (returned (contract (a b))))
     (accessor-value-identity
      (let ([value (box 7)])
        (list (eq? value (unbox (box value)))
              (eq? value (vector-ref (vector #f value) 1))
              (eq? value (cdr (cons 0 value)))))
      (returned (#t #t #t)))
     (accessor-shadowed-selector
      (let ([car (lambda (x) 'foreign)]) (car (cons 1 2))) (returned foreign))
     (accessor-shadowed-constructor
      (let ([cons (lambda (x y) (list y x))]) (car (cons 1 2))) (returned 2)))))

(define module-accessor-cases
  '((accessor-renamed-pair
     (runtime-apply (lambda (x) (renamed-car (renamed-cons x 7))) '(11)) (returned 11))
    (accessor-renamed-vector
     (runtime-apply (lambda (x) (renamed-vector-ref (renamed-vector 7 x) 1)) '(22)) (returned 22))
    (accessor-foreign-constructor (car (pair-list-provider:cons 1 7)) contract)))
