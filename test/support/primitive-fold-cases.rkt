#lang racket/base

(provide make-fold-cases)

;; make-fold-cases : boolean? -> list?
;;   Build direct constant calls; native Racket uses the independent target oracle.
(define (make-fold-cases native?)
  (define predicate (if native? 'target-fixnum-under-test 'fixnum?))
  (append
   `((fold-not-constants (list (not #f) (not #t) (not 0) (not '()) (not "") (not '#(1)))
                         (returned (#t #f #f #f #f #f)))
     (fold-fixnum-boundaries
      (list (,predicate -536870913) (,predicate -536870912) (,predicate 536870911) (,predicate 536870912))
      (returned (#f #t #t #f)))
     (fold-fixnum-other-values
      (list (,predicate 1208925819614629174706176) (,predicate -1208925819614629174706176)
            (,predicate 0.0) (,predicate -0.0) (,predicate +nan.0) (,predicate +inf.0)
            (,predicate 1/2) (,predicate 1+2i) (,predicate #f) (,predicate 'x))
      (returned (#f #f #f #f #f #f #f #f #f #f))))
   '((fold-false-branch (if (not 0) 'bad 'ok) (returned ok))
     (fold-false-value (let ([x (not #t)]) (list x (not #f))) (returned (#f #t)))
     (fold-nested (not (not #t)) (returned #t))
     (fold-shadow-not (let ([not (lambda (x) 'local)]) (not #f)) (returned local))
     (fold-shadow-fixnum (let ([fixnum? (lambda (x) 'local)]) (fixnum? 7)) (returned local))
     (fold-shadow-many (let ([not (lambda (x) (values #t #f))]) (not #f)) (returned #t #f))
     (fold-effects
      (let ([events '()])
        (define result (list (not (begin (set! events (cons 'left events)) #f))
                             (fixnum? (begin (set! events (cons 'right events)) 7))))
        (list result (reverse events))) (returned ((#t #t) (left right))))
     (fold-exception (not (car '())) contract)
     (fold-before-initialization (letrec ([x (not x)]) x) contract))
   (for*/list ([name '(not fixnum?)] [arguments '(() (#f #t))])
     (list (string->symbol (format "fold-~a-operand-values-~a" name (length arguments)))
           `(,name (values ,@arguments)) 'arity))
   (for*/list ([name '(not fixnum?)] [arguments '(() (#f #t))])
     (list (string->symbol (format "fold-~a-call-arity-~a" name (length arguments)))
           `(runtime-apply ,name (list ,@arguments)) 'arity))))
