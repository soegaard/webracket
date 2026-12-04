#lang racket/base

(provide vector-ref-single-result-cases)

;; Rows contain a label, bootstrap expression and independent expected result.
;; The surrounding suite supplies observe-single-result and runtime-apply.
(define vector-ref-single-result-cases
  (append
   '((vector-ref-repro
      (runtime-apply (lambda (v i) (let ([x (vector-ref v i)]) x)) (list (vector 17) 0))
      (returned 17))
     (vector-ref-false (let ([x (vector-ref (vector #f) 0)]) x) (returned #f))
     (vector-ref-identity
      (let ([b (box 7)]) (eq? b (let ([x (vector-ref (vector b) 0)]) x))) (returned #t))
     (vector-ref-empty (let ([x (vector-ref (vector) 0)]) x) contract)
     (vector-ref-wrong-vector (let ([x (vector-ref #f 0)]) x) contract)
     (vector-ref-negative-index (let ([x (vector-ref (vector 7) -1)]) x) contract)
     (vector-ref-past-end (let ([x (vector-ref (vector 7) 1)]) x) contract)
     (vector-ref-huge-index (let ([x (vector-ref (vector 7) 18446744073709551616)]) x) contract)
     (vector-ref-inexact-index (let ([x (vector-ref (vector 7) 0.0)]) x) contract)
     (vector-ref-wrong-index (let ([x (vector-ref (vector 7) #f)]) x) contract)
     (vector-ref-nonnumeric-result (+ (vector-ref (vector #f) 0) 0) contract)
     (vector-ref-noninteger-result (bitwise-ior (vector-ref (vector #f) 0) 0) contract)
     (vector-ref-nonstring-result (string-append "" (vector-ref (vector #f) 0)) contract)
     (vector-ref-zero-vector (let ([x (vector-ref (values) 0)]) x) arity)
     (vector-ref-many-vectors (let ([x (vector-ref (values (vector 7) (vector 8)) 0)]) x) arity)
     (vector-ref-zero-index (let ([x (vector-ref (vector 7) (values))]) x) arity)
     (vector-ref-many-indices (let ([x (vector-ref (vector 7) (values 0 0))]) x) arity)
     (vector-ref-shadow
      (let ([vector-ref (lambda (v i) (values 7 8))]) (let ([x (vector-ref #f 0)]) x)) arity)
     (vector-ref-before-initialization (letrec ([v (vector-ref v 0)]) v) contract)
     (vector-ref-mutation
      (let ([v (vector 1)])
        (define before (let ([x (vector-ref v 0)]) x))
        (vector-set! v 0 2)
        (list before (let ([x (vector-ref v 0)]) x)))
      (returned (1 2)))
     (vector-ref-index-mutates-vector
      (let ([v (vector 1)])
        (let ([x (vector-ref v (begin (vector-set! v 0 2) 0))]) x))
      (returned 2))
     (vector-ref-begin0-read
      (let ([v (vector 1)])
        (define before (begin0 (vector-ref v 0) (vector-set! v 0 2)))
        (list before (vector-ref v 0)))
      (returned (1 2)))
     (vector-ref-left-to-right
      (let ([events '()])
        (define result
          (observe-single-result
           (lambda ()
             (let ([x (vector-ref (begin (set! events (cons 'vector events)) #f)
                                  (begin (set! events (cons 'index events)) 0))])
               (set! events (cons 'body events)) x))))
        (list result (reverse events)))
      (returned (contract (vector index))))
     (vector-ref-argument-error-stops-evaluation
      (let ([events '()])
        (define result
          (observe-single-result
           (lambda ()
             (vector-ref (begin (set! events (cons 'vector events)) (values))
                         (begin (set! events (cons 'index events)) 0)))))
        (list result (reverse events)))
      (returned (arity (vector))))
     (vector-ref-identical-branches (if (vector-ref (vector #f) 0) 'same 'same) (returned same))
     (vector-ref-nested-false (if (if (vector-ref (vector #t) 0) #f #f) 1 2) (returned 2))
     (vector-ref-nested-true (if (if (vector-ref (vector #f) 0) 'a 'b) 1 2) (returned 1))
     (vector-ref-values (values (vector-ref (vector 7) 0)) (returned 7))
     (vector-ref-append (append (vector-ref (vector '(7 8)) 0)) (returned (7 8)))
     (vector-ref-list* (list* (vector-ref (vector 7) 0)) (returned 7))
     (vector-ref-pair-tail (car (cons 7 (vector-ref (vector 8) 0))) (returned 7))
     (vector-ref-empty-search (member (vector-ref (vector 7) 0) '()) (returned #f))
     (vector-ref-empty-remove (remove (vector-ref (vector 7) 0) '()) (returned ())))
   ;; Each consumer must still execute the read when its result is unused, when
   ;; a type proof becomes more precise, or when an outer operation disappears.
   (for/list ([row '((unused (let ([x (vector-ref v 0)]) 'done))
                    (begin-prefix (begin (vector-ref v 0) 'done))
                    (if-discarded (begin (if (vector-ref v 0) 1 2) 'done))
                    (if-identical (if (vector-ref v 0) 'same 'same))
                    (nested-false (if (if (vector-ref v 0) #f #f) 1 2))
                    (nested-true (if (if (vector-ref v 0) 'a 'b) 1 2))
                    (values (values (vector-ref v 0)))
                    (append (append (vector-ref v 0)))
                    (list* (list* (vector-ref v 0)))
                    (pair-tail (car (cons 7 (vector-ref v 0))))
                    (nested-pair (caar (cons '(7) (vector-ref v 0))))
                    (empty-search (member (vector-ref v 0) '()))
                    (empty-remove (remove (vector-ref v 0) '()))
                    (number (* 0 (begin (vector-ref v 0) 7)))
                    (integer (bitwise-and 0 (begin (vector-ref v 0) 7)))
                    (boolean (not (not (begin (vector-ref v 0) #t))))
                    (char (char=? (begin (vector-ref v 0) #\a) #\a))
                    (string (string=? (begin (vector-ref v 0) "a") "a"))
                    (symbol (eq? (begin (vector-ref v 0) 'a) 'a)))])
     (list (string->symbol (string-append "vector-ref-consumer-error-" (symbol->string (car row))))
           `(runtime-apply (lambda (v) ,(cadr row)) (list (vector)))
           'contract))))
