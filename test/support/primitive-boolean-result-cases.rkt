#lang racket/base

(provide boolean-result-cases)

;; format-label : symbol? string? exact-nonnegative-integer? -> string?
;;   Build stable host-side labels without adding dependencies to target fixtures.
(define (format-label name kind count)
  (string-append "boolean-" (symbol->string name) "-" kind "-" (number->string count)))

;; Rows contain a label, bootstrap expression and independent expected outcome.
;; The suite supplies runtime-apply, observe-single-result and the target oracle.
(define boolean-result-cases
  (append
   '((boolean-not-repro
      (runtime-apply (lambda (x) (boolean=? (not x) (not x))) (list #f)) (returned #t))
     (boolean-not-truthy-repro
      (runtime-apply (lambda (x) (boolean=? (not x) (not x))) (list 'truthy)) (returned #t))
     (boolean-not-values (list (not #f) (not #t) (not 0) (not '()) (not "")) (returned (#t #f #f #f #f)))
     (boolean-fixnum-values (list (fixnum? 0) (fixnum? -7) (fixnum? 0.0) (fixnum? #f) (fixnum? 'x))
                            (returned (#t #t #f #f #f)))
     (boolean-fixnum-boundaries
      (list (target-fixnum-under-test -536870913) (target-fixnum-under-test -536870912)
            (target-fixnum-under-test 536870911) (target-fixnum-under-test 536870912))
      (returned (#f #t #t #f)))
     (boolean-fixnum-repeat
      (runtime-apply (lambda (x) (boolean=? (fixnum? x) (fixnum? x))) (list #f)) (returned #t))
     (boolean-not-different (boolean=? (not #f) (not #t)) (returned #f))
     (boolean-fixnum-different (boolean=? (fixnum? 7) (fixnum? #f)) (returned #f))
     (boolean-shadow-not
      (let ([not (lambda (x) 'truthy)]) (boolean=? (not #f) (not #f))) contract)
     (boolean-shadow-fixnum
      (let ([fixnum? (lambda (x) 'truthy)]) (boolean=? (fixnum? 7) (fixnum? 7))) contract)
     (boolean-shadow-not-many
      (let ([not (lambda (x) (values #t #f))]) (boolean=? (not 0) (not 0))) arity)
     (boolean-shadow-fixnum-many
      (let ([fixnum? (lambda (x) (values #t #f))]) (boolean=? (fixnum? 0) (fixnum? 0))) arity)
     (boolean-vector-is-not-boolean (boolean=? (vector-ref (vector 'truthy) 0) (vector-ref (vector 'truthy) 0)) contract)
     (boolean-not-is-not-number (+ (not #f) 0) contract)
     (boolean-fixnum-is-not-number (+ (fixnum? 7) 0) contract)
     (boolean-recursive-read (letrec ([x (boolean=? (not x) (not x))]) x) contract)
     (boolean-not-mutation
      (let ([count 0])
        (define result (boolean=? (not (begin (set! count (add1 count)) (= count 1)))
                                  (not (begin (set! count (add1 count)) (= count 1)))))
        (list result count)) (returned (#f 2)))
     (boolean-fixnum-mutation
      (let ([count 0])
        (define result (boolean=? (fixnum? (begin (set! count (add1 count)) (if (= count 1) 7 #f)))
                                  (fixnum? (begin (set! count (add1 count)) (if (= count 1) 7 #f)))))
        (list result count)) (returned (#f 2)))
     (boolean-effects-in-order
      (let ([events '()])
        (define result (boolean=? (not (begin (set! events (cons 'left events)) #f))
                                  (not (begin (set! events (cons 'right events)) #t))))
        (list result (reverse events))) (returned (#f (left right))))
     (boolean-error-stops-evaluation
      (let ([events '()])
        (define result
          (observe-single-result
           (lambda ()
             (boolean=? (not (begin (set! events (cons 'left events)) (values)))
                        (not (begin (set! events (cons 'right events)) #f))))))
        (list result (reverse events))) (returned (arity (left))))
     (boolean-read-before-mutation
      (let ([v (vector #f)])
        (define result (boolean=? (not (vector-ref v 0))
                                  (not (begin (vector-set! v 0 #t) (vector-ref v 0)))))
        (list result (vector-ref v 0))) (returned (#f #t)))
     (boolean-failing-read
      (boolean=? (not (vector-ref (vector) 0)) (not (vector-ref (vector) 0))) contract)
     (boolean-unknown-procedure
      (let ([count 0])
        (define (next) (set! count (add1 count)) (= count 1))
        (define result
          (runtime-apply (lambda (f) (boolean=? (not (f)) (not (f)))) (list next)))
        (list result count)) (returned (#f 2))))
   (for*/list ([name '(not fixnum?)] [args '(() (#f #t))])
     (list (string->symbol (format-label name "call-arity" (length args)))
           `(boolean=? (runtime-apply ,name (list ,@args)) #t) 'arity))
   (for*/list ([name '(not fixnum?)] [args '(() (#f #t))])
     (list (string->symbol (format-label name "operand-values" (length args)))
           `(boolean=? (,name (values ,@args)) (,name (values ,@args))) 'arity))
   (for/list ([body '((if x (not x) #f)
                     (begin x (not x))
                     (begin0 (not x) x)
                     (let ([y x]) (not x)))]
              [index (in-naturals)])
     (list (string->symbol (format-label 'compound "result" index))
           `(runtime-apply (lambda (x) (boolean=? ,body ,body)) (list #f)) '(returned #t)))))
