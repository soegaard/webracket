#lang racket/base

(provide arithmetic-partial-fold-examples arithmetic-constant-fold-examples
         arithmetic-fold-controls arithmetic-fold-inputs arithmetic-fold-cases
         exact-sum-fold-repro inexact-product-fold-repro
         constant-division-fold-repro division-run-fold-repro)

(define exact-sum-fold-repro '(lambda (b) (+ 3 (if b 1 2) 4)))
(define inexact-product-fold-repro '(lambda (x) (* 3 x 3)))
(define constant-division-fold-repro '(lambda () (/ 1 0)))
(define division-run-fold-repro '(lambda (b) (/ 6 0 (if b 1 2))))

;; One expression for each operator and reviewed partial-fold rule.
(define arithmetic-partial-fold-examples
  `((+ unary-identity (lambda (b) (+ (if b 1.0 2.0))))
    (+ drop-zero (lambda (b) (+ 0 (if b -0.0 0.0))))
    (+ regroup-exact-integers ,exact-sum-fold-repro)
    (* unary-identity (lambda (b) (* (if b 1.0 2.0))))
    (* drop-one (lambda (b) (* 1 (if b -0.0 0.0) 1)))
    (* zero-annihilator (lambda (b) (* 0 (if b +inf.0 -inf.0))))
    (* regroup-exact-integers (lambda (b) (* 3 (if b 1 2) 3)))
    (- subtract-zero (lambda (b) (- (if b -0.0 0.0) 0)))
    (- regroup-subtraction (lambda (b) (- 100 2 (if b 1 2) 3 4)))
    (/ divide-by-one (lambda (b) (/ (if b -0.0 0.0) 1)))
    (/ regroup-division (lambda (b) (/ 120 2 (if b 3 5) 3 2)))
    (bitwise-and unary-identity (lambda (b) (bitwise-and (if b 1 2))))
    (bitwise-and drop-minus-one (lambda (x y) (bitwise-and -1 x -1 y)))
    (bitwise-and zero-annihilator (lambda (b) (bitwise-and 0 (if b 1 2))))
    (bitwise-and regroup-bitwise-constants (lambda (x y) (bitwise-and 15 x 7 y)))
    (bitwise-ior unary-identity (lambda (b) (bitwise-ior (if b 1 2))))
    (bitwise-ior drop-zero (lambda (x y) (bitwise-ior 0 x 0 y)))
    (bitwise-ior regroup-bitwise-constants (lambda (x y) (bitwise-ior 1 x 2 y)))
    (bitwise-xor unary-identity (lambda (b) (bitwise-xor (if b 1 2))))
    (bitwise-xor drop-zero (lambda (x y) (bitwise-xor 0 x 0 y)))
    (bitwise-xor regroup-bitwise-constants (lambda (x y) (bitwise-xor 7 x 3 y)))))

(define arithmetic-constant-fold-examples
  '((+ (lambda () (+ 10000000000000000 -1e16 1)) 1.0)
    (* (lambda () (* 3 0.1 3)) 0.9000000000000001)
    (- (lambda () (- 1e16 1 1)) 1e16)
    (/ (lambda () (/ 120 2 3)) 20)))

(define arithmetic-fold-controls
  (list inexact-product-fold-repro constant-division-fold-repro division-run-fold-repro
        '(lambda (b) (- (if b 1e16 1.0) 1 1))
        '(lambda (b) (/ (if b 1.0 5e-324) 3 11))
        '(lambda (f) (bitwise-and 0 (f)))
        '(lambda (f) (* 0 (f)))
        '(lambda (x) (bitwise-ior 0 x))
        '(lambda (x) (+ x 0))
        '(lambda (b) (+ 0.0 (if b 1 2)))
        '(lambda (+) (+ 3 4))
        '(lambda (bitwise-and x) (bitwise-and 0 x))))

;; Literal evaluator inputs include rejected calls and signed-zero controls.
(define arithmetic-fold-inputs
  '(() (7) (7 3) (7 3 5) (7/3 1/5) (1+2i 2-3i) (0)
    (1 0) (1 0.0) (-0.0 0) (-0.0 1) (+nan.0 3) (+inf.0 -inf.0)
    (536870911 2) (18446744073709551616 7) (not-a-number) (0 not-a-number)))

;; Shared by the runtime matrix and the library published for source-free tests.
(define arithmetic-fold-cases
  (append
   (for/list ([row (in-list arithmetic-constant-fold-examples)])
     (define name (car row))
     (define call (caddr (cadr row)))
     (list (string->symbol (format "arithmetic-literal-~a" name))
           `(list ,call (runtime-apply ,name ',(cdr call)))
           `(returned (,(caddr row) ,(caddr row)))))
   `((exact-sum-fold (runtime-apply ,exact-sum-fold-repro '(#t)) (returned 8))
     (inexact-product-fold (runtime-apply ,inexact-product-fold-repro '(0.1))
                           (returned 0.9000000000000001))
     (constant-division-refusal
      (with-handlers ([exn:fail:contract:divide-by-zero? (lambda (_) 'divide-by-zero)])
        (,constant-division-fold-repro))
      (returned divide-by-zero))
     (division-run-refusal
      (with-handlers ([exn:fail:contract:divide-by-zero? (lambda (_) 'divide-by-zero)])
        (runtime-apply ,division-run-fold-repro '(#t)))
      (returned divide-by-zero)))
   '((bitwise-zero-keeps-effect
      (let ([count 0])
        (define result (bitwise-and 0 (if (begin (set! count (add1 count)) #t) 1 2)))
        (list result count))
      (returned (0 1)))
     (bitwise-zero-keeps-type-check
      (runtime-apply (lambda (produce) (bitwise-and 0 (produce))) (list (lambda () 1.0)))
      contract)
     (numeric-zero-keeps-value-count
      (runtime-apply (lambda (produce) (* 0 (produce))) (list (lambda () (values 1 2))))
      arity))))
