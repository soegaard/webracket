#lang racket/base

(require racket/match)

(provide numeric-predicate-arities numeric-predicate-primitives numeric-predicate-arity-checks
         numeric-predicate-available?
         numeric-predicate-refinements numeric-predicate-arguments numeric-predicate-imports
         parity-repros numeric-predicate-cases-for)

(define numeric-predicate-arities
  '((complex? . 1) (flonum? . 1) (double-flonum? . 1) (single-flonum? . 1)
    (single-flonum-available? . 0) (fixnum-for-every-system? . 1) (fxzero? . 1) (byte? . 1)
    (exact-nonnegative-integer? . 1) (exact-positive-integer? . 1)
    (positive-integer? . 1) (negative-integer? . 1) (nonpositive-integer? . 1) (nonnegative-integer? . 1)
    (natural? . 1) (positive? . 1) (negative? . 1) (even? . 1) (odd? . 1)))

(define numeric-predicate-primitives (map car numeric-predicate-arities))
(define numeric-predicate-refinements
  '(double-flonum? fixnum-for-every-system? fxzero? positive-integer? negative-integer?
    nonpositive-integer? nonnegative-integer? natural? odd?))

;; numeric-predicate-available? : symbol? boolean? -> boolean?
;;   Keep the private fixnum provider out of the ordinary module fixture, where
;;   its implementation module is unsupported. Bootstrap calls the core entry.
(define (numeric-predicate-available? name ordinary-module?)
  (or (not ordinary-module?) (not (eq? name 'fixnum-for-every-system?))))

;; numeric-predicate-arity-checks : boolean? -> list?
;;   Supply the first-class arity answers independently of metadata.
(define (numeric-predicate-arity-checks ordinary-module?)
  (for/list ([entry (in-list numeric-predicate-arities)]
             #:when (numeric-predicate-available? (car entry) ordinary-module?))
    (for/list ([n '(0 1 2 3 6)]) (= n (cdr entry)))))

;; numeric-predicate-arguments : symbol? -> (listof list?)
;;   Supply representation boundaries and checked inputs independently of metadata.
(define (numeric-predicate-arguments name)
  (case name
    [(complex?) '((#f) (1/2) (1+2i) (1.0+2.0i) (+nan.0))]
    [(flonum? double-flonum? single-flonum?) '((#f) (1) (-0.0) (+nan.0) (1.0+2.0i))]
    [(single-flonum-available?) '(())]
    [(fixnum-for-every-system?) '((#f) (-536870913) (-536870912) (536870911) (536870912))]
    [(fxzero?) '((#f) (0) (1) (-0.0) (536870912))]
    [(byte?) '((#f) (-1) (0) (255) (256) (255.0))]
    [(exact-nonnegative-integer? exact-positive-integer? natural?)
     '((#f) (0) (1.0) (536870912) (-536870913))]
    [(positive-integer? negative-integer? nonpositive-integer? nonnegative-integer?)
     '((#f) (-1.0) (-0.0) (1.0) (1/2) (+inf.0))]
    [(positive? negative?)
     '((#f) (1+2i) (-1/2) (-0.0) (+nan.0) (+inf.0) (-inf.0) (536870912) (-536870913))]
    [(even? odd?)
     '((#f) (1.5) (1+2i) (-0.0) (+nan.0) (+inf.0) (-inf.0)
       (536870912) (-536870913) (2147483648.0) (2147483649.0))]
    [else (error 'numeric-predicate-arguments "missing sample inputs for ~s" name)]))

(define parity-repros
  '((parity-large-even (even? 2147483648.0) (returned #t))
    (parity-large-odd (odd? 2147483649.0) (returned #t))))

(define numeric-predicate-cases
  (append
   parity-repros
   (for/list ([row (in-list parity-repros)])
     (match-define (list label (list name n) expected) row)
     (list (string->symbol (format "~a-first-class" label))
           `(runtime-apply ,name (list ,n)) expected))
   '((parity-negative-boundary
      (list (even? -2147483648.0) (odd? -2147483649.0) (even? 2147483647.0))
      (returned (#t #t #f)))
     (parity-flonum-precision-boundary
      (list (odd? 9007199254740991.0) (even? 9007199254740992.0)
            (odd? -9007199254740991.0) (even? -9007199254740992.0)
            (even? 1.7976931348623157e308))
      (returned (#t #t #t #t #t)))
     (numeric-signed-zero
      (list (even? -0.0) (odd? -0.0) (fxzero? -0.0) (positive? -0.0) (negative? -0.0))
      (returned (#t #f #f #f #f)))
     (numeric-exactness-of-integer-predicates
      (list (positive-integer? 1.0) (exact-positive-integer? 1.0) (natural? 1.0)
            (negative-integer? -1.0) (nonnegative-integer? -0.0))
      (returned (#t #f #f #t #t)))
     (numeric-discarded-complex-sign (begin (positive? 1+2i) 'done) contract)
     (numeric-discarded-nan-parity (begin (odd? +nan.0) 'done) contract)
     (numeric-discarded-infinite-parity (begin (even? +inf.0) 'done) contract)
     (numeric-sign-operand-once
      (let ([calls 0])
        (define result (observe-single-result
                        (lambda () (negative? (begin (set! calls (add1 calls)) #f)))))
        (list result calls))
      (returned (contract 1)))
     (numeric-parity-operand-value-count (odd? (values 1 2)) arity)
     (numeric-shadowed-parity
      (let ([odd? (lambda (n) (values n 'extra))])
        (let ([result (odd? 3)]) result))
      arity))))

;; numeric-predicate-imports : boolean? -> list?
;;   Resolve the same numeric predicates through each language's supported exports.
(define (numeric-predicate-imports native?)
  (define math-names '(positive-integer? negative-integer? nonpositive-integer? nonnegative-integer? natural?))
  `((require (only-in racket/math ,@math-names [positive-integer? renamed-positive-integer?])
             ,@(if native? '((only-in racket/fixnum fixnum-for-every-system?)) '())
             (only-in webracket/primitives fxzero?)
             (only-in racket/base [odd? renamed-odd?] [double-flonum? renamed-double-flonum?]))))

(define module-numeric-predicate-cases
  '((numeric-renamed-parity (renamed-odd? 2147483649.0) (returned #t))
    (numeric-renamed-integer-predicate (renamed-positive-integer? 1.0) (returned #t))
    (numeric-renamed-double-flonum (renamed-double-flonum? -0.0) (returned #t))))

;; numeric-predicate-cases-for : boolean? -> list?
;;   Exercise renamed imports in modules and the cross-platform fixnum range in bootstrap.
(define (numeric-predicate-cases-for module?)
  (append numeric-predicate-cases
          (if module?
              module-numeric-predicate-cases
              '((numeric-cross-platform-fixnum-range
                 (list (fixnum-for-every-system? -536870913) (fixnum-for-every-system? -536870912)
                       (fixnum-for-every-system? 536870911) (fixnum-for-every-system? 536870912))
                 (returned (#f #t #t #f)))))))
