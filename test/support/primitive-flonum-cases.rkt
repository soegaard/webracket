#lang racket/base

(require racket/match)

(provide flonum-arities flonum-arity-checks flonum-primitives
         flonum-boolean-primitives flonum-single-refinements flonum-arguments
         flonum-imports flonum-cases-for)

(define flonum-boolean-primitives '(fl= fl< fl<= fl> fl>=))

(define flonum-arities
  `((fl+ . ,(arity-at-least 0)) (fl- . ,(arity-at-least 1))
    (fl* . ,(arity-at-least 0)) (fl/ . ,(arity-at-least 1)) (flabs . 1)
    ,@(for/list ([name (in-list '(fl= fl< fl<= fl> fl>= flmin flmax))])
        (cons name (arity-at-least 1)))
    (flround . 1) (flfloor . 1) (flceiling . 1) (fltruncate . 1) (flsingle . 1)
    (fllog . 1) (flexp . 1) (flsqrt . 1)
    (flsin . 1) (flcos . 1) (fltan . 1) (flasin . 1) (flacos . 1) (flatan . 1)
    (flexpt . 2) (->fl . 1) (fl->exact-integer . 1) (flbit-field . 3)))

(define flonum-primitives (map car flonum-arities))
(define flonum-single-refinements
  '(flfloor flceiling fltruncate flexp flsqrt flsin flcos fltan flasin flacos flexpt flbit-field))

(define flonum-arity-checks
  (for/list ([entry (in-list flonum-arities)])
    (define arity (cdr entry))
    (for/list ([count '(0 1 2 3 6)])
      (if (arity-at-least? arity) (>= count (arity-at-least-value arity)) (= count arity)))))

;; flonum-arguments : symbol? -> (listof list?)
;;   Sample the calling conventions and IEEE edge values with portable math inputs.
(define (flonum-arguments name)
  (case name
    [(fl+) '(() (-0.0) (1.0 2.0) (-1e16 0.0 1e16 1.0) (+inf.0 -inf.0) (#f) (1.0 0 2.0))]
    [(fl-) '((0.0) (-0.0) (7.0 3.0) (10.0 2.0 3.0 4.0) (+inf.0 +inf.0) (#f) (3.0 #f 4.0))]
    [(fl*) '(() (-0.0) (7.0 3.0) (-0.0 3.0 5.0) (0.0 +inf.0) (#f) (1.0 0 2.0))]
    [(fl/) '((-0.0) (2.0) (0.0 0.0) (42.0 2.0 3.0 7.0) (1.0 -0.0) (#f) (3.0 1.0 #f))]
    [(flabs) '((-0.0) (-13.0) (-inf.0) (+nan.0) (1) (#f))]
    [(fl=) '((7.0) (+nan.0) (-0.0 0.0) (2.0 2.0 2.0) (2.0 1.0 #f) (2.0 +nan.0) (#f))]
    [(fl< fl<=) '((7.0) (0.0 1.0) (1.0 2.0 3.0) (2.0 1.0 #f) (+nan.0 1.0 #f) (-inf.0 +inf.0) (2))]
    [(fl> fl>=) '((7.0) (1.0 0.0) (3.0 2.0 1.0) (1.0 2.0 #f) (+nan.0 1.0 #f) (+inf.0 -inf.0) (2))]
    [(flmin flmax) '((7.0) (0.0 -0.0) (-0.0 0.0) (4.0 2.0 -1.0) (+nan.0 3.0) (3.0 +nan.0) (+nan.0 #f))]
    [(flround flfloor flceiling fltruncate) '((-0.0) (2.5) (-2.5) (+inf.0) (+nan.0) (2))]
    [(flsingle) '((16777217.0) (-0.0) (+inf.0) (+nan.0) (1))]
    [(fllog) '((1.0) (0.0) (-1.0) (+inf.0) (1))]
    [(flexp) '((0.0) (-inf.0) (+inf.0) (+nan.0) (1))]
    [(flsqrt) '((9.0) (-0.0) (-1.0) (+inf.0) (1))]
    [(flsin flcos fltan) '((0.0) (-0.0) (+inf.0) (+nan.0) (1))]
    [(flasin flacos) '((1.0) (0.0) (-0.0) (2.0) (+nan.0) (1))]
    [(flatan) '((0.0) (-0.0) (+inf.0) (+nan.0) (1))]
    [(flexpt) '((-1.0 +inf.0) (-2.0 0.5) (-0.0 3.0) (2.0 10.0) (1.0 #f) (1 2.0))]
    [(->fl) '((0) (536870912) (-536870913) (9007199254740993) (5.0) (1/2) (#f))]
    [(fl->exact-integer) '((-0.0) (536870912.0) (-536870913.0) (1e100) (1.5) (+nan.0) (+inf.0) (1))]
    [(flbit-field) '((-0.0 0 64) (-0.0 63 64) (1.0 0 64) (1.0 64 64)
                    (1.0 65 65) (1.0 62 61) (1.0 -1 64) (1.0 0 1.0) (#f 0 64))]
    [else (error 'flonum-arguments "missing sample inputs for ~s" name)]))

(define runtime-repros
  '((arithmetic
     (fl-add-unary-contract (fl+ #f) contract)
     (fl-multiply-unary-contract (fl* #f) contract)
     (fl-add-nullary (fl+) (returned 0.0))
     (fl-multiply-nullary (fl*) (returned 1.0))
     (fl-subtract-nullary (fl-) arity)
     (fl-divide-nullary (fl/) arity)
     (fl-subtract-four (fl- 10.0 2.0 3.0 4.0) (returned 1.0))
     (fl-add-rounding-order (fl+ -1e16 0.0 1e16 1.0) (returned 1.0))
     (fl-add-three (fl+ 1.0 2.0 3.0) (returned 6.0))
     (fl-multiply-three (fl* 2.0 3.0 4.0) (returned 24.0))
     (fl-divide-three (fl/ 48.0 2.0 4.0) (returned 6.0))
     (fl-negation-positive-zero (fl- 0.0) (returned -0.0))
     (fl-negation-negative-zero (fl- -0.0) (returned 0.0))
     (fl-add-negative-zero (fl+ -0.0) (returned -0.0))
     (fl-multiply-negative-zero (fl* -0.0) (returned -0.0))
     (fl-reciprocal-negative-zero (fl/ -0.0) (returned -inf.0)))
    (binary-comparisons
     (fl-equal-signed-zero (fl= -0.0 +0.0) (returned #t))
     (fl-less-nan (fl< +nan.0 0.0) (returned #f))
     (fl-less-two (fl< 1.0 2.0) (returned #t))
     (fl-less-binary-contract (fl< 0 1.0) contract)
     (fl-min-two (flmin 2.0 1.0) (returned 1.0))
     (fl-min-positive-tie (flmin -0.0 +0.0) (returned 0.0))
     (fl-min-negative-tie (flmin +0.0 -0.0) (returned -0.0))
     (fl-max-positive-tie (flmax -0.0 +0.0) (returned 0.0))
     (fl-max-negative-tie (flmax +0.0 -0.0) (returned -0.0))
     (fl-min-nan (flmin +nan.0 3.0) (returned +nan.0))
     (fl-max-nan (flmax 3.0 +nan.0) (returned +nan.0))
     (fl-min-late-contract (flmin +nan.0 #f) contract))
    (variadic-comparisons
     (fl-equal-nullary (fl=) arity)
     (fl-equal-single (fl= +nan.0) (returned #t))
     (fl-equal-unary-contract (fl= #f) contract)
     (fl-less-three (fl< 1.0 2.0 3.0) (returned #t))
     (fl-less-late-contract (fl< 2.0 1.0 #f) contract)
     (fl-greater-late-contract (fl> 1.0 2.0 #f) contract)
     (fl-less-equal-late-contract (fl<= 2.0 1.0 #f) contract)
     (fl-greater-equal-late-contract (fl>= 1.0 2.0 #f) contract)
     (fl-equal-late-contract (fl= 1.0 2.0 #f) contract))
    (wide
     (fl-convert-large-exact (->fl 536870912) (returned 536870912.0))
     (fl-convert-negative-bignum (->fl -536870913) (returned -536870913.0))
     (fl-convert-rounded-bignum (->fl 9007199254740993) (returned 9007199254740992.0))
     (fl-convert-fractional-exact (->fl 1/2) contract)
     (fl-exact-large-positive (fl->exact-integer 536870912.0) (returned 536870912))
     (fl-exact-large-negative (fl->exact-integer -536870913.0) (returned -536870913))
     (fl-exact-negative-zero (fl->exact-integer -0.0) (returned 0))
     (fl-exact-nonintegral (fl->exact-integer 1.5) contract)
     (fl-exact-infinite (fl->exact-integer +inf.0) contract)
     (fl-exact-nan (fl->exact-integer +nan.0) contract)
     (fl-bits-unsigned (flbit-field -0.0 0 64) (returned 9223372036854775808))
     (fl-bits-positive (flbit-field 1.0 0 64) (returned 4607182418800017408))
     (fl-bits-sign (flbit-field -0.0 63 64) (returned 1))
     (fl-bits-empty (flbit-field -0.0 64 64) (returned 0))
     (fl-bits-reversed (flbit-field 1.0 4 3) contract)
     (fl-bits-too-large (flbit-field 1.0 0 65) contract))))

(define flonum-repro-groups (map car runtime-repros))

;; flonum-repro-cases : symbol? -> list?
;;   Exercise each reproduction through both the direct and first-class routes.
(define (flonum-repro-cases group)
  (for*/list ([row (in-list (cdr (assq group runtime-repros)))] [first-class? '(#f #t)])
    (match-define (list label (list name args ...) expected) row)
    (if first-class?
        (list (string->symbol (format "~a-first-class" label)) `(runtime-apply ,name (list ,@args)) expected)
        row)))

(define contexts
  '((fl-direct-operand-order
     (let ([events '()])
       (define (arg label value)
         (set! events (cons label events))
         value)
       (define result
         (fl+ (arg 'first -1e16) (arg 'second 0.0) (arg 'third 1e16) (arg 'fourth 1.0)))
       (list result (reverse events)))
     (returned (1.0 (first second third fourth))))
    (fl-contract-operand-order
     (let ([events '()])
       (define (arg label value)
         (set! events (cons label events))
         value)
       (define outcome
         (with-handlers ([exn:fail:contract? (lambda (_) 'contract)])
           (runtime-apply fl+
                          (list (arg 'first #f) (arg 'second 2.0)
                                (arg 'third 3.0) (arg 'fourth 4.0)))))
       (list outcome (reverse events)))
     (returned (contract (first second third fourth))))
    (fl-comparison-operand-order
     (let ([events '()])
       (define (arg label value)
         (set! events (cons label events))
         value)
       (define outcome
         (with-handlers ([exn:fail:contract? (lambda (_) 'contract)])
           (fl< (arg 'first 2.0) (arg 'second 1.0) (arg 'third #f))))
       (list outcome (reverse events)))
     (returned (contract (first second third))))
    (fl-approximate-transcendentals
     (and (< (abs (- (flsin 0.5) 0.479425538604203)) 1e-14)
          (< (abs (- (fllog 2.0) 0.6931471805599453)) 1e-14))
     (returned #t))
    (fl-generic-subtraction (- 10.0 2.0) (returned 8.0))
    (fl-generic-division (/ 24.0 3.0) (returned 8.0))
    (fl-generic-comparison (< 2.0 3.0) (returned #t))
    (fl-forwarded-floor (let ([value (flfloor -1.5)]) value) (returned -2.0))
    (fl-forwarded-bits (let ([bits (flbit-field -0.0 0 64)]) bits) (returned 9223372036854775808))
    (fl-forwarded-contract (let ([value (flsqrt #f)]) value) contract)
    (fl-boolean-result (boolean=? (fl>= 3.0 2.0 2.0) #t) (returned #t))
    (fl-boolean-contract (boolean=? (fl>= 1.0 2.0 #f) #f) contract)
    (fl-boolean-operand-count (boolean=? (fl= (values 1.0 2.0)) #t) arity)
    (fl-shadowed-comparison
     (let ([fl< (lambda (x y) 'truthy)]) (boolean=? (fl< 1.0 2.0) #t))
     contract)
    (fl-shadowed-floor
     (let ([flfloor (lambda (x) (values x 'extra))])
       (let ([value (flfloor 1.0)]) value))
     arity)
    (fl-unused-check (begin (fl+ #f) 'done) contract)))

(define flonum-imports
  `((require (only-in racket/flonum ,@flonum-primitives
                      [fl- renamed-fl-] [fl< renamed-fl<] [flfloor renamed-flfloor]
                      [fl->exact-integer renamed-fl->exact-integer]))))

;; flonum-cases-for : boolean? -> list?
;;   Add renamed imports in module builds and preserve every runtime repro.
(define (flonum-cases-for module?)
  (append
   (apply append (map flonum-repro-cases flonum-repro-groups))
   contexts
   (if module?
       '((fl-renamed-subtract (renamed-fl- 10.0 2.0 3.0 4.0) (returned 1.0))
         (fl-renamed-compare (runtime-apply renamed-fl< (list 2.0 1.0 #f)) contract)
         (fl-renamed-floor (let ([value (renamed-flfloor -1.5)]) value) (returned -2.0))
         (fl-renamed-convert (renamed-fl->exact-integer 536870912.0) (returned 536870912)))
       '())))
