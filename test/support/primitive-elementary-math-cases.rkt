#lang racket/base

(require racket/match)

(provide elementary-math-arities elementary-math-arity-checks elementary-math-primitives
         elementary-math-boolean-primitives elementary-math-single-refinements
         elementary-math-arguments elementary-math-imports elementary-math-cases-for)

(define elementary-math-boolean-primitives
  '(exact? inexact? inexact-real? nan? infinite?))

(define elementary-math-arities
  (append
   (for/list ([name (in-list elementary-math-boolean-primitives)]) (cons name 1))
   '((exact->inexact . 1) (inexact->exact . 1) (real->double-flonum . 1) (rationalize . 2)
     (make-rectangular . 2) (make-polar . 2) (real-part . 1) (imag-part . 1)
     (magnitude . 1) (angle . 1) (conjugate . 1)
     (sqrt . 1) (expt . 2) (exp . 1) (log 1 2)
     (sin . 1) (cos . 1) (tan . 1) (asin . 1) (acos . 1) (atan 1 2))))

(define elementary-math-primitives (map car elementary-math-arities))

(define elementary-math-single-refinements
  '(nan? infinite? exact->inexact rationalize magnitude angle conjugate
    sqrt exp log sin cos tan asin acos atan))

(define elementary-math-arity-checks
  (for/list ([entry (in-list elementary-math-arities)])
    (define arity (cdr entry))
    (for/list ([count '(0 1 2 3 6)])
      (if (list? arity) (and (memv count arity) #t) (= count arity)))))

;; elementary-math-arguments : symbol? -> (listof list?)
;;   Cover the supported call shapes and numeric representations with reference inputs.
(define (elementary-math-arguments name)
  (case name
    [(exact? inexact? inexact-real?)
     '((1) (1/2) (536870912) (-0.0) (+nan.0) (+inf.0) (1+2i) (1.0+0.0i) (#f))]
    [(nan? infinite?) '((1/2) (536870912) (-0.0) (+nan.0) (-inf.0) (1+2i) (#f))]
    [(exact->inexact) '((1/2) (9007199254740993) (-0.0) (1+2i) (+inf.0) (#f))]
    [(inexact->exact) '((1.5) (2.3) (-0.0) (1.0+2.0i) (+nan.0) (+inf.0) (#f))]
    [(real->double-flonum) '((1/2) (9007199254740993) (-0.0) (+nan.0) (1+2i) (#f))]
    [(rationalize) '((3/10 1/10) (0.25 0.0) (1/2 0.0) (1/3 1/100) (1+2i 1/2) (7 #f))]
    [(make-rectangular) '((2 0) (2 3/2) (2.0 -0.0) (-0.0 2) (#f 0) (0 1+2i))]
    [(make-polar) '((3 0) (0 -1.0) (2 -0.0) (0 #f) (1+2i 0))]
    [(real-part imag-part) '((1/2) (536870912) (-0.0) (2+3i) (2.0-0.0i) (#f))]
    [(magnitude) '((3+4i) (3.0+4.0i) (-0.0) (-1/2) (+inf.0) (#f))]
    [(angle) '((1) (0) (0.0) (-0.0) (-2) (+i) (2.0+0.0i) (#f))]
    [(conjugate) '((2+3i) (-0.0+2.0i) (1/3) (-0.0) (#f))]
    [(sqrt) '((9/16) (-4) (3+4i) (2) (-0.0) (+nan.0) (+inf.0) (#f))]
    [(expt) '((3 -2) (2 40) (-4 1/2) (1+2i 2) (0 0) (0 -1) (2.0 3.0) (2 #f))]
    [(exp) '((0) (-0.0) (+inf.0) (-inf.0) (+nan.0) (#f))]
    [(log) '((1) (1.0) (0) (0.0) (-1) (-0.0) (8 2) (1 1) (1 2) (1 #f) (#f))]
    [(sin cos tan) '((0) (-0.0) (+inf.0) (+nan.0) (#f))]
    [(asin) '((0) (-0.0) (1) (-1) (+nan.0) (#f))]
    [(acos) '((1) (1.0) (-1) (0) (+nan.0) (#f))]
    [(atan) '((0) (-0.0) (0 0) (0 1) (0 0.0) (0 -0.0) (0.0 0.0)
              (-0.0 1) (0 -1) (0 +nan.0) (0 #f) (0 1+2i) (1 1))]
    [else (error 'elementary-math-arguments "missing sample inputs for ~s" name)]))

(define runtime-repros
  '((exactness-number-contract (exact? #f) contract)
    (inexactness-number-contract (inexact? #f) contract)
    (nan-is-inexact-real (inexact-real? +nan.0) (returned #t))
    (nan-exact-rational (nan? 1/2) (returned #f))
    (infinite-exact-rational (infinite? 1/2) (returned #f))
    (nan-real-contract (nan? #f) contract)
    (infinite-real-contract (infinite? #f) contract)
    (atan-exact-origin (atan 0 0) (returned divide-by-zero))
    (atan-exact-positive-axis (atan 0 1) (returned 0))
    (atan-inexact-positive-origin (atan 0 0.0) (returned 0))))

;; repro-context : list? boolean? -> list?
;;   Check the same observed value or exception through both call paths.
(define (repro-context row first-class?)
  (match-define (list label (list name args ...) expected) row)
  (define call (if first-class? `(runtime-apply ,name (list ,@args)) (cadr row)))
  (define expression
    (if (equal? expected '(returned divide-by-zero))
        `(with-handlers ([exn:fail:contract:divide-by-zero? (lambda (e) 'divide-by-zero)])
           ,call)
        call))
  (list (if first-class? (string->symbol (format "~a-first-class" label)) label)
        expression expected))

(define elementary-math-contexts
  '((atan-inexact-origin (atan 0.0 0.0) (returned 0.0))
    (atan-negative-zero-axis (atan 0 -0.0) (returned 3.141592653589793))
    (atan-inexact-signed-y (atan -0.0 1) (returned -0.0))
    (atan-rejects-complex-coordinate (atan 0 1+2i) contract)
    (atan-rejects-bad-coordinate (atan 0 #f) contract)
    (sqrt-forwarding (let ([result (sqrt -4)]) result) (returned 0+2i))
    (conjugate-forwarding (let ([result (conjugate 2+3i)]) result) (returned 2-3i))
    (rationalize-forwarding (let ([result (rationalize 3/10 1/10)]) result) (returned 1/3))
    (log-optional-forwarding (let ([result (log 8 2)]) result) (returned 3.0))
    (conversion-forwarded-error (let ([result (inexact->exact +inf.0)]) result) contract)
    (sqrt-operand-count (sqrt (values 1 2)) arity)
    (math-shadowed-sqrt
     (let ([sqrt (lambda (x) (values x 'extra))])
       (let ([result (sqrt 4)]) result))
     arity)
    (math-shadowed-exactness
     (let ([exact? (lambda (x) 'truthy)])
       (let ([same? (lambda (x) (boolean=? (exact? x) #t))]) (same? 1)))
     contract)
    (boolean-result-preserves-argument-check
     (let ([test (lambda (x) (boolean=? (exact? x) #t))]) (test #f))
     contract)
    (boolean-result-preserves-operand-count (boolean=? (nan? (values)) #t) arity)
    (boolean-result-preserves-operand-effect
     (let ([count 0])
       (define (yes? x) (boolean=? (nan? (begin (set! count (add1 count)) x)) #t))
       (list (yes? +nan.0) count))
     (returned (#t 1)))
    (math-operand-order
     (let ([events '()])
       (define result
         (let ([value (atan (begin (set! events (cons 'y events)) 0)
                            (begin (set! events (cons 'x events)) 1))])
           value))
       (list result (reverse events)))
     (returned (0 (y x))))
    (math-unused-check (begin (nan? 'bad) 'done) contract)))

(define elementary-math-imports
  '((require (only-in racket/base [exact? renamed-exact?] [sqrt renamed-sqrt]
                      [log renamed-log] [atan renamed-atan] [rationalize renamed-rationalize])
             (only-in racket/math nan? infinite? conjugate [nan? renamed-nan?]))))

;; elementary-math-cases-for : boolean? -> list?
;;   Include renamed Racket core and math imports in module builds.
(define (elementary-math-cases-for module?)
  (append
   (for*/list ([row (in-list runtime-repros)] [first-class? '(#f #t)])
     (repro-context row first-class?))
   elementary-math-contexts
   (if module?
       '((math-renamed-sqrt (let ([value (renamed-sqrt -9)]) value) (returned 0+3i))
         (math-renamed-exact (renamed-exact? #f) contract)
         (math-renamed-log (renamed-log 8 2) (returned 3.0))
         (math-renamed-atan (runtime-apply renamed-atan (list 0 1)) (returned 0))
         (math-renamed-rationalize (renamed-rationalize 3/10 1/10) (returned 1/3))
         (math-renamed-nan (renamed-nan? 1/2) (returned #f)))
       '())))
