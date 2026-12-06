#lang racket/base

(require racket/match)

(provide fixnum-arities fixnum-arity-checks fixnum-primitives
         fixnum-boolean-primitives fixnum-single-refinements
         fixnum-arguments fixnum-imports fixnum-core-imports fixnum-cases-for)

(define fixnum-boolean-primitives '(fx= fx< fx<= fx> fx>=))

(define fixnum-arities
  `((fx+ . ,(arity-at-least 0)) (fx- . ,(arity-at-least 1)) (fx* . ,(arity-at-least 0))
    (fxabs . 1) (fxquotient . 2) (fxremainder . 2) (fxmodulo . 2)
    ,@(for/list ([name (in-list '(fx= fx< fx<= fx> fx>= fxmin fxmax))])
        (cons name (arity-at-least 1)))
    (fxand . ,(arity-at-least 0)) (fxior . ,(arity-at-least 0)) (fxxor . ,(arity-at-least 0))
    (fxnot . 1) (fxlshift . 2) (fxrshift . 2)
    (fx->fl . 1) (fl->fx . 1) (most-positive-fixnum . 0) (most-negative-fixnum . 0)))

(define fixnum-primitives (map car fixnum-arities))
(define fixnum-single-refinements '(most-positive-fixnum most-negative-fixnum))

(define fixnum-arity-checks
  (for/list ([entry (in-list fixnum-arities)])
    (define arity (cdr entry))
    (for/list ([count '(0 1 2 3 6)])
      (if (arity-at-least? arity) (>= count (arity-at-least-value arity)) (= count arity)))))

;; fixnum-arguments : symbol? -> (listof list?)
;;   Sample each fixed or variadic call shape with arguments common to both fixnum widths.
(define (fixnum-arguments name)
  (case name
    [(fx+ fx*) '(() (-3) (7 3) (1 2 3 4) (#f) (1 #\a 3))]
    [(fx-) '((-8) (7 3) (10 2 3 4) (10 2 3 4 5) (#f) (1 2 'bad))]
    [(fxabs) '((-7) (0) (7) (#f) (#\a))]
    [(fxquotient fxremainder fxmodulo) '((-7 3) (7 -3) (12 3) (4 0) (4 2.0) (#f 2))]
    [(fx=) '((7) (3 3 3) (2 1 2) (2 1 #f) (0 #f) (#f))]
    [(fx< fx<=) '((7) (1 2 3) (3 2 1) (2 1 #\a) (2 #f) (#f))]
    [(fx> fx>=) '((7) (3 2 1) (1 2 3) (1 2 #\a) (2 #f) (#f))]
    [(fxmin fxmax) '((7) (-7 1) (4 2 -1) (4 #f) (#\a) (2 1 'bad))]
    [(fxand fxior fxxor) '(() (7) (7 3) (31 21 5) (#f) (0 #f) (0 1 #f))]
    [(fxnot) '((0) (7) (-1) (#f) ('bad))]
    [(fxlshift fxrshift) '((11 2) (-11 2) (42 0) (1 -1) (1 #f) (#\a 1))]
    [(fx->fl) '((0) (5) (-7) (-536870912) (#f) (4.0))]
    [(fl->fx) '((0.0) (-1.75) (-536870912.0) (+nan.0) (+inf.0) (#f) (4))]
    [(most-positive-fixnum most-negative-fixnum) '(())]
    [else (error 'fixnum-arguments "missing sample inputs for ~s" name)]))

(define runtime-repros
  '((fx-subtract-four (fx- 10 2 3 4) (returned 1))
    (fx-subtract-five (fx- 10 2 3 4 5) (returned -4))
    (fx-subtract-nullary (fx-) arity)
    (fx-order-nullary (fx<) arity)
    (fx-min-nullary (fxmin) arity)
    (fx-add-nullary (fx+) (returned 0))
    (fx-multiply-nullary (fx*) (returned 1))
    (fx-add-unary-contract (fx+ #f) contract)
    (fx-multiply-unary-contract (fx* #f) contract)
    (fx-equal-binary-contract (fx= 0 #f) contract)
    (fx-equal-unary-contract (fx= #f) contract)
    (fx-order-unary-contract (fx< #f) contract)
    (fx-order-late-contract (fx< 2 1 #f) contract)
    (fx-max-contract (fxmax 4 #f) contract)
    (fx-min-valid (fxmin 4 2 -1) (returned -1))
    (fx-and-unary-contract (fxand #f) contract)
    (fx-and-binary-contract (fxand 0 #f) contract)
    (fx-or-unary-contract (fxior #f) contract)
    (fx-xor-late-contract (fxxor 0 1 #f) contract)
    (fx-not-contract (fxnot #f) contract)
    (fx-abs-overflow (fxabs (most-negative-fixnum)) (returned overflow))
    (fx-abs-contract (fxabs #f) contract)
    (fx-quotient-overflow (fxquotient (most-negative-fixnum) -1) (returned overflow))
    (fx-quotient-zero (fxquotient 4 0) contract)
    (fx-remainder-boundary (fxremainder (most-negative-fixnum) -1) (returned 0))
    (fx-modulo-boundary (fxmodulo (most-negative-fixnum) -1) (returned 0))
    (fx-late-contract-after-overflow (fx+ (most-positive-fixnum) 1 #f) (returned overflow))
    (fx-left-shift-overflow (fxlshift 1 (integer-length (most-positive-fixnum))) (returned overflow))
    (fx-left-shift-negative (fxlshift 1 -1) contract)
    (fx-left-shift-width (fxlshift 0 (add1 (integer-length (most-positive-fixnum)))) contract)
    (fx-right-shift-negative (fxrshift 1 -1) contract)
    (fx-right-shift-width (fxrshift -1 (add1 (integer-length (most-positive-fixnum)))) contract)
    (fx-right-shift-last-bit (fxrshift -1 (integer-length (most-positive-fixnum))) (returned -1))
    (fx-conversion-overflow (fl->fx (exact->inexact (add1 (most-positive-fixnum)))) contract)))

;; repro-context : list? boolean? -> list?
;;   Check the same value or exception using a direct or first-class call.
(define (repro-context row first-class?)
  (match-define (list label (list name args ...) expected) row)
  (define call (if first-class? `(runtime-apply ,name (list ,@args)) (cadr row)))
  (define expression
    (if (equal? expected '(returned overflow))
        `(with-handlers ([exn:fail:contract:non-fixnum-result? (lambda (e) 'overflow)])
           ,call)
        call))
  (list (if first-class? (string->symbol (format "~a-first-class" label)) label)
        expression expected))

(define fixnum-contexts
  '((fx-overflow-operand-order
     (let ([events '()])
       (define (arg label value)
         (set! events (cons label events))
         value)
       (define outcome
         (with-handlers ([exn:fail:contract:non-fixnum-result? (lambda (e) 'overflow)])
           (fx+ (arg 'first (most-positive-fixnum))
                (arg 'second 1)
                (arg 'third -1)
                (arg 'fourth 0))))
       (list outcome (reverse events)))
     (returned (overflow (first second third fourth))))
    (fx-contract-operand-order
     (let ([events '()])
       (define (arg label value)
         (set! events (cons label events))
         value)
       (define outcome
         (with-handlers ([exn:fail:contract? (lambda (e) 'contract)])
           (fx* (arg 'first #f) (arg 'second 1) (arg 'third 2))))
       (list outcome (reverse events)))
     (returned (contract (first second third))))
    (fx-left-shift-boundary
     (= (fxlshift -1 (integer-length (most-positive-fixnum))) (most-negative-fixnum))
     (returned #t))
    (fx-generic-quotient
     (= (quotient (most-negative-fixnum) -1) (add1 (most-positive-fixnum)))
     (returned #t))
    (fx-forwarded-bound
     (fixnum? (let ([bound (most-negative-fixnum)]) bound))
     (returned #t))
    (fx-forwarded-subtraction (let ([difference (fx- 10 2 3 4)]) difference) (returned 1))
    (fx-boolean-result (boolean=? (fx>= 3 2 2) #t) (returned #t))
    (fx-boolean-contract (boolean=? (fx>= 1 2 #f) #f) contract)
    (fx-boolean-operand-count (boolean=? (fx= (values 1 2)) #t) arity)
    (fx-shadowed-comparison
     (let ([fx< (lambda (x y) 'truthy)]) (boolean=? (fx< 1 2) #t))
     contract)
    (fx-shadowed-bound
     (let ([most-positive-fixnum (lambda () (values 1 2))])
       (let ([value (most-positive-fixnum)]) value))
     arity)
    (fx-unused-check (begin (fxand #f) 'done) contract)))

(define fixnum-renames
  '([fx- renamed-fx-] [fx< renamed-fx<] [most-positive-fixnum renamed-most-positive-fixnum]))

(define fixnum-imports
  `((require racket/fixnum (only-in racket/fixnum ,@fixnum-renames))))

;; The source-free fixture exercises the core operations without the native
;; racket/fixnum module's separate fixnum-vector dependencies.
(define fixnum-core-imports
  `((require (only-in webracket/primitives ,@fixnum-primitives ,@fixnum-renames))))

;; fixnum-cases-for : boolean? -> list?
;;   Include renamed Racket core imports when compiling a module.
(define (fixnum-cases-for module?)
  (append
   (for*/list ([row (in-list runtime-repros)] [first-class? '(#f #t)])
     (repro-context row first-class?))
   fixnum-contexts
   (if module?
       '((fx-renamed-subtract (renamed-fx- 10 2 3 4) (returned 1))
         (fx-renamed-compare (runtime-apply renamed-fx< (list 2 1 #f)) contract)
         (fx-renamed-bound (= (renamed-most-positive-fixnum) (most-positive-fixnum)) (returned #t)))
       '())))
