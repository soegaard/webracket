#lang racket/base

(require racket/match)

(provide numeric-operation-arities numeric-operation-primitives numeric-operation-arity-checks
         numeric-operation-multiple-results numeric-operation-single-refinements
         numeric-operation-arguments numeric-operation-imports numeric-operation-cases-for
         numeric-operation-wasm-observation
         division-overflow-repros negative-root-repros)

(define numeric-operation-arities
  (list '(quotient . 2) '(remainder . 2) '(modulo . 2) '(quotient/remainder . 2)
        (cons 'gcd (arity-at-least 0)) (cons 'lcm (arity-at-least 0))
        '(integer-sqrt . 1) '(integer-sqrt/remainder . 1)
        '(round . 1) '(floor . 1) '(ceiling . 1) '(truncate . 1)
        '(exact-round . 1) '(exact-floor . 1) '(exact-ceiling . 1) '(exact-truncate . 1)
        '(numerator . 1) '(denominator . 1)
        '(bitwise-not . 1) '(bitwise-bit-set? . 2) '(bitwise-first-bit-set . 1)
        '(bitwise-bit-field . 3) '(arithmetic-shift . 2) '(integer-length . 1)))

(define numeric-operation-primitives (map car numeric-operation-arities))
(define numeric-operation-multiple-results '(quotient/remainder integer-sqrt/remainder))
(define numeric-operation-single-refinements
  '(quotient remainder floor ceiling truncate exact-round exact-floor exact-ceiling exact-truncate
    bitwise-first-bit-set bitwise-bit-field integer-length))

(define numeric-operation-arity-checks
  (for/list ([entry (in-list numeric-operation-arities)])
    (for/list ([count '(0 1 2 3 6)])
      (or (arity-at-least? (cdr entry)) (= count (cdr entry))))))

;; numeric-operation-arguments : symbol? -> (listof list?)
;;   Sample exactness, signed boundaries, contracts, and bounded bit widths.
(define (numeric-operation-arguments name)
  (case name
    [(quotient quotient/remainder)
     '((-536870912 -1) (536870912 2) (10.0 -3) (7 0) (1.5 2))]
    [(remainder modulo)
     '((-7 3) (7 -3) (536870912 3) (10.0 -3) (7 0) (#f 2))]
    [(gcd lcm) '(() (-42) (12 81.0) (1/2 1/3) (0 0.0) (6 10 15) (2 #f))]
    [(integer-sqrt integer-sqrt/remainder)
     '((-9) (-5.0) (-0.0) (81129638414606681695789005156409)
       (-1180591620717411303635) (+inf.0) (0.5))]
    [(round floor ceiling truncate exact-round exact-floor exact-ceiling exact-truncate)
     '((-5/2) (7/2) (-0.0) (536870912.0) (+inf.0) (+nan.0) (1+2i))]
    [(numerator denominator) '((7/9) (-0.0) (0.25) (536870912) (+inf.0) (#f))]
    [(bitwise-not bitwise-first-bit-set integer-length)
     '((0) (-1) (-536870912) (18446744073709551616) (1.0))]
    [(bitwise-bit-set?)
     '((9 3) (9 1) (-1 18446744073709551616) (18446744073709551616 64) (7 -1) (7 1.0))]
    [(bitwise-bit-field)
     '((13 0 3) (-1 29 33) (18446744073709551616 63 65) (13 3 3) (7 2 1) (#f 0 2))]
    [(arithmetic-shift)
     '((1 29) (-9 -3) (18446744073709551616 -64) (-1 -18446744073709551616) (2 1.0))]
    [else (error 'numeric-operation-arguments "missing sample inputs for ~s" name)]))

(define division-overflow-repros
  '((division-fixnum-overflow (quotient -536870912 -1) (returned 536870912))
    (division-fixnum-overflow-pair (quotient/remainder -536870912 -1) (returned 536870912 0))))

(define negative-root-repros
  '((negative-integer-root (integer-sqrt -9) (returned 0+3i))
    (negative-integer-root-pair (integer-sqrt/remainder -9) (returned 0+3i 0))))

(define numeric-operation-cases
  (append
   division-overflow-repros negative-root-repros
   (for/list ([row (in-list (append division-overflow-repros negative-root-repros))])
     (match-define (list label (list name args ...) expected) row)
     (list (string->symbol (format "~a-first-class" label))
           `(runtime-apply ,name (list ,@args)) expected))
   '((negative-root-minimum-fixnum (integer-sqrt/remainder -536870912) (returned 0+23170i -22012))
     (negative-root-bignum (integer-sqrt/remainder -1180591620717411303635)
                           (returned 0+34359738368i -211))
     (negative-root-inexact
      (let-values ([(root remainder) (integer-sqrt/remainder -5.0)])
        (list (real-part root) (imag-part root) (real-part remainder) (imag-part remainder)))
      (returned (0.0 2.0 -1.0 -0.0)))
     (root-negative-zero (integer-sqrt/remainder -0.0) (returned -0.0 -0.0))
     (root-infinite-input (integer-sqrt +inf.0) contract)
     (root-pair-infinite-input (integer-sqrt/remainder -inf.0) contract)
     (numeric-forwarded-quotient (let ([result (quotient -536870912 -1)]) result) (returned 536870912))
     (numeric-forwarded-floor (let ([result (floor -5/2)]) result) (returned -3))
     (numeric-forwarded-divide-by-zero (let ([result (quotient 7 0)]) result) contract)
     (discarded-divide-by-zero (begin (quotient 7 0) 'done) contract)
     (division-pair-in-single-binding (let ([result (quotient/remainder 7 3)]) result) arity)
     (root-pair-in-single-binding (let ([result (integer-sqrt/remainder 7)]) result) arity)
     (numeric-operand-order
      (let ([events '()])
        (define result
          (let ([value (quotient (begin (set! events (cons 'left events)) -536870912)
                                 (begin (set! events (cons 'right events)) -1))])
            value))
        (list result (reverse events)))
      (returned (536870912 (left right))))
     (numeric-operand-value-count (floor (values 1 2)) arity)
     (numeric-shadowed-floor
      (let ([floor (lambda (n) (values n 'extra))])
        (let ([result (floor 3)]) result))
      arity))))

(define numeric-operation-imports
  '((require (only-in racket/math exact-round exact-floor exact-ceiling exact-truncate
                       [exact-round renamed-exact-round])
             (only-in racket/base [quotient renamed-quotient] [floor renamed-floor]
                      [integer-sqrt/remainder renamed-integer-sqrt/remainder]
                      [bitwise-bit-set? renamed-bitwise-bit-set?]))))

;; numeric-operation-wasm-observation : datum? -> datum?
;;   Expect exact zero when an lcm argument is exact zero, as in the number-tower suite.
(define (numeric-operation-wasm-observation native)
  (match native
    [`(observation ,id lcm ,style (,exact-zero ((any number real flonum) 0.0)) ,after ,same-port? ,events
                  (returned (((any number real flonum) 0.0)) ,aliases))
     #:when (equal? exact-zero '((any number real exact-integer exact-nonnegative-integer byte fixnum) 0))
     `(observation ,id lcm ,style (,exact-zero ((any number real flonum) 0.0)) ,after ,same-port? ,events
                   (returned (,exact-zero) ,aliases))]
    [_ native]))

;; numeric-operation-cases-for : boolean? -> list?
;;   Include binding-identity and provider controls where modules are available.
(define (numeric-operation-cases-for module?)
  (append
   numeric-operation-cases
   (if module?
       '((numeric-renamed-quotient (renamed-quotient -536870912 -1) (returned 536870912))
         (numeric-renamed-exact-round (renamed-exact-round -5/2) (returned -2))
         (numeric-renamed-floor (renamed-floor -5/2) (returned -3))
         (numeric-renamed-root-pair (renamed-integer-sqrt/remainder -5) (returned 0+2i -1))
         (numeric-renamed-bit-test (renamed-bitwise-bit-set? 9 3) (returned #t)))
       '())))
