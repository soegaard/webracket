#lang racket/base

(require racket/match
         (only-in "bounded-induction.rkt" fixnum-literal)
         (only-in "wasm-utils.rkt" Imm)
         (only-in "immediates.rkt" fixnum-mask fixnum-shift most-positive-fixnum))

(provide specialize-bitwise specialize-zero-test bitwise-disjoint-helper
         operand-limit integer-result-fact (rename-out [tagged tagged-fixnum]))

;; specialize-zero-test : datum? hash? -> datum?
;;   Test a proven fixnum directly. Keep matching outside the large code generator.
(define (specialize-zero-test call bounds)
  (match call
    [`(call $zero? (local.get ,id))
     #:when (hash-ref bounds id #f)
     `(select (result (ref eq)) ,(Imm #t) ,(Imm #f)
              (ref.eq (local.get ,id) ,(Imm 0)))]
    [_ call]))

;; bitwise-disjoint-helper : -> datum?
;;   Test common limbs without constructing an integer. The checked fallback
;;   handles negative operands, fixnums and contract errors in source order.
(define (bitwise-disjoint-helper)
  '(func $bitwise-disjoint? (param $x (ref eq)) (param $y (ref eq)) (result (ref eq))
     (local $a (ref $I32Array)) (local $b (ref $I32Array)) (local $i i32)
     (block $fallback
       (br_if $fallback (i32.eqz (ref.test (ref $Bignum) (local.get $x))))
       (br_if $fallback (i32.eqz (ref.test (ref $Bignum) (local.get $y))))
       (br_if $fallback (i32.lt_s (struct.get $Bignum $sign (ref.cast (ref $Bignum) (local.get $x)))
                                  (i32.const 0)))
       (br_if $fallback (i32.lt_s (struct.get $Bignum $sign (ref.cast (ref $Bignum) (local.get $y)))
                                  (i32.const 0)))
       (local.set $a (struct.get $Bignum $limbs (ref.cast (ref $Bignum) (local.get $x))))
       (local.set $b (struct.get $Bignum $limbs (ref.cast (ref $Bignum) (local.get $y))))
       (local.set $i (select (array.len (local.get $a)) (array.len (local.get $b))
                             (i32.lt_u (array.len (local.get $a)) (array.len (local.get $b)))))
       (loop $seek
         (if (i32.eqz (local.get $i)) (then (return (global.get $true))))
         (local.set $i (i32.sub (local.get $i) (i32.const 1)))
         (if (i32.and (array.get $I32Array (local.get $a) (local.get $i))
                      (array.get $I32Array (local.get $b) (local.get $i)))
             (then (return (global.get $false))))
         (br $seek)))
     ;; Exact integer zero is always the tagged fixnum zero.
     (select (result (ref eq)) (global.get $true) (global.get $false)
             (ref.eq (call $bitwise-and/2 (local.get $x) (local.get $y)) (ref.i31 (i32.const 0))))))

(define payload-bits (integer-length most-positive-fixnum))

;; integer-result-fact : symbol? fact fact -> (or/c #f 'signed-fixnum natural?)
;;   Bound the normal result. AND cannot set bits absent from either input,
;;   even when the other input takes the exact-integer fallback.
(define (integer-result-fact op x y)
  (case op
    [(bitwise-and)
     (cond
       [(and (exact-nonnegative-integer? x) (exact-nonnegative-integer? y)) (min x y)]
       [(exact-nonnegative-integer? x) x]
       [(exact-nonnegative-integer? y) y]
       [else (and x y 'signed-fixnum)])]
    [(bitwise-ior bitwise-xor) (and x y 'signed-fixnum)]
    [(arithmetic-shift)
     (and (exact-nonnegative-integer? x) (exact-nonnegative-integer? y)
          (<= y (- payload-bits (integer-length x))) (arithmetic-shift x y))]
    [else #f]))

;; operand-fact : datum? hash? -> (or/c #f 'signed-fixnum exact-integer?)
;;   Keep literal shift counts distinct from unknown signed fixnums.
(define (operand-fact arg bounds)
  (match arg
    [`(local.get ,id) (hash-ref bounds id #f)]
    [_ (fixnum-literal arg)]))

;; operand-limit : datum? hash? -> (or/c #f exact-integer?)
;;   Return an exact literal or the upper bound of a nonnegative local.
(define (operand-limit arg bounds)
  (define fact (operand-fact arg bounds))
  (and (exact-integer? fact) fact))

;; tagged : datum? -> datum?
;;   Keep the zero tag bit on a proven fixnum.
(define (tagged arg)
  (match arg
    [`(ref.i31 ,bits) bits]
    [_ `(i31.get_s (ref.cast (ref i31) ,arg))]))

;; with-fixnum : datum? hash? datum? datum? -> datum?
;;   Guard only plain local reads. A non-fixnum must reach the original call
;;   with its argument order intact, including odd i31 immediates.
(define (with-fixnum arg bounds bits fallback)
  (cond
    [(operand-fact arg bounds) `(ref.i31 ,bits)]
    [else
     (match arg
       [`(local.get ,_)
        `(if (result (ref eq))
             (if (result i32) (ref.test (ref i31) ,arg)
                 (then (i32.eqz (i32.and ,(tagged arg) (i32.const ,fixnum-mask))))
                 (else (i32.const 0)))
             (then (ref.i31 ,bits))
             (else ,fallback))]
       [_ fallback])]))

;; specialize-bitwise : datum? hash? -> datum?
;;   Inline operations on tagged fixnums with at most one dynamic guard.
(define (specialize-bitwise call bounds)
  (match call
    [`(call $bitwise-not ,x)
     ;; Complement the payload while preserving the zero tag bit.
     (with-fixnum x bounds `(i32.xor ,(tagged x) (i32.const -2)) call)]
    [`(call ,(and op (or '$bitwise-and/2 '$bitwise-ior/2 '$bitwise-xor/2)) ,x ,y)
     (define inst (case op
                    [($bitwise-and/2) 'i32.and]
                    [($bitwise-ior/2) 'i32.or]
                    [($bitwise-xor/2) 'i32.xor]))
     (cond
       [(operand-fact x bounds)
        (with-fixnum y bounds `(,inst ,(tagged x) ,(tagged y)) call)]
       [(operand-fact y bounds)
        (with-fixnum x bounds `(,inst ,(tagged x) ,(tagged y)) call)]
       [else call])]
    [`(call $arithmetic-shift ,x ,y)
     (define n (operand-limit x bounds))
     (define k (operand-limit y bounds))
     (cond
       [(and k (negative? k))
        ;; Only literals have negative limits. Saturate before Wasm can
        ;; wrap the count modulo 32, then clear the bit shifted into the tag.
        (define count (min (add1 payload-bits) (- k)))
        (with-fixnum x bounds
                     `(i32.and (i32.shr_s ,(tagged x) (i32.const ,count)) (i32.const -2))
                     call)]
       ;; For a negative literal, integer-length counts bits above the sign
       ;; extension. For nonnegative locals it is monotone in the upper bound.
       [(and n k (<= k (- payload-bits (integer-length n))))
        (define count
          (if (fixnum-literal y)
              `(i32.const ,k)
              `(i32.shr_u ,(tagged y) (i32.const ,fixnum-shift))))
        `(ref.i31 (i32.shl ,(tagged x) ,count))]
       [else call])]
    [_ call]))
