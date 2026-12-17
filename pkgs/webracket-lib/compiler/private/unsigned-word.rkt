#lang racket/base

(require (only-in "immediates.rkt" fixnum-mask fixnum-shift most-positive-fixnum))
(provide unsigned-word-helpers invalid-unsigned-fixnum-bits)

;; invalid-unsigned-fixnum-bits : datum? -> datum?
;;   Given a sign-extended i31, test its tag and sign in one instruction.
;;   A zero result means it can be shifted right to obtain an unsigned word.
(define (invalid-unsigned-fixnum-bits tagged)
  `(i32.and ,tagged (i32.const ,(bitwise-ior (- (expt 2 31)) fixnum-mask))))

;; unsigned-word-helpers : -> (listof datum?)
;;   A null reference denotes a valid unsigned word, leaving all 64 bits
;;   available. Otherwise retain the original value for the checked path.
;;   Emit these private helpers only in modules with a selected worker.
(define (unsigned-word-helpers)
  `((func $u64.unpack (param $v (ref eq)) (result (ref null eq) i64)
      (local $a (ref $I32Array)) (local $n/tag i32) (local $w i64)
      (block $fail
        (if (ref.test (ref i31) (local.get $v))
            (then
             (local.set $n/tag (i31.get_s (ref.cast (ref i31) (local.get $v))))
             (br_if $fail ,(invalid-unsigned-fixnum-bits '(local.get $n/tag)))
             (return (ref.null eq)
                     (i64.extend_i32_u (i32.shr_u (local.get $n/tag) (i32.const ,fixnum-shift))))))
        (br_if $fail (i32.eqz (ref.test (ref $Bignum) (local.get $v))))
        (br_if $fail (i32.ne (struct.get $Bignum $sign (ref.cast (ref $Bignum) (local.get $v)))
                             (i32.const 1)))
        (local.set $a (struct.get $Bignum $limbs (ref.cast (ref $Bignum) (local.get $v))))
        ;; Unsigned length - 1 admits precisely one or two little-endian limbs.
        (br_if $fail (i32.gt_u (i32.sub (array.len (local.get $a)) (i32.const 1)) (i32.const 1)))
        (local.set $w (i64.extend_i32_u (array.get $I32Array (local.get $a) (i32.const 0))))
        (if (i32.eq (array.len (local.get $a)) (i32.const 2))
            (then
             (local.set $w
               (i64.or (local.get $w)
                       (i64.shl (i64.extend_i32_u (array.get $I32Array (local.get $a) (i32.const 1)))
                                (i64.const 32))))))
        (return (ref.null eq) (local.get $w)))
      (local.get $v) (i64.const 0))

    ;; Materialize in canonical form. A signed conversion would interpret
    ;; the upper half of the two-limb range as negative.
    (func $u64.box (param $v (ref null eq)) (param $w i64) (result (ref eq))
      (if (i32.eqz (ref.is_null (local.get $v)))
          (then (return (ref.as_non_null (local.get $v)))))
      (if (i64.le_u (local.get $w) (i64.const ,most-positive-fixnum))
          (then (return (ref.i31 (i32.shl (i32.wrap_i64 (local.get $w)) (i32.const ,fixnum-shift))))))
      (struct.new $Bignum (i32.const 0) (i32.const 1)
        (if (result (ref $I32Array)) (i64.le_u (local.get $w) (i64.const #xffffffff))
            (then (array.new_fixed $I32Array 1 (i32.wrap_i64 (local.get $w))))
            (else (array.new_fixed $I32Array 2 (i32.wrap_i64 (local.get $w))
                                   (i32.wrap_i64 (i64.shr_u (local.get $w) (i64.const 32))))))))))
