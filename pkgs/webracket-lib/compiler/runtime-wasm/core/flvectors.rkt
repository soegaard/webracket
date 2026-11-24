#lang racket/base

(provide flvector-core-runtime-helpers
         flvector-core-runtime-helper-forms
         flvector-runtime-string-constants)

(require "../core-helper.rkt")

;; flvector-runtime-string-constants : (listof (list symbol? string?))
;;   Supply contracts, range diagnostics, and reader/constructor notation.
(define flvector-runtime-string-constants
  '((flvector? "flvector?")
    (flvector-index-out-of-range-empty ": index is out of range for empty flvector")
    (flvector-vector "\n  flvector: ")
    (flvector-open "#fl(")
    (flvector-constructor "(flvector")))

;; flvector-core-runtime-helpers : (listof core-runtime-helper?)
;;   Store mutable flvectors in unboxed f64 arrays, distinct from ordinary vectors.
(define flvector-core-runtime-helpers
  (function-forms->runtime-helpers
   'flvector-core-runtime-helpers
   '(
     ;; flvector/check/who : symbol? any/c -> flvector?
     ;;   Validate before casting a value to the flvector representation.
     (func $flvector/check/who
           (param $who (ref eq)) ; symbol?
           (param $v (ref eq))   ; any/c
           (result (ref $FlVector))
           (if (i32.eqz (ref.test (ref $FlVector) (local.get $v)))
               (then (call $raise-argument-error1 (local.get $who)
                           (global.get $string:flvector?) (local.get $v))
                     (unreachable)))
           (ref.cast (ref $FlVector) (local.get $v)))

     ;; flvector-element/f64/who : symbol? any/c -> f64
     ;;   Require a flonum, without coercing exact numbers.
     (func $flvector-element/f64/who
           (param $who (ref eq)) ; symbol?
           (param $v (ref eq))   ; any/c
           (result f64)
           (if (i32.eqz (ref.test (ref $Flonum) (local.get $v)))
               (then (call $raise-argument-error1 (local.get $who)
                           (global.get $string:flonum?) (local.get $v))
                     (unreachable)))
           (struct.get $Flonum $v (ref.cast (ref $Flonum) (local.get $v))))

     ;; flvector-index/who : symbol? flvector? any/c -> i32
     ;;   Validate an index and report the original value even when it exceeds i32.
     (func $flvector-index/who
           (param $who (ref eq))      ; symbol?
           (param $v (ref $FlVector)) ; flvector?
           (param $index (ref eq))    ; any/c
           (result i32)
           (local $i i32)
           (local $len i32)
           (local $out (ref $GrowableArray))
           (local.set $i (call $vector-index/i32 (local.get $who) (local.get $index)))
           (local.set $len (array.len (struct.get $FlVector $arr (local.get $v))))
           (if (i32.lt_u (local.get $i) (local.get $len))
               (then (return (local.get $i))))
           (local.set $out (call $make-growable-array (i32.const 10)))
           (call $growable-array-add! (local.get $out) (call $format/display (local.get $who)))
           (call $growable-array-add! (local.get $out)
                 (if (result (ref eq)) (i32.eqz (local.get $len))
                     (then (global.get $string:flvector-index-out-of-range-empty))
                     (else (global.get $string:vector-index-out-of-range))))
           (call $growable-array-add! (local.get $out) (global.get $string:vector-index))
           (call $growable-array-add! (local.get $out)
                 (call $format/error-value->string (local.get $index)))
           (if (local.get $len)
               (then
                (call $growable-array-add! (local.get $out) (global.get $string:vector-valid-range))
                (call $growable-array-add! (local.get $out)
                      (call $format/display
                            (ref.i31 (i32.shl (i32.sub (local.get $len) (i32.const 1)) (i32.const 1)))))
                (call $growable-array-add! (local.get $out) (global.get $string:vector-valid-range-close))))
           (call $growable-array-add! (local.get $out) (global.get $string:flvector-vector))
           (call $growable-array-add! (local.get $out) (call $format/error-value->string (local.get $v)))
           (call $raise
                 (call $exn:fail:contract/make
                       (call $growable-array-of-strings->string (local.get $out))
                       (call $current-continuation-marks (global.get $missing)))
                 (global.get $true))
           (unreachable))

     ;; make-flvector : exact-nonnegative-integer? [flonum?] -> flvector?
     ;;   Allocate a mutable array, filling omitted elements with 0.0.
     (func $make-flvector (type $Prim12)
           (param $size (ref eq)) ; exact-nonnegative-integer?
           (param $fill (ref eq)) ; optional flonum?, default 0.0
           (result (ref eq))
           (local $len i32)
           (local $value f64)
           (local.set $len (call $vector-length/i32/who (global.get $symbol:make-flvector)
                                (local.get $size) (global.get $string:exact-nonnegative-integer?)))
           (if (i32.eqz (ref.eq (local.get $fill) (global.get $missing)))
               (then (local.set $value (call $flvector-element/f64/who
                                            (global.get $symbol:make-flvector) (local.get $fill)))))
           (struct.new $FlVector (i32.const 0)
                       (array.new $F64Array (local.get $value) (local.get $len))))

     ;; flvector : flonum? ... -> flvector?
     ;;   Accept both direct argument arrays and the lists supplied by apply.
     (func $flvector (type $Prim>=0)
           (param $args (ref eq)) ; $Args or proper list of flonums
           (result (ref eq))
           (local $arr (ref $F64Array))
           (local $rest (ref eq))
           (local $v (ref eq))
           (local $args? i32)
           (local $len i32)
           (local $i i32)
           (local.set $args? (ref.test (ref $Args) (local.get $args)))
           (local.set $len
                      (if (result i32) (local.get $args?)
                          (then (array.len (ref.cast (ref $Args) (local.get $args))))
                          (else (call $length/i32 (local.get $args)))))
           (local.set $arr (array.new_default $F64Array (local.get $len)))
           (local.set $rest (local.get $args))
           (block $done
             (loop $loop
               (br_if $done (i32.ge_u (local.get $i) (local.get $len)))
               (local.set $v
                          (if (result (ref eq)) (local.get $args?)
                              (then (array.get $Args (ref.cast (ref $Args) (local.get $args)) (local.get $i)))
                              (else (call $car (local.get $rest)))))
               (if (i32.eqz (local.get $args?))
                   (then (local.set $rest (call $cdr (local.get $rest)))))
               (array.set $F64Array (local.get $arr) (local.get $i)
                          (call $flvector-element/f64/who (global.get $symbol:flvector) (local.get $v)))
               (local.set $i (i32.add (local.get $i) (i32.const 1)))
               (br $loop)))
           (struct.new $FlVector (i32.const 0) (local.get $arr)))

     ;; flvector-length : flvector? -> exact-nonnegative-integer?
     ;;   Return the length of a checked flvector.
     (func $flvector-length (type $Prim1)
           (param $v (ref eq)) ; flvector?
           (result (ref eq))
           (call $unsafe-flvector-length
                 (call $flvector/check/who (global.get $symbol:flvector-length) (local.get $v))))

     ;; flvector-ref : flvector? exact-nonnegative-integer? -> flonum?
     ;;   Validate the vector and bounds before boxing the selected element.
     (func $flvector-ref (type $Prim2)
           (param $v (ref eq))     ; flvector?
           (param $index (ref eq)) ; exact-nonnegative-integer?
           (result (ref eq))
           (local $vec (ref $FlVector))
           (local.set $vec (call $flvector/check/who (global.get $symbol:flvector-ref) (local.get $v)))
           (struct.new $Flonum (i32.const 0)
                       (array.get $F64Array (struct.get $FlVector $arr (local.get $vec))
                                  (call $flvector-index/who (global.get $symbol:flvector-ref)
                                        (local.get $vec) (local.get $index)))))

     ;; flvector-set! : flvector? exact-nonnegative-integer? flonum? -> void?
     ;;   Check the index before the replacement value, as in Racket.
     (func $flvector-set! (type $Prim3)
           (param $v (ref eq))     ; flvector?
           (param $index (ref eq)) ; exact-nonnegative-integer?
           (param $value (ref eq)) ; flonum?
           (result (ref eq))
           (local $vec (ref $FlVector))
           (local $i i32)
           (local.set $vec (call $flvector/check/who (global.get $symbol:flvector-set!) (local.get $v)))
           (local.set $i (call $flvector-index/who (global.get $symbol:flvector-set!)
                               (local.get $vec) (local.get $index)))
           (array.set $F64Array (struct.get $FlVector $arr (local.get $vec)) (local.get $i)
                      (call $flvector-element/f64/who (global.get $symbol:flvector-set!) (local.get $value)))
           (global.get $void))

     ;; unsafe-flvector-length : flvector? -> fixnum?
     ;;   Read the length with the unsafe primitive's caller-validated contract.
     (func $unsafe-flvector-length (type $Prim1)
           (param $v (ref eq)) ; flvector?
           (result (ref eq))
           (ref.i31 (i32.shl (array.len (struct.get $FlVector $arr
                                                   (ref.cast (ref $FlVector) (local.get $v))))
                             (i32.const 1))))

     ;; unsafe-flvector-ref : flvector? fixnum? -> flonum?
     ;;   Box the indexed element after the caller has checked types and bounds.
     (func $unsafe-flvector-ref (type $Prim2)
           (param $v (ref eq))     ; flvector?
           (param $index (ref eq)) ; valid fixnum index
           (result (ref eq))
           (struct.new $Flonum (i32.const 0)
                       (array.get $F64Array (struct.get $FlVector $arr (ref.cast (ref $FlVector) (local.get $v)))
                                  (call $fixnum->i32 (local.get $index)))))

     ;; unsafe-flvector-set! : flvector? fixnum? flonum? -> void?
     ;;   Store the unboxed value after the caller has checked types and bounds.
     (func $unsafe-flvector-set! (type $Prim3)
           (param $v (ref eq))     ; flvector?
           (param $index (ref eq)) ; valid fixnum index
           (param $value (ref eq)) ; flonum?
           (result (ref eq))
           (array.set $F64Array (struct.get $FlVector $arr (ref.cast (ref $FlVector) (local.get $v)))
                      (call $fixnum->i32 (local.get $index))
                      (struct.get $Flonum $v (ref.cast (ref $Flonum) (local.get $value))))
           (global.get $void))

     ;; flvector-equal? : flvector? flvector? -> boolean?
     ;;   Compare elements by eqv? semantics, including signed zero and all NaNs.
     (func $flvector-equal?
           (param $a (ref $FlVector)) ; flvector?
           (param $b (ref $FlVector)) ; flvector?
           (result (ref eq))
           (local $xs (ref $F64Array))
           (local $ys (ref $F64Array))
           (local $i i32)
           (local $x f64)
           (local $y f64)
           (local.set $xs (struct.get $FlVector $arr (local.get $a)))
           (local.set $ys (struct.get $FlVector $arr (local.get $b)))
           (if (i32.ne (array.len (local.get $xs)) (array.len (local.get $ys)))
               (then (return (global.get $false))))
           (block $done
             (loop $loop
               (br_if $done (i32.ge_u (local.get $i) (array.len (local.get $xs))))
               (local.set $x (array.get $F64Array (local.get $xs) (local.get $i)))
               (local.set $y (array.get $F64Array (local.get $ys) (local.get $i)))
               (if (i32.eqz (i32.or (i64.eq (i64.reinterpret_f64 (local.get $x))
                                            (i64.reinterpret_f64 (local.get $y)))
                                    (i32.and (f64.ne (local.get $x) (local.get $x))
                                             (f64.ne (local.get $y) (local.get $y)))))
                   (then (return (global.get $false))))
               (local.set $i (i32.add (local.get $i) (i32.const 1)))
               (br $loop)))
           (global.get $true))

     ;; flvector-hash/i32 : flvector? -> i32
     ;;   Hash current contents, normalizing NaNs without changing the identity hash.
     (func $flvector-hash/i32
           (param $v (ref $FlVector)) ; flvector?
           (result i32)
           (local $arr (ref $F64Array))
           (local $i i32)
           (local $hash i32)
           (local $x f64)
           (local $bits i64)
           (local.set $arr (struct.get $FlVector $arr (local.get $v)))
           (local.set $hash (array.len (local.get $arr)))
           (block $done
             (loop $loop
               (br_if $done (i32.ge_u (local.get $i) (array.len (local.get $arr))))
               (local.set $x (array.get $F64Array (local.get $arr) (local.get $i)))
               (local.set $bits (if (result i64) (f64.ne (local.get $x) (local.get $x))
                                   (then (i64.const 9221120237041090560))
                                   (else (i64.reinterpret_f64 (local.get $x)))))
               (local.set $hash (i32.xor (i32.mul (local.get $hash) (i32.const 33))
                                         (i32.wrap_i64 (i64.xor (local.get $bits)
                                                               (i64.shr_u (local.get $bits) (i64.const 32))))))
               (local.set $i (i32.add (local.get $i) (i32.const 1)))
               (br $loop)))
           (local.get $hash))

     ;; format/flvector : flvector? i32 -> string?
     ;;   Use reader notation for write/display and a constructor for expression printing.
     (func $format/flvector
           (param $v (ref $FlVector)) ; flvector?
           (param $expression? i32)   ; whether to print a constructor expression
           (result (ref $String))
           (local $arr (ref $F64Array))
           (local $out (ref $GrowableArray))
           (local $i i32)
           (local.set $arr (struct.get $FlVector $arr (local.get $v)))
           (local.set $out (call $make-growable-array (i32.const 8)))
           (call $growable-array-add! (local.get $out)
                 (if (result (ref eq)) (local.get $expression?)
                     (then (global.get $string:flvector-constructor))
                     (else (global.get $string:flvector-open))))
           (block $done
             (loop $loop
               (br_if $done (i32.ge_u (local.get $i) (array.len (local.get $arr))))
               (if (i32.or (local.get $expression?) (local.get $i))
                   (then (call $growable-array-add! (local.get $out) (global.get $string:space))))
               (call $growable-array-add! (local.get $out)
                     (call $format/display
                           (struct.new $Flonum (i32.const 0) (array.get $F64Array (local.get $arr) (local.get $i)))))
               (local.set $i (i32.add (local.get $i) (i32.const 1)))
               (br $loop)))
           (call $growable-array-add! (local.get $out) (global.get $string:close-paren))
           (call $growable-array-of-strings->string (local.get $out))))))

;; flvector-core-runtime-helper-forms : hasheq? -> (listof datum?)
;;   Render the same helper definitions for the monolithic runtime.
(define (flvector-core-runtime-helper-forms helper-index)
  (for/list ([helper (in-list flvector-core-runtime-helpers)])
    (core-runtime-helper-form helper-index (core-runtime-helper-name helper))))
