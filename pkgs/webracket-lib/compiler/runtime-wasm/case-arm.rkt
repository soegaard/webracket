#lang racket/base

(provide case-arm-locals select-exact-case-arm)

;; Scratch locals for an inline lookup in a scalar dispatch helper.
(define case-arm-locals
  '((local $case (ref $CaseClosure))
    (local $arm-index i32)
    (local $marker i32)))

;; select-exact-case-arm : datum? -> datum?
;;   Replace $clos with the first matching exact arm, retaining the original
;;   procedure for the generic fallback. A rest arm needs argument repacking.
;;   The caller still checks the selected code's scalar type before invoking it.
(define (select-exact-case-arm argc)
  `(if (ref.test (ref $CaseClosure) (local.get $clos))
       (then
        (local.set $case (ref.cast (ref $CaseClosure) (local.get $clos)))
        (local.set $arm-index (i32.const 0))
        (block $done
          (loop $scan
            (br_if $done (i32.ge_u (local.get $arm-index)
                                   (array.len (struct.get $CaseClosure $arms (local.get $case)))))
            (local.set $marker
                       (array.get $I32Array (struct.get $CaseClosure $arities (local.get $case))
                                  (local.get $arm-index)))
            ;; A negative marker m accepts argc >= -m-1. Never skip a match.
            (br_if $done (i32.and (i32.lt_s (local.get $marker) (i32.const 0))
                                  (i32.ge_u ,argc (i32.xor (local.get $marker) (i32.const -1)))))
            (if (i32.eq (local.get $marker) ,argc)
                (then
                 (local.set $clos
                            (ref.cast (ref $Closure)
                              (array.get $Array (struct.get $CaseClosure $arms (local.get $case))
                                         (local.get $arm-index))))
                 (br $done)))
            (local.set $arm-index (i32.add (local.get $arm-index) (i32.const 1)))
            (br $scan))))))
