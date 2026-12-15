#lang racket/base

(require racket/match
         (only-in "immediates.rkt" fixnum-mask fixnum-shift most-positive-fixnum))

(provide strided-prefix)

;; strided-prefix : symbol? datum? datum? procedure? -> datum?
;;   Run a strict ascending recurrence in i32. On entry failure leave all
;;   boxed locals alone. On success resume the original loop at its exit
;;   test so the existing code still handles the result and continuation.
(define (strided-prefix counter limit stride fresh)
  ;; operand : (or/c natural? symbol?) -> (values list? datum?)
  ;;   Only decode validated, nonnegative fixnums. Literal bounds and
  ;;   strides have already been checked by the caller.
  (define (operand x)
    (cond
      [(exact-integer? x) (values '() `(i32.const ,x))]
      [else
       (define bits `(i31.get_s (ref.cast (ref i31) (local.get ,x))))
       (define sign-or-tag (bitwise-ior (- (expt 2 31)) fixnum-mask))
       (values `((br_if $stride.slow (i32.eqz (ref.test (ref i31) (local.get ,x))))
                 (br_if $stride.slow (i32.and ,bits (i32.const ,sign-or-tag))))
               `(i32.shr_u ,bits (i32.const ,fixnum-shift)))]))
  (define-values (check-start start) (operand counter))
  (define-values (check-limit end)   (operand limit))
  (define-values (check-step step)   (operand stride))
  (define index (fresh 'i32))
  (define i     `(local.get ,index))
  ;; The final sum is at most (limit - 1) + stride. Even the sum of two
  ;; maximum fixnums fits i32, but the live exit value must fit i31.
  `(block $stride.slow
     ,@check-start ,@check-limit ,@check-step
     ,@(if (symbol? stride) `((br_if $stride.slow (i32.eqz ,step))) '())
     ,@(if (equal? stride 1) '()
           `((br_if $stride.slow
                    (i32.gt_u (i32.add ,end ,step) (i32.const ,(add1 most-positive-fixnum))))))
     (local.set ,index ,start)
     (block $stride.resume
       (loop $stride.next
         (br_if $stride.resume (i32.ge_u ,i ,end))
         (local.set ,index (i32.add ,i ,step))
         (br $stride.next)))
     (local.set ,counter (ref.i31 (i32.shl ,i (i32.const ,fixnum-shift))))))
