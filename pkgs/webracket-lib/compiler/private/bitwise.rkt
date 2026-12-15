#lang racket/base

(require racket/match
         (only-in "bounded-induction.rkt" fixnum-literal)
         (only-in "immediates.rkt" fixnum-shift most-positive-fixnum))

(provide specialize-bitwise)

(define payload-bits (integer-length most-positive-fixnum))

;; operand-limit : datum? hash? -> (or/c #f exact-integer?)
;;   Return an exact literal or the upper bound of a nonnegative local.
(define (operand-limit arg bounds)
  (match arg
    [`(local.get ,id) (hash-ref bounds id #f)]
    [_ (fixnum-literal arg)]))

;; tagged : datum? -> datum?
;;   Keep the zero tag bit on a proven fixnum.
(define (tagged arg)
  (match arg
    [`(ref.i31 ,bits) bits]
    [_ `(i31.get_s (ref.cast (ref i31) ,arg))]))

;; specialize-bitwise : datum? hash? -> datum?
;;   Lower shifts only when the count and the shifted value fit the payload.
(define (specialize-bitwise call bounds)
  (match call
    [`(call $arithmetic-shift ,x ,y)
     (define n (operand-limit x bounds))
     (define k (operand-limit y bounds))
     ;; For a negative literal, integer-length counts bits above the sign
     ;; extension. For a nonnegative range it is monotone in the upper bound.
     (cond
       [(and n k (<= 0 k (- payload-bits (integer-length n))))
        (define count
          (if (fixnum-literal y)
              `(i32.const ,k)
              `(i32.shr_u ,(tagged y) (i32.const ,fixnum-shift))))
        `(ref.i31 (i32.shl ,(tagged x) ,count))]
       [else call])]
    [_ call]))
