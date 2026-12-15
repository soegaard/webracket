#lang racket/base

(require racket/match
         (only-in "bitwise.rkt" operand-limit tagged-fixnum)
         (only-in "immediates.rkt" fixnum-mask fixnum-shift)
         (only-in "wasm-utils.rkt" imm))

(provide specialize-byte-access byte-access-helpers)

;; A signed i31 read extends the sign into bit 31. Test it together with
;; the low tag bit before shifting an index to the right.
(define sign-or-tag (bitwise-ior (- (expt 2 31)) fixnum-mask))

;; byte-access : datum? datum? datum? (or/c datum? #f) hash? -> datum?
;;   Validate before casting or accessing the array. On any failure let the
;;   original primitive choose the error, including for multiple bad inputs.
(define (byte-access call b i v bounds)
  (define i-max (operand-limit i bounds))
  (define v-max (and v (operand-limit v bounds)))
  (define bs    `(ref.cast (ref $Bytes) ,b))
  (define arr   `(struct.get $Bytes $bs ,bs))
  (define idx   `(i32.shr_u ,(tagged-fixnum i) (i32.const ,fixnum-shift)))
  `(block $byte-ok (result (ref eq))
     (block $byte-slow
       (br_if $byte-slow (i32.eqz (ref.test (ref $Bytes) ,b)))
       ,@(if (and i-max (>= i-max 0)) '()
             `((br_if $byte-slow (i32.eqz (ref.test (ref i31) ,i)))
               (br_if $byte-slow (i32.and ,(tagged-fixnum i) (i32.const ,sign-or-tag)))))
       (br_if $byte-slow (i32.ge_u ,idx (array.len ,arr)))
       ,@(cond
           [v
            `((br_if $byte-slow (struct.get $Bytes $immutable ,bs))
              ,@(if (and v-max (<= 0 v-max 255)) '()
                    `((br_if $byte-slow (i32.eqz (ref.test (ref i31) ,v)))
                      (br_if $byte-slow (i32.and ,(tagged-fixnum v) (i32.const ,fixnum-mask)))
                      (br_if $byte-slow (i32.gt_u ,(tagged-fixnum v) (i32.const ,(imm 255))))))
              (array.set $I8Array ,arr ,idx (i32.shr_u ,(tagged-fixnum v) (i32.const ,fixnum-shift)))
              (br $byte-ok (global.get $void)))]
           [else
            `((br $byte-ok (ref.i31 (i32.shl (array.get_u $I8Array ,arr ,idx)
                                             (i32.const ,fixnum-shift)))))]))
     ,call))

;; Limit repeated guards in large modules. Count IR nodes by identity
;; because lowering can visit the same application more than once.
(define inline-site-limit 3)

;; specialize-byte-access : datum? hash? hash? any/c -> datum?
;;   Inline the first few eligible sites and share subsequent checked paths.
(define (specialize-byte-access call bounds used site)
  ;; lower : datum? datum? (or/c datum? #f) -> datum?
  ;;   Share code without carrying site-specific range facts into the helper.
  (define (lower b i v)
    (define sites (hash-ref! used 'byte-sites make-hasheq))
    (cond
      [(or (< (hash-count sites) inline-site-limit) (hash-has-key? sites site))
       (hash-set! sites site #t)
       (byte-access call b i v bounds)]
      [else
       (define helper (if v '$byte-write '$byte-read))
       (hash-set! used helper #t)
       `(call ,helper ,@(cddr call))]))

  ;; eligible? : datum? (or/c #f exact-nonnegative-integer?) -> boolean?
  ;;   Reject nonlocal expressions and literals known to require the runtime.
  (define (eligible? arg maximum)
    (match arg
      [`(local.get ,_) #t]
      [_ (define n (operand-limit arg bounds))
         (and n (>= n 0) (or (not maximum) (<= n maximum)))]))
  (match call
    [`(call $bytes-ref ,(and b `(local.get ,_)) ,i)
     #:when (eligible? i #f)
     (lower b i #f)]
    [`(call $bytes-set! ,(and b `(local.get ,_)) ,i ,v)
     #:when (and (eligible? i #f) (eligible? v 255))
     (lower b i v)]
    [_ call]))

;; byte-access-helpers : hash? -> (listof datum?)
;;   Emit at most one checked reader and writer per module, in stable order.
(define (byte-access-helpers used)
  (for/list ([name '($byte-read $byte-write)] #:when (hash-ref used name #f))
    (define write? (eq? name '$byte-write))
    (define args   (if write? '($b $i $v) '($b $i)))
    (define call   `(call ,(if write? '$bytes-set! '$bytes-ref)
                         ,@(for/list ([a args]) `(local.get ,a))))
    `(func ,name ,@(for/list ([a args]) `(param ,a (ref eq)))
           (result (ref eq))
           ,(byte-access call '(local.get $b) '(local.get $i)
                         (and write? '(local.get $v)) (hasheq)))))
