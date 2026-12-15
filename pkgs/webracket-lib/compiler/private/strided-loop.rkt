#lang racket/base

(require racket/list racket/match
         (only-in "immediates.rkt" fixnum-mask fixnum-shift most-negative-fixnum most-positive-fixnum))

(provide strided-prefix)

;; strided-prefix : symbol? datum? datum? procedure? list? -> datum?
;;   Run a strict ascending recurrence in i32. On entry failure leave all
;;   boxed locals alone. On success resume the original loop at its exit
;;   test so the existing code still handles the result and continuation.
(define (strided-prefix counter limit stride fresh ops)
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
  (define-values (guards body) (lower-operations ops counter i fresh))
  ;; The final sum is at most (limit - 1) + stride. Even the sum of two
  ;; maximum fixnums fits i32, but the live exit value must fit i31.
  `(block $stride.slow
     ,@check-start ,@check-limit ,@check-step
     ,@(if (symbol? stride) `((br_if $stride.slow (i32.eqz ,step))) '())
     ,@(if (equal? stride 1) '()
           `((br_if $stride.slow
                    (i32.gt_u (i32.add ,end ,step) (i32.const ,(add1 most-positive-fixnum))))))
     ,@guards
     (local.set ,index ,start)
     (block $stride.resume
       (loop $stride.next
         (br_if $stride.resume (i32.ge_u ,i ,end))
         ,@body
         (local.set ,index (i32.add ,i ,step))
         (br $stride.next)))
     (local.set ,counter (ref.i31 (i32.shl ,i (i32.const ,fixnum-shift))))))

;; lower-operations : list? symbol? datum? procedure? -> (values list? list?)
;;   Decode invariant operands once. Each intermediate result gets a local,
;;   so reusing one cannot duplicate computation or grow the code exponentially.
(define (lower-operations ops counter i fresh)
  (define words (make-hasheq (list (cons counter i))))
  (define guards '())
  ;; word : (or/c symbol? integer?) -> datum?
  ;;   Validate an invariant signed operand before reading its payload.
  (define (word arg)
    (cond
      [(exact-integer? arg) `(i32.const ,arg)]
      [else
       (hash-ref! words arg
         (lambda ()
           (define raw (fresh 'i32))
           (define bits `(i31.get_s (ref.cast (ref i31) (local.get ,arg))))
           (set! guards
                 (cons `((br_if $stride.slow (i32.eqz (ref.test (ref i31) (local.get ,arg))))
                         (br_if $stride.slow (i32.and ,bits (i32.const ,fixnum-mask)))
                         (local.set ,raw (i32.shr_s ,bits (i32.const ,fixnum-shift))))
                       guards))
           `(local.get ,raw)))]))
  ;; emit : list? -> list?
  ;;   No fallible instruction may follow the final store.
  (define (emit instruction)
    (match-define (list slot op args) instruction)
    (define dst (and (not (eq? op 'bytes-set!)) (fresh 'i32)))
    (define result `(local.get ,dst))
    (when dst (hash-set! words slot result))
    (case op
      [(bytes-ref bytes-set!)
       (define b   `(local.get ,(car args)))
       (define bs  `(ref.cast (ref $Bytes) ,b))
       (define arr `(struct.get $Bytes $bs ,bs))
       (define idx (word (cadr args)))
       `((br_if $stride.resume (i32.eqz (ref.test (ref $Bytes) ,b)))
         (br_if $stride.resume (i32.ge_u ,idx (array.len ,arr)))
         ,@(cond
             [dst `((local.set ,dst (array.get_u $I8Array ,arr ,idx)))]
             [else
              (define v (word (caddr args)))
              `((br_if $stride.resume (struct.get $Bytes $immutable ,bs))
                (br_if $stride.resume (i32.gt_u ,v (i32.const 255)))
                (array.set $I8Array ,arr ,idx ,v))]))]
      [(bitwise-not) `((local.set ,dst (i32.xor ,(word (car args)) (i32.const -1))))]
      [(arithmetic-shift)
       (define x (word (car args)))
       (define y (cadr args))
       ;; Left shifts have a proven bound on both operands. Clamp constant
       ;; right shifts because Wasm reduces shift counts modulo 32.
       (if (and (exact-integer? y) (negative? y))
           `((local.set ,dst (i32.shr_s ,x (i32.const ,(min 31 (- y))))))
           `((local.set ,dst (i32.shl ,x ,(word y)))))]
      [else
       (define binary
         (case op
           [(bitwise-and) 'i32.and] [(bitwise-ior) 'i32.or] [(bitwise-xor) 'i32.xor]
           [(+) 'i32.add] [(-) 'i32.sub]))
       ;; A sum or difference fits i32 but can exceed the fixnum payload.
       `((local.set ,dst (,binary ,@(map word args)))
         ,@(if (memq op '(+ -))
               `((br_if $stride.resume
                        (i32.gt_u (i32.sub ,result (i32.const ,most-negative-fixnum))
                                  (i32.const ,(- most-positive-fixnum most-negative-fixnum)))))
               '()))]))
  (define body (append-map emit ops))
  (values (apply append (reverse guards)) body))
