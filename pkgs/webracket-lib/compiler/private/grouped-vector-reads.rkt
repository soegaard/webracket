#lang racket/base

(require racket/list racket/match
         (only-in "immediates.rkt" fixnum-shift most-positive-fixnum [fixnum? target-fixnum?]))
(provide group-vector-reads group-offset-reads)

;; captured-read : datum? -> (or/c #f list?)
;;   Recognize a single already-checked helper call on a closure slot.
(define (captured-read stmt)
  (match stmt
    [`(block (local.set ,dst (call $loop-vector-ref
                                   (array.get $Free (local.get $free) (i32.const ,slot))
                                   (local.get ,index))))
     #:when (and (symbol? dst) (symbol? index) (exact-nonnegative-integer? slot))
     (list dst slot index)]
    [_ #f]))

;; group-vector-reads : list? -> list?
;;   Share index decoding for at most one triple at worker entry. Leave
;;   short-circuit reads and all writes at their original evaluation points.
(define (group-vector-reads f)
  (match (last f)
    [`(block (result (ref eq)) ,x ,y ,z ,rest ...)
     (define original (list x y z))
     (define reads (map captured-read original))
     (cond
       [(and (andmap values reads)
             (andmap (lambda (r) (eq? (caddr r) (caddar reads))) (cdr reads))
             (not (check-duplicates (list* '$free (caddar reads) (map car reads)))))
        (emit-group f (caddar reads) (map car reads) (map cadr reads) original rest)]
       [else f])]
    [_ f]))

;; emit-group : list? symbol? list? list? list? list? -> list?
;;   Guard every speculative slot and vector access before committing the
;;   results. The fallback retains the call that reports the first error.
(define (emit-group f index targets slots original rest)
  (define taken (make-hasheq))
  (let collect ([x f])
    (cond
      [(pair? x) (for-each collect x)]
      [(symbol? x) (hash-set! taken x #t)]))
  ;; fresh : symbol? -> symbol?
  ;;   Use deterministic Wasm names even if a previous pass used this stem.
  (define (fresh stem)
    (for/first ([i (in-naturals)]
                #:do [(define name (string->symbol (format "$group-~a.~a" stem i)))]
                #:unless (hash-has-key? taken name))
      (hash-set! taken name #t)
      name))
  (define idx (fresh 'index))
  (define arrays (for/list ([_ (in-list slots)]) (fresh 'array)))
  (define slow (fresh 'slow))
  (define done (fresh 'done))
  (define group
    `(block ,done
       (block ,slow
         (br_if ,slow (i32.eqz (ref.test (ref i31) (local.get ,index))))
         (local.set ,idx (i31.get_s (ref.cast (ref i31) (local.get ,index))))
         (br_if ,slow (i32.and (local.get ,idx) (i32.const 1)))
         (local.set ,idx (i32.shr_s (local.get ,idx) (i32.const ,fixnum-shift)))
         (br_if ,slow (i32.le_u (array.len (local.get $free)) (i32.const ,(apply max slots))))
         ,@(append*
            (for/list ([a (in-list arrays)] [slot (in-list slots)])
              (define v `(array.get $Free (local.get $free) (i32.const ,slot)))
              `((br_if ,slow (i32.eqz (ref.test (ref $Vector) ,v)))
                (local.set ,a (struct.get $Vector $arr (ref.cast (ref $Vector) ,v)))
                (br_if ,slow (i32.ge_u (local.get ,idx) (array.len (local.get ,a)))))))
         ,@(for/list ([a (in-list arrays)] [target (in-list targets)])
             `(local.set ,target (array.get $Array (local.get ,a) (local.get ,idx))))
         (br ,done))
       ,@original))
  (define-values (header body)
    (splitf-at (cddr f) (lambda (x) (memq (car x) '(param type local result export)))))
  `(func ,(cadr f) ,@header
     (local ,idx i32) ,@(for/list ([a (in-list arrays)]) `(local ,a (ref $Array)))
     ,@(drop-right body 1)
     (block (result (ref eq)) ,group ,@rest)))

;; Each record consumes one or two consecutive ANF assignments. Keep their
;; original instructions for the checked path and the suffix by reference.
(struct offset-read (vec base delta temp target originals rest))

;; displacement : datum? -> (or/c #f pair?)
;;   Recognize only exact fixnum arithmetic with a literal displacement.
(define (displacement rhs)
  (match rhs
    [`(call ,(and op (or '$loop-fx-inc '$loop-fx-dec)) (local.get ,x))
     (cons x (if (eq? op '$loop-fx-inc) 1 -1))]
    [`(call ,(and op (or '$loop-fx-add '$loop-fx-sub))
            (local.get ,x) (ref.i31 (i32.const ,(? exact-integer? tag))))
     (define k (arithmetic-shift tag (- fixnum-shift)))
     (and (even? tag) (target-fixnum? k) (cons x (if (eq? op '$loop-fx-add) k (- k))))]
    [`(call $loop-fx-add ,(and c `(ref.i31 (i32.const ,_))) (local.get ,x))
     (displacement `(call $loop-fx-add (local.get ,x) ,c))]
    [_ #f]))

;; next-offset-read : datum? -> (or/c #f offset-read?)
;;   Match a fixed-size prefix without flattening the remaining block tree.
(define (next-offset-read w)
  (match w
    [`(block (block ,(and read `(local.set ,dst (call $loop-vector-ref (local.get ,v) (local.get ,x)))))
             ,rest)
     (offset-read v x 0 #f dst (list read) rest)]
    [`(block (block ,(and step `(local.set ,temp ,rhs)))
             (block (block ,(and read `(local.set ,dst (call $loop-vector-ref (local.get ,v) (local.get ,temp)))))
                    ,rest))
     (define delta (displacement rhs))
     (and delta (offset-read v (car delta) (cdr delta) temp dst (list step read) rest))]
    [_ #f]))

(define offset-index '(local.get $of.i))
(define offset-array '(local.get $of.a))

;; displaced-index : exact-integer? -> datum?
;;   The sum or difference of two signed 30-bit fixnums always fits i32.
(define (displaced-index k)
  (if (zero? k) offset-index `(i32.add ,offset-index (i32.const ,k))))

;; direct-read : offset-read? -> list?
;;   Materialize the tagged offset temporary too, since it can have later uses.
(define (direct-read r)
  (define p (displaced-index (offset-read-delta r)))
  (define temp (offset-read-temp r))
  `(,@(if temp `((local.set ,temp (ref.i31 (i32.shl ,p (i32.const ,fixnum-shift))))) null)
    (local.set ,(offset-read-target r) (array.get $Array ,offset-array ,p))))

;; group-offset-reads : datum? -> (or/c #f datum?)
;;   Check the entire index interval before performing any reads. Never
;;   speculate past an effect or a reassignment of the base or source.
(define (group-offset-reads w)
  (define first (next-offset-read w))
  (and first
       (let ()
         (define v (offset-read-vec first))
         (define x (offset-read-base first))
         (define-values (reads tail)
           (let collect ([r first] [suffix w] [acc null] [left 8])
             (cond
               [(and r (eq? v (offset-read-vec r)) (eq? x (offset-read-base r))
                     (not (eq? v (offset-read-temp r))) (not (eq? x (offset-read-temp r)))
                     (not (eq? v (offset-read-target r))) (not (eq? x (offset-read-target r))))
                (define rest (offset-read-rest r))
                (collect (and (> left 1) (next-offset-read rest)) rest (cons r acc) (sub1 left))]
               [else (values (reverse acc) suffix)])))
         (and (pair? reads) (pair? (cdr reads))
              (emit-offset-group reads tail v x)))))

;; stable-index? : datum? symbol? -> boolean?
;;   Check a bounded intervening computation for assignments to the base.
;;   A callback can mutate either vector, but cannot rebind a Wasm local.
(define (stable-index? stmt base)
  (let/ec reject
    (define remaining 64)
    ;; scan : datum? -> void?
    ;;   Stop on control transfers, nested loops or an inconclusive scan.
    (define (scan item)
      (when (pair? item)
        (set! remaining (sub1 remaining))
        (when (negative? remaining) (reject #f))
        (case (car item)
          [(loop try try_table br br_if br_table br_on_cast br_on_cast_fail
                 br_on_null br_on_non_null) (reject #f)]
          [(local.set local.tee) (when (eq? (cadr item) base) (reject #f))])
        (for-each scan (cdr item))))
    (scan stmt)
    #t))

;; guard-offset-store : datum? symbol? -> (or/c #f datum?)
;;   Leave the callback and its effects in place. Validate the current
;;   destination only at the store, even when it aliases the source.
(define (guard-offset-store tail base)
  (let walk ([w tail] [steps 4])
    (match w
      [`(drop (call $loop-vector-set! (local.get ,dst) (local.get ,(== base)) (local.get ,value)))
       (define v `(local.get ,dst))
       (define cast `(ref.cast (ref $Vector) ,v))
       `(block $of.written
          (block $of.check
            (br_if $of.check (i32.lt_s ,offset-index (i32.const 0)))
            (br_if $of.check (i32.eqz (ref.test (ref $Vector) ,v)))
            (br_if $of.check (struct.get $Vector $immutable ,cast))
            (local.set $of.a (struct.get $Vector $arr ,cast))
            (br_if $of.check (i32.ge_u ,offset-index (array.len ,offset-array)))
            (array.set $Array ,offset-array ,offset-index (local.get ,value))
            (br $of.written))
          ,w)]
      [`(block ,effect ,remaining)
       #:when (and (positive? steps) (stable-index? effect base))
       (define next (walk remaining (sub1 steps)))
       (and next `(block ,effect ,next))]
      [_ #f])))

;; emit-offset-group : list? datum? symbol? symbol? -> (or/c #f datum?)
;;   A failed guard takes the original instructions in order. Retain the
;;   suffix's block depth so even relative branches have the same targets.
(define (emit-offset-group reads tail v x)
  (define offsets (map offset-read-delta reads))
  (define lo (apply min offsets))
  (define hi (apply max offsets))
  (and (< lo hi)
       (let ()
         (define src `(local.get ,v))
         (define base `(local.get ,x))
         (define checked (append-map offset-read-originals reads))
         (define guarded-tail (guard-offset-store tail x))
         (define group
           `(block $of.done
              (block $of.slow
                (br_if $of.slow (i32.eqz (ref.test (ref i31) ,base)))
                (local.set $of.i (i31.get_s (ref.cast (ref i31) ,base)))
                (br_if $of.slow (i32.and ,offset-index (i32.const 1)))
                (local.set $of.i (i32.shr_s ,offset-index (i32.const ,fixnum-shift)))
                (br_if $of.slow (i32.lt_s ,(displaced-index lo) (i32.const 0)))
                (br_if $of.slow (i32.gt_u ,(displaced-index hi) (i32.const ,most-positive-fixnum)))
                (br_if $of.slow (i32.eqz (ref.test (ref $Vector) ,src)))
                (local.set $of.a (struct.get $Vector $arr (ref.cast (ref $Vector) ,src)))
                (br_if $of.slow (i32.ge_u ,(displaced-index hi) (array.len ,offset-array)))
                ,@(append-map direct-read reads)
                (br $of.done))
              ,@checked
              ;; A slow read may still succeed. Invalidate the speculative
              ;; index so the later store uses its original checked helper.
              ,@(if guarded-tail '((local.set $of.i (i32.const -1))) null)))
         (for/fold ([body `(block ,group ,(or guarded-tail tail))]) ([_ (in-list (cdr checked))])
           `(block ,body)))))
