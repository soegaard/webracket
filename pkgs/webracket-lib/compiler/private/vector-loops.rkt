#lang racket/base

;; Analyze small scalar workers after direct calls have been resolved. All
;; emitted code has a checked entry and retains the original generic path.
(require racket/list racket/match "wasm-utils.rkt"
         (only-in "immediates.rkt" most-positive-fixnum fixnum-shift))
(provide specialize-vector-loops)

;; statements : list? -> list?
;;   Flatten only anonymous sequencing blocks, stopping at control flow.
(define (statements forms)
  (let flatten ([xs forms] [tail null])
    (match xs
      ['() tail]
      [(cons `(block (result (ref eq)) ,body ...) rest) (flatten body (flatten rest tail))]
      [(cons `(block ,(? pair? x) ,body ...) rest) (flatten (cons x body) (flatten rest tail))]
      [(cons x rest) (cons x (flatten rest tail))])))

;; skip-prefills : list? list? -> list?
;;   Discard only leading undefined stores to non-live local slots.
(define (skip-prefills forms live)
  (dropf forms (lambda (form)
                 (match form
                   [`(local.set ,x ,(== (Undefined))) (not (memq x live))]
                   [_ #f]))))

;; index-guard : symbol? symbol? -> list?
;;   Reject negative fixnums as well as non-fixnum immediates.
(define (index-guard src dst)
  `((br_if $range.slow (i32.eqz (ref.test (ref i31) (local.get ,src))))
    (local.set ,dst (i31.get_s (ref.cast (ref i31) (local.get ,src))))
    ;; Mask the sign bit and the immediate tag together.
    (br_if $range.slow (i32.and (local.get ,dst) (i32.const #x80000001)))
    (local.set ,dst (i32.shr_u (local.get ,dst) (i32.const ,fixnum-shift)))))

;; boxed-index : datum? -> datum?
;;   Restore a proven fixnum when returning to ordinary Wasm code.
(define (boxed-index value)
  `(ref.i31 (i32.shl ,value (i32.const ,fixnum-shift))))

;; array-guard : datum? symbol? boolean? -> list?
;;   Check representation and, for stores, mutability before extracting storage.
(define (array-guard src dst write?)
  (define v `(ref.cast (ref $Vector) ,src))
  `((br_if $range.slow (i32.eqz (ref.test (ref $Vector) ,src)))
    ,@(if write? `((br_if $range.slow (struct.get $Vector $immutable ,v))) null)
    (local.set ,dst (struct.get $Vector $arr ,v))))

;; reduction-step : list? list? symbol? symbol? symbol? -> (or/c #f datum?)
;;   Inline single-use definitions up to the parallel loop update. Reject
;;   effects, dead computations (which could raise) and overwritten inputs.
(define (reduction-step forms inputs k sum label)
  (let/ec reject
    (define pending (make-hasheq))
    (define seen (make-hasheq))
    ;; consume : symbol? -> datum?
    ;;   Each temporary must be defined before use and consumed exactly once.
    (define (consume x)
      (cond
        [(memq x inputs) x]
        [else
         (define value (hash-ref pending x (lambda () (reject #f))))
         (hash-remove! pending x)
         value]))
    (match forms
      [`(,steps ... (local.set ,(== k) (local.get ,next))
                    (local.set ,(== sum) (local.get ,result)) (br ,(== label)))
       (for ([step (in-list steps)])
         (match step
           [`(local.set ,dst ,rhs)
            (when (or (memq dst inputs) (hash-has-key? seen dst)) (reject #f))
            (hash-set! seen dst #t)
            (hash-set! pending dst
                       (match rhs
                         [`(local.get ,src) (consume src)]
                         [`(call $loop-fx-inc (local.get ,src)) `(inc ,(consume src))]
                         [`(call ,op (local.get ,a) (local.get ,b))
                          `(,op ,(consume a) ,(consume b))]
                         [_ (reject #f)]))]
           [_ (reject #f)]))
       (define update (consume next))
       (define value (consume result))
       (and (hash-empty? pending) (equal? update `(inc ,k)) value)]
      [_ #f])))

;; stream : datum? symbol? list? -> (or/c #f list?)
;;   Recognize a vector read at base + k * stride with invariant operands.
(define (stream expr k inputs)
  (match expr
    [`($loop-vector-ref ,v ,idx)
     #:when (memq v inputs)
     (match idx
       [(== k) (list v #f #f)]
       [`($+/2 ,base ,(== k)) #:when (memq base inputs) (list v base #f)]
       [`($+/2 ($*/2 ,(== k) ,stride) ,base)
        #:when (and (memq base inputs) (memq stride inputs)) (list v base stride)]
       [_ #f])]
    [_ #f]))

;; stream-entry : list? symbol? symbol? symbol? -> list?
;;   Nonnegative affine indices attain their maximum at n-1. Two 30-bit
;;   factors and an offset fit in i64. Check before narrowing to i32.
(define (stream-entry spec arr pos step)
  (match-define (list vec base stride) spec)
  `(,@(array-guard `(local.get ,vec) arr #f)
    ,@(if base (index-guard base pos) `((local.set ,pos (i32.const 0))))
    ,@(if stride (index-guard stride step) `((local.set ,step (i32.const 1))))
    (local.set $range.max
      (i64.add (i64.extend_i32_u (local.get ,pos))
               (i64.mul (i64.extend_i32_u (i32.sub (local.get $range.n) (i32.const 1)))
                        (i64.extend_i32_u (local.get ,step)))))
    (br_if $range.slow (i64.gt_u (local.get $range.max) (i64.const ,most-positive-fixnum)))
    (br_if $range.slow (i32.ge_u (i32.wrap_i64 (local.get $range.max)) (array.len (local.get ,arr))))))

;; reduction-body : list? list? symbol? symbol? symbol? datum? -> list?
;;   Resume at the first unconsumed element on a type miss. The raw k and
;;   accumulator locals start at Wasm's default zero on any entry guard miss.
(define (reduction-body left right n k sum loop)
  (define x '(local.get $range.x))
  (define y '(local.get $range.y))
  (define boxed '(struct.new $Flonum (i32.const 0) (local.get $range.acc)))
  `((local $range.k i32) (local $range.n i32) (local $range.acc f64) (local $range.max i64)
    (local $range.a (ref $Array)) (local $range.b (ref $Array))
    (local $range.i i32) (local $range.j i32) (local $range.di i32) (local $range.dj i32)
    (local $range.x (ref eq)) (local $range.y (ref eq))
    (block $range.slow
      ,@(index-guard n '$range.n)
      (br_if $range.slow (i32.eqz (local.get $range.n)))
      ,@(stream-entry left '$range.a '$range.i '$range.di)
      ,@(stream-entry right '$range.b '$range.j '$range.dj)
      (loop $range.reduce
        (local.set $range.x (array.get $Array (local.get $range.a) (local.get $range.i)))
        (local.set $range.y (array.get $Array (local.get $range.b) (local.get $range.j)))
        (br_if $range.slow (i32.eqz ,(flonum-pair-test x y)))
        (local.set $range.acc
          (f64.add (local.get $range.acc) (f64.mul ,(flonum-payload x) ,(flonum-payload y))))
        (local.set $range.i (i32.add (local.get $range.i) (local.get $range.di)))
        (local.set $range.j (i32.add (local.get $range.j) (local.get $range.dj)))
        (local.set $range.k (i32.add (local.get $range.k) (i32.const 1)))
        (br_if $range.reduce (i32.lt_u (local.get $range.k) (local.get $range.n))))
      (return ,boxed))
    (local.set ,k ,(boxed-index '(local.get $range.k)))
    (local.set ,sum ,boxed)
    ,loop))

;; reduction : list? list? -> (or/c #f list?)
;;   Match a zero-based tail reduction with an optional invariant product.
(define (reduction body params)
  (match body
    [`(,prefix ... (local.set ,k ,(== (Imm 0)))
                   (local.set ,sum (struct.new $Flonum (i32.const 0) (f64.const 0.0)))
                   ,(and loop `(loop ,label (result (ref eq)) ,forms ...)))
     (define inputs
       (match prefix
         ['() params]
         [`((local.set ,row (call $*/2 (local.get ,i) (local.get ,width))))
          #:when (and (memq i params) (memq width params) (not (memq row params)))
          (cons row params)]
         [_ #f]))
     (and inputs (not (eq? k sum)) (not (memq k inputs)) (not (memq sum inputs))
          (let ([live (list* k sum inputs)])
            (match (skip-prefills (statements forms) live)
              [`((local.set ,test (call $loop-fx-eq (local.get ,(== k)) (local.get ,n)))
                 (if (result (ref eq)) (ref.eq (local.get ,test) (global.get $false))
                     (then ,steps ...) (else (return (local.get ,(== sum))))))
               #:when (and (memq n inputs) (not (memq test live)))
               (match (reduction-step (statements steps) live k sum label)
                 [`($+/2 ,(== sum) ($*/2 ,x ,y))
                  (define a (stream x k inputs))
                  (define b (stream y k inputs))
                  (and a b
                       (let-values ([(locals code)
                                     (splitf-at (reduction-body a b n k sum loop)
                                                (lambda (x) (eq? (car x) 'local)))])
                         (append locals prefix code)))]
                 [_ #f])]
              [_ #f])))]
    [_ #f]))

;; small-worker? : datum? -> boolean?
;;   Cap inspection per worker, even for nested or very wide blocks.
(define (small-worker? f)
  (define remaining 1024)
  (let walk ([w f])
    (or (not (pair? w))
        (and (positive? remaining)
             (begin (set! remaining (sub1 remaining))
                    (walk (car w)))
             (walk (cdr w))))))

;; specialize-vector-loops : list? -> list?
;;   Restrict the pass to small workers with boxed Racket arguments.
(define (specialize-vector-loops fs)
  (for/list ([f (in-list fs)])
    (or (and (small-worker? f)
             (match f
               [`(func ,name (param ,params (ref eq)) ... (result (ref eq))
                       (local ,locals (ref eq)) ... ,forms ...)
                (define fast (reduction (skip-prefills (statements forms) params) params))
                (and fast
                     `(func ,name ,@(for/list ([p params]) `(param ,p (ref eq))) (result (ref eq))
                            ,@(for/list ([x locals]) `(local ,x (ref eq))) ,@fast))]
               [_ #f]))
        f)))
