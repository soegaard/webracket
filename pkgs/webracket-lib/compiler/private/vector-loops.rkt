#lang racket/base

;; Analyze small scalar workers after direct calls have been resolved. All
;; emitted code has a checked entry and retains the original generic path.
(require racket/list racket/match "wasm-utils.rkt" "flonum-results.rkt"
         (only-in "scalar-calls.rkt" projection-index)
         (only-in "immediates.rkt" most-positive-fixnum fixnum-shift))
(provide specialize-vector-loops specialize-resumable-ranges)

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

;; index-guard : symbol? symbol? [symbol?] -> list?
;;   Reject negative fixnums as well as non-fixnum immediates.
(define (index-guard src dst [slow '$range.slow])
  `((br_if ,slow (i32.eqz (ref.test (ref i31) (local.get ,src))))
    (local.set ,dst (i31.get_s (ref.cast (ref i31) (local.get ,src))))
    ;; Mask the sign bit and the immediate tag together.
    (br_if ,slow (i32.and (local.get ,dst) (i32.const #x80000001)))
    (local.set ,dst (i32.shr_u (local.get ,dst) (i32.const ,fixnum-shift)))))

;; boxed-index : datum? -> datum?
;;   Restore a proven fixnum when returning to ordinary Wasm code.
(define (boxed-index value)
  `(ref.i31 (i32.shl ,value (i32.const ,fixnum-shift))))

;; array-guard : datum? symbol? boolean? [symbol?] -> list?
;;   Check representation and, for stores, mutability before extracting storage.
(define (array-guard src dst write? [slow '$range.slow])
  (define v `(ref.cast (ref $Vector) ,src))
  `((br_if ,slow (i32.eqz (ref.test (ref $Vector) ,src)))
    ,@(if write? `((br_if ,slow (struct.get $Vector $immutable ,v))) null)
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
                          ;; Both entries have generic addition semantics.
                          ;; Normalize only the reduction summary, preserving the fallback.
                          (define operation (if (eq? op '$loop-fx-add) '$+/2 op))
                          `(,operation ,(consume a) ,(consume b))]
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

;; small-worker? : datum? [natural?] -> boolean?
;;   Cap inspection per worker, even for nested or very wide blocks.
(define (small-worker? f [remaining 1024])
  (let walk ([w f])
    (or (not (pair? w))
        (and (positive? remaining)
             (begin (set! remaining (sub1 remaining))
                    (walk (car w)))
             (walk (cdr w))))))

;; swap-worker? : datum? -> boolean?
;;   Prove the whole callee, including argument order and absence of callbacks.
(define (swap-worker? f)
  (match f
    [`(func ,_ (param ,v (ref eq)) (param ,i (ref eq)) (param ,j (ref eq))
            (result (ref eq)) (local ,a (ref eq)) (local ,b (ref eq)) ,forms ...)
     (equal? (skip-prefills (statements forms) (list v i j))
             `((local.set ,a (call $loop-vector-ref (local.get ,v) (local.get ,i)))
               (local.set ,b (call $loop-vector-ref (local.get ,v) (local.get ,j)))
               (drop (call $loop-vector-set! (local.get ,v) (local.get ,i) (local.get ,b)))
               (return_call $loop-vector-set! (local.get ,v) (local.get ,j) (local.get ,a))))]
    [_ #f]))

;; partition-step : list? symbol? symbol? symbol? boolean? -> (or/c #f list?)
;;   Check the two parallel updates and return their scratch slots.
(define (partition-step forms label i j swap?)
  (match forms
    [`((local.set ,inc (call $loop-fx-inc (local.get ,(== i))))
       ,extra ...
       (local.set ,next-i (local.get ,inc))
       (local.set ,next-j (local.get ,new-j))
       (local.set ,(== i) (local.get ,next-i))
       (local.set ,(== j) (local.get ,next-j))
       (br ,(== label)))
     (cond
       [swap?
        (and (equal? extra `((local.set ,new-j (call $loop-fx-inc (local.get ,j)))))
             (list inc next-i next-j new-j))]
       [else (and (null? extra) (eq? new-j j) (list inc next-i next-j))])]
    [_ #f]))

;; partition-code : datum? symbol? symbol? symbol? symbol? symbol? -> datum?
;;   The invariant 0 <= j <= i < hi keeps both accesses in bounds. No
;;   failure can restart a partially mutated range. Re-enter the original
;;   loop at i = hi to share its exit, including any calls and tail calls.
(define (partition-code vec i j hi pivot cmp)
  `(block $range.slow
     ,@(index-guard i '$range.i)
     ,@(index-guard j '$range.j)
     ,@(index-guard hi '$range.hi)
     (br_if $range.slow (i32.gt_u (local.get $range.j) (local.get $range.i)))
     (br_if $range.slow (i32.ge_u (local.get $range.i) (local.get $range.hi)))
     ,@(if (eq? (car vec) 'struct.get)
           '((br_if $range.slow (i32.eqz (ref.test (ref $Closure2) (local.get $clos)))))
           null)
     ,@(array-guard vec '$range.a #t)
     (br_if $range.slow (i32.ge_u (local.get $range.hi) (array.len (local.get $range.a))))
     (loop $range.partition
       (local.set $range.elem (array.get $Array (local.get $range.a) (local.get $range.i)))
       (if (i32.eqz (ref.eq (call ,cmp (local.get $range.elem) (local.get ,pivot)) (global.get $false)))
           (then
            (array.set $Array (local.get $range.a) (local.get $range.i)
                       (array.get $Array (local.get $range.a) (local.get $range.j)))
            (array.set $Array (local.get $range.a) (local.get $range.j) (local.get $range.elem))
            (local.set $range.j (i32.add (local.get $range.j) (i32.const 1)))))
       (local.set $range.i (i32.add (local.get $range.i) (i32.const 1)))
       (br_if $range.partition (i32.lt_u (local.get $range.i) (local.get $range.hi))))
     (local.set ,i (local.get ,hi))
     (local.set ,j ,(boxed-index '(local.get $range.j)))))

;; partition : datum? hash? -> (or/c #f datum?)
;;   Recognize a primitive comparison followed by an optional known swap.
;;   Only scratch slots reset at the header may be skipped on the fast path.
(define (partition loop swaps)
  (let/ec reject
    ;; miss : -> none/c
    ;;   Retain the original loop on an unproven input or update.
    (define (miss) (reject #f))
    (match-define `(loop ,label (result (ref eq)) ,body ...) loop)
    (define forms (statements body))
    (define core (skip-prefills forms null))
    (define reset (map cadr (take forms (- (length forms) (length core)))))
    (match core
      [`((local.set ,done (call $loop-fx-eq (local.get ,i) (local.get ,hi)))
         (if (result (ref eq)) (ref.eq (local.get ,done) (global.get $false))
             (then ,work ...) (else ,_ ...)))
       (match (statements work)
         [`((local.set ,elem (call $loop-vector-ref ,vec (local.get ,(== i))))
            (local.set ,test (call ,cmp (local.get ,elem) (local.get ,pivot)))
            (if (result (ref eq)) (ref.eq (local.get ,test) (global.get $false))
                (then ,skip ...) (else ,swap ...)))
          #:when (memq cmp '($loop-fx-lt $loop-fx-le $loop-fx-gt $loop-fx-ge))
          (define source
            (match vec
              [`(local.get ,v) v]
              [`(struct.get $Closure2 ,(or '$free0 '$free1)
                            (ref.cast (ref $Closure2) (local.get $clos))) '$clos]
              [_ (miss)]))
          (match (statements swap)
            [`((drop (call ,target ,(== vec) (local.get ,(== i)) (local.get ,j))) ,step ...)
             #:when (hash-has-key? swaps target)
             (define a (partition-step (statements skip) label i j #f))
             (define b (partition-step step label i j #t))
             (define live (list i j hi source pivot))
             (unless (and a b) (miss))
             (define temps (list* done elem test (append a b)))
             (and (not (check-duplicates live eq?))
                  (not (check-duplicates temps eq?))
                  (andmap (lambda (x) (memq x reset)) temps)
                  (not (ormap (lambda (x) (memq x reset)) live))
                  (partition-code vec i j hi pivot cmp))]
            [_ #f])]
         [_ #f])]
      [_ #f])))

;; partition-worker : datum? hash? -> (or/c #f datum?)
;;   Add at most one fast loop. Preserve the surrounding control flow.
(define (partition-worker f swaps)
  (define found? #f)
  ;; walk : datum? -> datum?
  ;;   Do not rescan nested loops.
  (define (walk w)
    (match w
      [`(loop ,_ (result (ref eq)) ,_ ...)
       (define code (and (not found?) (partition w swaps)))
       (cond
         [code (set! found? #t) `(block (result (ref eq)) ,code ,w)]
         [else w])]
      [(list* 'loop _) w]
      [(? pair?) (map walk w)]
      [_ w]))
  (match f
    [`(func ,name ,forms ...)
     (define-values (header body)
       (splitf-at forms (lambda (x) (and (pair? x) (memq (car x) '(type param result local))))))
     (define rewritten (map walk body))
     (and found?
          `(func ,name ,@header
                 (local $range.i i32) (local $range.j i32) (local $range.hi i32)
                 (local $range.a (ref $Array)) (local $range.elem (ref eq))
                 ,@rewritten))]
    [_ #f]))

;; range-pass : list? symbol? symbol? (or/c #f symbol? natural?) list? [boolean?] -> (or/c #f list?)
;;   Prove one complete iteration. A false bound means count down to -1.
;;   Ascending loops use an exclusive bound unless the upper index moves
;;   inward too. In that case the first upper index is itself accessible.
(define (range-pass prelude done i bound steps [inward? #f])
  (let/ec reject
    ;; miss : -> none/c
    ;;   Keep the original loop if any part of the proof fails.
    (define (miss) (reject #f))
    (define assigned (make-hasheq))
    (define origins  (make-hasheq))
    (define arrays   (make-hasheq))
    (define writes   (make-hasheq))
    (define sources null)
    (define accesses 0)
    (define fill? #f)
    (define idx '(local.get $range.i))
    (define end '(local.get $range.j))
    (define next `(,(if bound 'i32.add 'i32.sub) ,idx (i32.const 1)))
    (define prev '(i32.sub (local.get $range.j) (i32.const 1)))
    ;; index : symbol? -> datum?
    ;;   Only the tested induction variables are known to be in range.
    (define (index y)
      (cond [(eq? y i) idx]
            [(and inward? (eq? y bound)) end]
            [else (miss)]))
    ;; assign! : symbol? (or/c #f symbol?) -> void?
    ;;   Track unit steps through parallel-update copies. Any other store
    ;;   kills the proof, even when it targets a previously proved temporary.
    (define (assign! x origin)
      (when (or (eq? x i) (eq? x bound)) (miss))
      (hash-set! assigned x #t)
      (hash-set! origins x origin))
    (for ([s (in-list prelude)]) (assign! (cadr s) #f))
    (assign! done #f)
    ;; storage : symbol? -> datum?
    ;;   Allocate at most two guarded array slots, in order of first use.
    (define (storage v)
      (unless (hash-has-key? arrays v)
        (when (= (hash-count arrays) 2) (miss))
        (hash-set! arrays v (if (null? sources) '$range.a '$range.b))
        (set! sources (cons v sources)))
      (set! accesses (add1 accesses))
      `(local.get ,(hash-ref arrays v)))
    ;; leaf? : datum? -> boolean?
    ;;   Forbid hidden control transfers and nested local assignments.
    (define (leaf? v)
      (match v
        [`(local.get ,_) #t]
        [`(global.get ,_) #t]
        [`(ref.i31 (i32.const ,_)) #t]
        [_ #f]))
    ;; check-branch! : datum? -> void?
    ;;   Keep conditional work in its original position, including all its
    ;;   checked accesses. Either arm may execute, so invalidate the origin
    ;;   of every local written in either arm. No jumps, loops or tees.
    (define (check-branch! w)
      (match w
        [`(local.set ,x ,expr)
         (assign! x #f)
         (check-branch! expr)]
        [`(,(or 'if 'then 'else 'drop 'block 'result 'ref 'ref.eq 'local.get 'global.get
                'struct.get 'ref.cast 'call 'ref.i31 'i32.const) ,subs ...)
         (for ([sub (in-list subs)] #:when (pair? sub)) (check-branch! sub))]
        [_ (miss)]))
    (define updates (if inward? (list i bound) (list i)))
    (when (< (length steps) (length updates)) (miss))
    (define-values (work tail) (split-at-right steps (length updates)))
    (define body
      (for/list ([s (in-list work)])
        (match s
          [(list* 'if _) (check-branch! s) s]
          [`(local.set ,x ,rhs)
           ;; Late arithmetic may still have the ordinary binary operators.
           (define step
             (match rhs
               [(or `(call $loop-fx-inc (local.get ,y))
                    `(call $+/2 (local.get ,y) ,(== (Imm 1))))
                (and bound (eq? y i) i)]
               [(or `(call $loop-fx-dec (local.get ,y))
                    `(call $-/2 (local.get ,y) ,(== (Imm 1))))
                (cond [(and inward? (eq? y bound)) bound]
                      [(and (not bound) (eq? y i)) i]
                      [else #f])]
               [_ #f]))
           (assign! x (match rhs
                        [`(local.get ,y) (hash-ref origins y #f)]
                        [_ step]))
           (match rhs
             [`(call $loop-vector-ref (local.get ,v) (local.get ,y))
              `(local.set ,x (array.get $Array ,(storage v) ,(index y)))]
             [_ #:when step `(local.set ,x ,(boxed-index (if (eq? step i) next prev)))]
             [`(call ,_ ,(? leaf?) ...) s]
             [(? leaf?) s]
             [_ (miss)])]
          [`(drop (call $loop-vector-set! (local.get ,v) (local.get ,y) ,(? leaf? val)))
           (hash-set! writes v #t)
           (when (equal? val `(local.get ,i)) (set! fill? #t))
           `(array.set $Array ,(storage v) ,(index y) ,val)]
          [_ (miss)])))
    ;; Avoid duplicating large bodies for one access or specializing a
    ;; constant fill already covered by strided lowering.
    (unless (or (>= accesses 2) (and fill? (<= (length work) 4))) (miss))
    ;; Both copied steps must reach their own update. Since i < j,
    ;; i + 1 and j - 1 remain within the original inclusive interval.
    (for ([s (in-list tail)] [var (in-list updates)])
      (match s
        [`(local.set ,(== var) (local.get ,x)) #:when (eq? (hash-ref origins x #f) var) (void)]
        [_ (miss)]))
    (define guards
      (for/list ([v (in-list (reverse sources))])
        (when (or (eq? v i) (and inward? (eq? v bound)) (hash-has-key? assigned v)) (miss))
        (define a (hash-ref arrays v))
        `(,@(array-guard `(local.get ,v) a (hash-ref writes v #f))
          (br_if $range.slow (,(if (and bound (not inward?)) 'i32.gt_u 'i32.ge_u)
                              ,(if bound end idx) (array.len (local.get ,a)))))))
    ;; A positive trip count is necessary for the do-while fast path.
    ;; In particular, never turn a missed equality exit into a less-than
    ;; loop. Neither unit step can overflow a fixnum within these bounds.
    (define upper-guard
      (if bound
          `(,@(if (symbol? bound)
                 (index-guard bound '$range.j)
                 `((local.set $range.j (i32.const ,bound))))
            (br_if $range.slow (i32.ge_u ,idx ,end)))
          null))
    (define label (cond [inward? '$range.inward] [bound '$range.up] [else '$range.down]))
    `(block $range.slow
       ,@(index-guard i '$range.i)
       ,@upper-guard
       ,@(append* guards)
       (loop ,label
         ,@prelude
         (local.set ,done (global.get $false))
         ,@body ,@tail
         (local.set $range.i ,next)
         ,@(if inward? `((local.set $range.j ,prev)) null)
         (br_if ,label ,(if bound `(i32.lt_u ,idx ,end) `(i32.ge_s ,idx (i32.const 0))))))))

;; range-loop : list? list? -> (or/c #f list?)
;;   Normalize void and value-producing loops and one copy of a limit.
;;   Preserve the original loop for the exit expression and all guard misses.
(define (range-loop loop result)
  (match-define `(loop ,label ,body ...) loop)
  (define forms (statements (drop body (length result))))
  (define core (skip-prefills forms null))
  (define alias
    (match core
      [`((local.set ,x (local.get ,y)) ,_ ,_) (car core)]
      [_ #f]))
  (define test (if alias (cdr core) core))
  (match test
    [`((local.set ,done (call ,op (local.get ,i) ,limit))
       (if ,types ... (ref.eq (local.get ,done) (global.get $false))
           (then ,work ...) (else ,_ ...)))
     #:when (equal? types result)
     (define bound
       (match limit
         [`(local.get ,x)
          (cond [(not alias) x]
                [(eq? x (cadr alias)) (cadr (caddr alias))]
                [else #f])]
         [`(ref.i31 (i32.const ,(? exact-nonnegative-integer? n)))
          #:when (and (not alias) (even? n) (<= (arithmetic-shift n -1) most-positive-fixnum))
          (arithmetic-shift n -1)]
         [_ #f]))
     (define down? (and (eq? op '$loop-fx-lt) (equal? bound 0)))
     (and (or down? (and bound (memq op '($loop-fx-eq $loop-fx-ge))))
          (match (statements work)
            [`(,steps ... (br ,(== label)))
             #:when (<= 1 (length steps) 14)
             (define inward?
               (and (eq? op '$loop-fx-ge) (symbol? bound) (not alias)
                    (match (last steps)
                      [`(local.set ,(== bound) ,_) #t]
                      [_ #f])))
             (range-pass (take forms (- (length forms) 2)) done i (and (not down?) bound)
                         steps inward?)]
            [_ #f]))]
    [_ #f]))

;; range-worker : list? natural? -> (or/c #f pair?)
;;   Return the number of versioned loops and the rewritten worker.
;;   Keep unsuccessful paths shared. The caller bounds even nested scans.
(define (range-worker f budget)
  (define count 0)
  (define upper? #f)
  (define temps null)
  ;; private-products : list? -> list?
  ;;   Preserve the single-definition proof used by guarded arithmetic.
  ;;   Only rename product locals reset at each iteration, including at
  ;;   the original loop's exit test. They cannot carry state out or in.
  (define (private-products fast)
    (match-define `(loop ,_ ,body ...) (last fast))
    (define reset (make-hasheq))
    (define names (make-hasheq))
    (for ([s (in-list body)]
          #:break (not (match s [`(local.set ,_ ,(== (Undefined))) #t] [_ #f])))
      (hash-set! reset (cadr s) #t))
    (for ([s (in-list body)])
      (match s
        [`(local.set ,x (call ,(or '$*/2 '$loop-fx-mul) ,_ ,_))
         #:when (and (hash-ref reset x #f) (not (hash-has-key? names x)))
         (define new (string->symbol (format "$range.product.~a" (length temps))))
         (set! temps (cons new temps))
         (hash-set! names x new)]
        [_ (void)]))
    ;; rename : datum? -> datum?
    ;;   Substitute only Wasm local operands in the guarded copy.
    (define (rename w)
      (match w
        [`(,(and op (or 'local.get 'local.set)) ,x ,rhs ...)
         (list* op (hash-ref names x x) (map rename rhs))]
        [(? pair?) (map rename w)]
        [_ w]))
    (if (hash-empty? names) fast (rename fast)))
  ;; walk : datum? -> datum?
  ;;   Never descend into a newly emitted path or its fallback.
  (define (walk w)
    (cond
      [(or (= count budget) (not (pair? w))) w]
      [(and (eq? (car w) 'loop) (pair? (cdr w)) (symbol? (cadr w)))
       (define result (if (and (pair? (cddr w)) (equal? (caddr w) '(result (ref eq))))
                          (list (caddr w)) null))
       (define fast (range-loop w result))
       (cond
         [fast
          (set! count (add1 count))
          (unless (eq? (cadr (last fast)) '$range.down) (set! upper? #t))
          `(block ,@result ,(private-products fast) ,w)]
         [else (visit w)])]
      [else (visit w)]))
  ;; visit : list? -> list?
  ;;   Reuse unchanged list tails and stop immediately at the module cap.
  (define (visit xs)
    (cond
      [(or (= count budget) (null? xs)) xs]
      [else
       (define head (walk (car xs)))
       (define tail (visit (cdr xs)))
       (if (and (eq? head (car xs)) (eq? tail (cdr xs))) xs (cons head tail))]))
  (match-define `(func ,name ,forms ...) f)
  (define-values (header body)
    (splitf-at forms (lambda (x) (and (pair? x) (memq (car x) '(type param result local))))))
  (define rewritten (visit body))
  (define reserved (append temps '($range.i $range.j $range.a $range.b)))
  (and (positive? count)
       (not (for/or ([decl (in-list header)])
              (and (memq (car decl) '(param local)) (memq (cadr decl) reserved))))
       (cons count
             `(func ,name ,@header
                    ,@(for/list ([x (in-list temps)]) `(local ,x (ref eq)))
                    (local $range.i i32) ,@(if upper? '((local $range.j i32)) null)
                    (local $range.a (ref $Array)) (local $range.b (ref $Array))
                    ,@rewritten))))


;; constructor-width : datum? -> (or/c #f natural?)
;;   Recognize a fresh vector made from all parameters in their original order.
(define (constructor-width f)
  (match f
    [`(func ,_ (param ,ps (ref eq)) ... (result (ref eq))
            (return (struct.new $Vector (i32.const 0) (i32.const 0)
                                (array.new_fixed $Array ,n (local.get ,xs) ...))))
     (and (<= 2 n 4) (= n (length ps)) (equal? ps xs) n)]
    [_ #f]))

;; component-op : symbol? -> (or/c #f symbol?)
;;   Select the exact operation on two proven flonums.
(define (component-op op)
  (case op
    [($+/2) 'f64.add]
    [($-/2) 'f64.sub]
    [($*/2) 'f64.mul]
    [else #f]))

;; component-summary : list? symbol? symbol? hash? hash? -> (or/c #f natural? list?)
;;   A dot product yields its width, a vector producer its ordered operations.
;;   Require consecutive reads, fresh destinations and a complete result proof.
(define (component-summary forms a b projections constructors)
  (let/ec miss
    (define assigned (make-hasheq))
    (let loop ([xs forms] [i 0] [ops '()] [results '()])
      (match xs
        [(list `(return_call $+/2 ,left ,right))
         #:when (and (>= i 2) (andmap (lambda (op) (eq? op 'f64.mul)) ops))
         ;; N-ary + folds from exact zero, which returns the first flonum
         ;; unchanged. A binary + can also have no initial zero.
         (define sum
           (for/fold ([s (Imm 0)]) ([z (in-list (reverse results))])
             `(call $+/2 ,s (local.get ,z))))
         (and (or (equal? sum `(call $+/2 ,left ,right))
                  (and (= i 2) (equal? sum `(call $+/2 (call $+/2 ,(Imm 0) ,left) ,right))))
              i)]
        [(list `(return_call ,ctor (local.get ,zs) ...))
         (and (eqv? i (hash-ref constructors ctor #f))
              (equal? (reverse results) zs)
              (reverse ops))]
        [(list* `(local.set ,x (call ,getter (local.get ,(== a))))
                `(local.set ,y (call ,getter (local.get ,(== b))))
                `(local.set ,z (call ,operator (local.get ,x) (local.get ,y))) rest)
         (define op (component-op operator))
         (unless (and op (< i 4) (eqv? (hash-ref projections getter #f) i)) (miss #f))
         (for ([slot (in-list (list x y z))])
           (when (or (memq slot (list a b)) (hash-ref assigned slot #f)) (miss #f))
           (hash-set! assigned slot #t))
         (loop rest (add1 i) (cons op ops) (cons z results))]
        [_ #f]))))

;; summarize-components : list? hash? hash? -> (values hash? hash?)
;;   Index exact callees before rewriting any caller, regardless of source order.
(define (summarize-components fs projections constructors)
  (define dots      (make-hasheq))
  (define producers (make-hasheq))
  (when (>= (hash-count projections) 2)
    (for ([f (in-list fs)] #:when (small-worker? f))
      (match f
        [`(func ,name (param ,a (ref eq)) (param ,b (ref eq)) (result (ref eq))
                (local ,_ (ref eq)) ... ,forms ...)
         (define body (skip-prefills (statements forms) (list a b)))
         (define summary (component-summary body a b projections constructors))
         (cond
           [(number? summary) (hash-set! dots name summary)]
           [summary           (hash-set! producers name summary)])]
        [_ (void)])))
  (values dots producers))

;; dot-product-body : symbol? symbol? natural? -> list?
;;   Keep intermediates in f64. On a type or bounds miss, restart the pure
;;   worker so the original vector and numeric operations report errors.
(define (dot-product-body a b width)
  (define x '(local.get $range.x))
  (define y '(local.get $range.y))
  (define product `(f64.mul ,(flonum-payload x) ,(flonum-payload y)))
  `((local $range.a (ref $Array)) (local $range.b (ref $Array))
    (local $range.x (ref eq)) (local $range.y (ref eq)) (local $range.acc f64)
    (block $range.slow
      ,@(array-guard `(local.get ,a) '$range.a #f)
      ,@(array-guard `(local.get ,b) '$range.b #f)
      ,@(for/list ([arr '($range.a $range.b)])
          `(br_if $range.slow (i32.lt_u (array.len (local.get ,arr)) (i32.const ,width))))
      ,@(append*
         (for/list ([i (in-range width)])
           `((local.set $range.x (array.get $Array (local.get $range.a) (i32.const ,i)))
             (local.set $range.y (array.get $Array (local.get $range.b) (i32.const ,i)))
             (br_if $range.slow (i32.eqz ,(flonum-pair-test x y)))
             ;; Starting with 0.0 would lose negative zero.
             (local.set $range.acc ,(if (zero? i) product `(f64.add (local.get $range.acc) ,product))))))
      (return (struct.new $Flonum (i32.const 0) (local.get $range.acc))))))

;; scalarize-vector : list? list? hash? hash? (-> symbol?) -> (or/c #f list?)
;;   Eliminate one temporary at worker entry. Its only uses must be direct
;;   calls to matching dot products. The original body handles guard misses.
(define (scalarize-vector params body producers dots fresh-name)
  (let/ec miss
    ;; reject : -> none/c
    ;;   Abandon the entire candidate on an unknown use or exhausted budget.
    (define (reject) (miss #f))
    (match-define (list tmp ops a b)
      (match body
        [(cons `(local.set ,v ,rhs) _)
         (define call
           (match rhs
             [`(block $anf-rhs-region (result (ref eq)) ,x) x]
             [_ rhs]))
         (match call
           [`(call ,producer (local.get ,x) (local.get ,y))
            (list v (hash-ref producers producer reject) x y)]
           [_ (reject)])]
        [_ (reject)]))
    (when (memq tmp params) (reject))
    (define width (length ops))
    (define inputs (make-hasheq))
    (define scalars (make-hasheq))
    (define guards '())
    (define slots '())
    (define calls 0)

    ;; fresh : datum? -> symbol?
    ;;   Allocate a private Wasm local within the worker's code budget.
    (define (fresh type)
      (when (>= (length slots) 40) (reject))
      (define name (fresh-name))
      (set! slots (cons `(local ,name ,type) slots))
      name)
    ;; emit : datum? -> void?
    ;;   Accumulate pure entry checks and loads in reverse order.
    (define (emit w) (set! guards (cons w guards)))
    ;; capture : datum? -> datum?
    ;;   Compute an unboxed component once for all its uses.
    (define (capture value)
      (define name (fresh 'f64))
      (emit `(local.set ,name ,value))
      `(local.get ,name))
    ;; checked-flonum : datum? -> datum?
    ;;   Fall back before attempting to extract a non-flonum.
    (define (checked-flonum ref)
      (emit `(br_if $sra.slow (i32.eqz (ref.test (ref $Flonum) ,ref))))
      (capture (flonum-payload ref)))

    (define arr (fresh '(ref $Array)))
    (define elem (fresh '(ref eq)))
    ;; lanes : symbol? -> list?
    ;;   Read a vector parameter once, after checking representation and bounds.
    (define (lanes p)
      (unless (and (memq p params) (not (hash-has-key? scalars p))) (reject))
      (hash-ref! inputs p
        (lambda ()
          (for-each emit (array-guard `(local.get ,p) arr #f '$sra.slow))
          (emit `(br_if $sra.slow (i32.lt_u (array.len (local.get ,arr)) (i32.const ,width))))
          (for/list ([i (in-range width)])
            (emit `(local.set ,elem (array.get $Array (local.get ,arr) (i32.const ,i))))
            (checked-flonum `(local.get ,elem))))))
    (define result
      (for/list ([x (lanes a)] [y (lanes b)] [op (in-list ops)])
        (capture `(,op ,x ,y))))
    ;; components : symbol? -> list?
    ;;   Substitute the scalar components for a use of the temporary.
    (define (components x) (if (eq? x tmp) result (lanes x)))
    ;; dot : symbol? symbol? -> datum?
    ;;   Fold in source order without a floating-point zero seed.
    (define (dot x y)
      (when (>= calls 4) (reject))
      (set! calls (add1 calls))
      (for/fold ([sum #f]) ([u (components x)] [v (components y)])
        (define product `(f64.mul ,u ,v))
        (if sum `(f64.add ,sum ,product) product)))
    ;; box : datum? -> datum?
    ;;   Construct the single observable result of a reduction.
    (define (box v) `(struct.new $Flonum (i32.const 0) ,v))

    ;; A scalar parameter needs its own entry guard. Each computed result is
    ;; private to the remainder of its sequence, including both descendant
    ;; branches. Never use a definition from a sibling branch or a nested RHS.
    (define reserved (cons tmp params))
    ;; operand : symbol? hash? -> datum?
    ;;   Read a computed scalar or check a numeric parameter exactly once.
    (define (operand x env)
      (cond
        [(memq x params)
         (when (hash-has-key? inputs x) (reject))
         (hash-ref! scalars x (lambda () (checked-flonum `(local.get ,x))))]
        [else `(local.get ,(hash-ref env x reject))]))
    ;; sequence : list? hash? -> list?
    ;;   Skip only initializers that cannot change an incoming value.
    (define (sequence xs env)
      (skip-prefills (statements xs) (append reserved (hash-keys env))))
    ;; value : datum? hash? -> datum?
    ;;   Accept only fresh numeric results. Reboxing an alias of a parameter
    ;;   could change observable identity. Negative roots need Racket's sqrt.
    (define (value w env)
      (match w
        [(or `(block (result (ref eq)) ,xs ...)
             `(block $anf-rhs-region (result (ref eq)) ,xs ...))
         (define parts (sequence xs env))
         (when (null? parts) (reject))
         (define-values (steps inner)
           (for/fold ([steps null] [inner env]) ([part (in-list (drop-right parts 1))])
             (define-values (step next) (assign part inner))
             (values (cons step steps) next)))
         (define result (value (last parts) inner))
         (if (null? steps) result `(block (result f64) ,@(reverse steps) ,result))]
        [`(call ,op (local.get ,x) (local.get ,y))
         #:when (and (eqv? (hash-ref dots op #f) width) (or (eq? x tmp) (eq? y tmp)))
         (dot x y)]
        [`(call ,op (local.get ,x) (local.get ,y))
         #:when (component-op op)
         `(,(component-op op) ,(operand x env) ,(operand y env))]
        [`(call $sqrt (local.get ,x))
         (define v (operand x env))
         `(block (result f64)
            (br_if $sra.slow (f64.lt ,v (f64.const 0)))
            (f64.sqrt ,v))]
        [_ (reject)]))
    ;; check-destination : symbol? hash? -> void?
    ;;   Disallow overwriting any value on which the proof depends.
    (define (check-destination x env)
      (when (or (memq x reserved) (hash-has-key? env x)) (reject)))
    ;; assign : datum? hash? -> (values datum? hash?)
    ;;   Bind the new scalar after translating its RHS in the old environment.
    (define (assign w env)
      (match w
        [`(local.set ,x ,rhs)
         (check-destination x env)
         (define r (value rhs env))
         (define slot (fresh 'f64))
         (values `(local.set ,slot ,r) (hash-set env x slot))]
        [_ (reject)]))
    ;; tail : list? hash? -> list?
    ;;   Require every path to return a fresh result. The original Wasm
    ;;   tests against #f, so a true comparison selects its else branch.
    (define (tail xs env)
      (match xs
        [(list `(return (local.get ,x)))
         `((return ,(box `(local.get ,(hash-ref env x reject)))))]
        [(list `(return (struct.new $Flonum (i32.const 0) (f64.const ,_)))) xs]
        [(list `(return_call ,op ,args ...))
         `((return ,(box (value `(call ,op ,@args) env))))]
        [(list `(local.set ,t (call ,pred (local.get ,x)))
               `(if (result (ref eq)) (ref.eq (local.get ,t) (global.get $false))
                    (then ,ys ...) (else ,zs ...)))
         #:when (memq pred '($positive? $negative?))
         (check-destination t env)
         (define cmp (if (eq? pred '$positive?) 'f64.gt 'f64.lt))
         `((if (,cmp ,(operand x env) (f64.const 0))
               (then ,@(tail (sequence zs env) env))
               (else ,@(tail (sequence ys env) env)))
           (unreachable))]
        [(cons x rest)
         (define-values (step next) (assign x env))
         (cons step (tail rest next))]
        [_ (reject)]))
    (define fast (tail (cdr body) (hasheq)))
    (unless (positive? calls) (reject))
    `(,@(reverse slots)
      (block $sra.slow ,@(reverse guards) ,@fast))))

;; specialize-vector-loops : list? hash? [#:dot-products? boolean?] [#:fresh-local (-> symbol?)] -> list?
;;   Index the relevant callees once, independently of function order. Direct
;;   vector projections need not cause a numeric loop helper to be emitted.
(define (specialize-vector-loops fs used #:dot-products? [products? #f]
                                 #:fresh-local [fresh-name #f])
  (define loops? (hash-ref used '$vector-ref #f))
  (define constructors (make-hasheq))
  (define projections  (make-hasheq))
  (define swaps        (make-hasheq))
  (when (or loops? products?)
    (for ([f (in-list fs)] #:when (small-worker? f))
      (when (and loops? (swap-worker? f))
        (hash-set! swaps (cadr f) #t))
      (when products?
        (cond
          [(projection-index f) => (lambda (i) (hash-set! projections (cadr f) i))]
          [(constructor-width f) => (lambda (n) (hash-set! constructors (cadr f) n))]))))
  (define-values (dots producers) (summarize-components fs projections constructors))
  ;; Bound extra code per module, including when many workers share getters.
  (define budget (if (hash-empty? dots) 0 4))
  (define vector-budget (if (and fresh-name (positive? budget) (not (hash-empty? producers))) 2 0))
  (define regions (make-hasheq))
  ;; specialize : datum? -> (or/c #f datum?)
  ;;   Share the bounded worker scan and retain the original forms on a miss.
  (define (specialize f)
    (match f
      [`(func ,name (param ,params (ref eq)) ... (result (ref eq))
              (local ,locals (ref eq)) ... ,forms ...)
       (define body (skip-prefills (statements forms) params))
       (define fast
         (cond
           [(and loops? (reduction body params)) => values]
           [(and (positive? budget) (hash-ref dots name #f))
            => (lambda (n)
                 (set! budget (sub1 budget))
                 (append (dot-product-body (car params) (cadr params) n) forms))]
           [(and (positive? vector-budget) (scalarize-vector params body producers dots fresh-name))
            => (lambda (region)
                 (hash-set! regions name region)
                 (set! vector-budget (sub1 vector-budget))
                 (append region forms))]
           [else #f]))
       (and fast
            `(func ,name ,@(for/list ([p params]) `(param ,p (ref eq))) (result (ref eq))
                   ,@(for/list ([x locals]) `(local ,x (ref eq))) ,@fast))]
      [_ #f]))
  ;; The vector-projection flag also excludes instrumented builds.
  (define range-budget
    (if (and loops? products? (hash-ref used '$vector-set! #f)) 2 0))
  (define optimized
    (if (or loops? (positive? budget))
        (for/list ([f (in-list fs)])
          (define small? (small-worker? f))
          (or (and small?
                   (or (specialize f)
                       (and (not (hash-empty? swaps)) (partition-worker f swaps))))
              ;; A small inner loop can live in a larger worker. Keep the
              ;; expanded inspection limit local to the bounded range proof.
              (and (positive? range-budget) (eq? (car f) 'func)
                   (or small? (small-worker? f 2048))
                   (let ([r (range-worker f range-budget)])
                     (when r (set! range-budget (- range-budget (car r))))
                     (and r (cdr r))))
              f))
        fs))
  (if (hash-empty? regions) optimized (specialize-flonum-results optimized regions fresh-name)))

;; resumable-range : datum? -> (or/c #f datum?)
;;   Specialize the work arm of a counted loop. Keep the original loop as
;;   both the exit test and the continuation for unexpected index updates.
(define (resumable-range loop)
  (let/ec miss
    ;; reject : -> none/c
    ;;   Leave this candidate unchanged.
    (define (reject) (miss #f))
    (define label (cadr loop))
    (unless (symbol? label) (reject))
    (define stores (make-hasheq))
    (define remaining 750)
    ;; scan : datum? -> void?
    ;;   Bound failed attempts even in nested loops. Adding blocks requires
    ;;   symbolic branches. Only local references stable throughout the loop
    ;;   may be read before the original header.
    (define (scan item)
      (when (pair? item)
        (set! remaining (sub1 remaining))
        (when (negative? remaining) (reject))
        (case (car item)
          [(loop try try_table br_table) (reject)]
          [(br br_if br_on_cast br_on_cast_fail br_on_null br_on_non_null)
           (unless (and (symbol? (cadr item)) (not (memq (cadr item) '($vr.exit $vr.done))))
             (reject))]
          [(local.set local.tee) (hash-set! stores (cadr item) #t)])
        (for-each scan (cdr item))))
    (define body (cddr loop))
    (for-each scan body)
    (define-values (result forms)
      (match body
        [`((result (ref eq)) . ,rest) (values '((result (ref eq))) (statements rest))]
        [_ (values null (statements body))]))
    (define-values (prefill core)
      (splitf-at forms
                 (lambda (s)
                   (match s
                     [`(local.set ,_ ,(== (Undefined))) #t]
                     [`(local.set ,_ (global.get ,(or '$false '$dummy-closure))) #t]
                     ['(nop) #t]
                     [_ #f]))))
    ;; Normalize a copied bound or the scoped ANF temporary used by
    ;; (vector-length v). Keep its binding live in the fast arm too.
    (define-values (binding header)
      (match core
        [`((local.set ,dest (block $anf-rhs-region (result (ref eq)) ,rhs ...)) ,rest)
         (match (statements rhs)
           [`((local.set ,t ,(== (Undefined))) (local.set ,t (call $vector-length (local.get ,v)))
              (call ,test (local.get ,i) (local.get ,t)))
            (values `(local.set ,t (call $vector-length (local.get ,v)))
                    `((local.set ,dest (call ,test (local.get ,i) (local.get ,t))) ,rest))]
           [_ (reject)])]
        [(list a b c) (values a (list b c))]
        [_ (values #f core)]))
    (match header
      [`((local.set ,done (call ,(or '$loop-fx-eq '$loop-fx-ge '$=/2) (local.get ,i) ,limit))
         (if ,types ... (ref.eq (local.get ,done) (global.get $false)) (then ,work ...) (else ,_ ...)))
       (when (or (not (equal? types result)) (eq? done i)
                 (and binding (eq? (cadr binding) i))
                 (for/or ([s (in-list prefill)]) (and (eq? (car s) 'local.set) (eq? (cadr s) i))))
         (reject))
       (define idx '(local.get $vr.i))
       (define end '(local.get $vr.n))
       (define length-source #f)
       ;; stable : symbol? -> symbol?
       ;;   A stored limit could change between iterations.
       (define (stable x)
         (when (hash-has-key? stores x) (reject))
         x)
       (define bound-guards
         (match* (limit binding)
           [(`(ref.i31 (i32.const ,(? exact-nonnegative-integer? k))) #f)
            #:when (and (even? k) (<= (arithmetic-shift k (- fixnum-shift)) most-positive-fixnum))
            `((local.set $vr.n (i32.const ,(arithmetic-shift k (- fixnum-shift)))))]
           [(`(local.get ,x) #f) (index-guard (stable x) '$vr.n '$vr.exit)]
           [(`(local.get ,x) `(local.set ,x (local.get ,y)))
            (index-guard (stable y) '$vr.n '$vr.exit)]
           [(`(local.get ,x) `(local.set ,x (call $vector-length (local.get ,v))))
            (set! length-source (stable v))
            (set! binding `(local.set ,x ,(boxed-index end)))
            `((br_if $vr.exit (i32.eqz (ref.test (ref $Vector) (local.get ,v))))
              (local.set $vr.n (array.len (struct.get $Vector $arr (ref.cast (ref $Vector) (local.get ,v)))))
              (br_if $vr.exit (i32.gt_u ,end (i32.const ,most-positive-fixnum))))]
           [(_ _) (reject)]))
       (define slots (make-hash))
       (define sources null)
       (define writes (make-hasheq))
       (define updated? #f)
       (define repeats? #f)
       ;; cached-vector : datum? -> symbol?
       ;;   Pair each guarded array with its original captured vector.
       (define (cached-vector v)
         (if (eq? (hash-ref slots v) '$vr.a) '$vr.va '$vr.vb))
       ;; storage : datum? -> datum?
       ;;   Record the backing arrays in first-use order. A write to i in
       ;;   either branch prevents using the cursor for any later access.
       (define (storage v)
         (when (or updated? (eq? i v)) (reject))
         (unless (hash-has-key? slots v)
           (when (>= (length sources) 2) (reject))
           (hash-set! slots v (if (null? sources) '$vr.a '$vr.b))
           (set! sources (cons v sources)))
         `(local.get ,(hash-ref slots v)))
       ;; rewrite : datum? -> datum?
       ;;   Preserve evaluation order, including callbacks, dependent
       ;;   subscripts and assignments in the induction update itself.
       (define (rewrite node)
         (match node
           [`(,(and tag (or 'local.set 'local.tee)) ,(== i) ,rhs ...)
            (define new (map rewrite rhs))
            (set! updated? #t)
            `(,tag ,i ,@new)]
           [`(call $loop-vector-ref (local.get ,v) (local.get ,(== i)))
            #:when (not (hash-has-key? stores v))
            `(array.get $Array ,(storage v) ,idx)]
           [`(call $loop-vector-ref
                   ,(and v `(array.get $Free (local.get ,free) (i32.const ,slot)))
                   (local.get ,(== i)))
            #:when (and (not (hash-has-key? stores free)) (not (eq? free i))
                        (exact-nonnegative-integer? slot))
            ;; The closure's array can be stable while the slot changes.
            ;; Recheck at the read, after any calls in this iteration.
            (define arr (storage v))
            `(if (result (ref eq)) (ref.eq ,v (local.get ,(cached-vector v)))
               (then (array.get $Array ,arr ,idx))
               (else ,node))]
           [`(drop (call $loop-vector-set! (local.get ,v) (local.get ,(== i)) (local.get ,x)))
            #:when (not (hash-has-key? stores v))
            (hash-set! writes v #t)
            `(array.set $Array ,(storage v) ,idx (local.get ,x))]
           [`(call $loop-fx-inc (local.get ,(== i)))
            #:when (not updated?)
            ;; idx < end <= most-positive-fixnum.
            (boxed-index `(i32.add ,idx (i32.const 1)))]
           [`(br ,(== label)) (set! repeats? #t) node]
           [(? pair?) (map rewrite node)]
           [_ node]))
       (define rewritten (map rewrite work))
       (when (or (null? sources) (not repeats?)) (reject))
       (define guards
         (for/list ([v (in-list (reverse sources))])
           (define arr (hash-ref slots v))
           (define src (if (symbol? v) v (cached-vector v)))
           ;; Speculative capture loads must not trap on a skipped path.
           (define preload
             (match v
               [`(array.get $Free ,free ,slot)
                `((br_if $vr.exit (i32.ge_u ,slot (array.len ,free)))
                  (local.set ,src ,v))]
               [_ null]))
           `(,@preload
             ,@(array-guard `(local.get ,src) arr (hash-ref writes v #f) '$vr.exit)
             ,@(if (eq? v length-source) null
                   `((br_if $vr.exit (i32.gt_u ,end (array.len (local.get ,arr)))))))))
       ;; The first increment undoes the wrapping subtraction even at zero.
       ;; Check both the predicted and actual cursor before any user effects.
       `(block $vr.done ,@result
          (block $vr.exit
            ,@bound-guards
            ,@(index-guard i '$vr.i '$vr.exit)
            ,@(append* guards)
            (local.set $vr.i (i32.sub ,idx (i32.const 1)))
            (loop ,label
              (local.set $vr.i (i32.add ,idx (i32.const 1)))
              (br_if $vr.exit (i32.ge_u ,idx ,end))
              (br_if $vr.exit (i32.eqz (ref.eq (local.get ,i) ,(boxed-index idx))))
              ,@prefill ,@(if binding (list binding) null)
              (local.set ,done (global.get $false))
              ,@rewritten
              (br $vr.done)))
          ,loop)]
      [_ #f])))

;; specialize-resumable-ranges : list? -> list?
;;   Only inspect original loops. Leave the generic arms of earlier range
;;   passes alone, and share scratch slots across disjoint loops.
(define (specialize-resumable-ranges fs)
  (define budget 3)
  ;; walk : datum? -> datum?
  ;;   Consume one slot for each successful specialization.
  (define (walk w)
    (cond
      [(or (not (pair? w)) (zero? budget)) w]
      [(and (eq? (car w) 'loop) (pair? (cdr w)) (resumable-range w))
       => (lambda (fast) (set! budget (sub1 budget)) fast)]
      [(and (eq? (car w) 'block)
            (for/or ([child (in-list (cdr w))])
              (and (pair? child) (eq? (car child) 'block) (pair? (cdr child))
                   (memq (cadr child) '($range.slow $stride.slow))))) w]
      [else (map walk w)]))
  (define scratch '((local $vr.i i32) (local $vr.n i32)
                    (local $vr.a (ref $Array)) (local $vr.b (ref $Array))
                    (local $vr.va (ref eq)) (local $vr.vb (ref eq))))
  ;; A strided reduction emits its original loop as a sibling of its
  ;; guard, directly in the function body. Never clone that fallback.
  (define reserved (cons '$range.k (map cadr scratch)))
  (for/list ([f (in-list fs)])
    (cond
      [(or (zero? budget) (not (eq? (car f) 'func))) f]
      [else
       (define-values (head body)
         (splitf-at (cddr f) (lambda (s) (and (pair? s) (memq (car s) '(param local type export result))))))
       (define before budget)
       (define out
         (and (not (for/or ([h (in-list head)])
                     (and (memq (car h) '(param local)) (memq (cadr h) reserved))))
              (map walk body)))
       (if (= before budget) f `(func ,(cadr f) ,@head ,@scratch ,@out))])))

(module+ test
  (require rackunit)
  (test-case "captured vector reads check slot bounds, identity and current contents"
    (define capture '(array.get $Free (local.get $env) (i32.const 5)))
    (define read `(call $loop-vector-ref ,capture (local.get $i)))
    ;; candidate : datum? -> datum?
    ;;   A callback can change the slot before the read.
    (define (candidate effect)
      `(loop $again
         (local.set $done (call $loop-fx-ge (local.get $i) (local.get $n)))
         (if (ref.eq (local.get $done) (global.get $false))
             (then ,effect (drop ,read) (br $again))
             (else (nop)))))
    (define got (resumable-range (candidate '(call $callback))))
    (check-match got
      `(block $vr.done
         (block $vr.exit
           ,_ ...
           (br_if $vr.exit (i32.ge_u (i32.const 5) (array.len (local.get $env))))
           (local.set $vr.va ,(== capture))
           ,_ ...
           (loop $again ,_ ... (call $callback)
             (drop (if (result (ref eq)) (ref.eq ,(== capture) (local.get $vr.va))
                     (then (array.get $Array (local.get $vr.a) (local.get $vr.i)))
                     (else ,(== read))))
             ,_ ...))
         ,_))
    (check-false (resumable-range (candidate '(local.set $env (local.get $other))))))
  (test-case "guarded additions preserve strided reduction recognition and fallback"
    (define loop
      '(loop $again (result (ref eq))
         (local.set $done (call $loop-fx-eq (local.get $k) (local.get $n)))
         (if (result (ref eq)) (ref.eq (local.get $done) (global.get $false))
             (then
              (local.set $next (call $loop-fx-inc (local.get $k)))
              (local.set $idx (call $loop-fx-add (local.get $base) (local.get $k)))
              (local.set $x (call $loop-vector-ref (local.get $a) (local.get $idx)))
              (local.set $y (call $loop-vector-ref (local.get $b) (local.get $k)))
              (local.set $p (call $*/2 (local.get $x) (local.get $y)))
              (local.set $r (call $loop-fx-add (local.get $sum) (local.get $p)))
              (local.set $k (local.get $next))
              (local.set $sum (local.get $r))
              (br $again))
             (else (return (local.get $sum))))))
    (define result
      (reduction `((local.set $k ,(Imm 0))
                   (local.set $sum (struct.new $Flonum (i32.const 0) (f64.const 0.0)))
                   ,loop)
                 '($a $b $n $base)))
    (check-regexp-match #rx"loop [$]range[.]reduce" (format "~s" result))
    (check-equal? (last result) loop))
  (define projections (hasheq '$x 0 '$y 1))
  (define constructors (hasheq '$make 2))
  (define fields
    '((local.set $x1 (call $x (local.get $a)))
      (local.set $x2 (call $x (local.get $b)))
      (local.set $u (call $-/2 (local.get $x1) (local.get $x2)))
      (local.set $y1 (call $y (local.get $a)))
      (local.set $y2 (call $y (local.get $b)))
      (local.set $v (call $+/2 (local.get $y1) (local.get $y2)))))
  ;; summary : list? datum? -> (or/c #f natural? list?)
  ;;   Exercise producer and dot proofs with the same component expressions.
  (define (summary steps result)
    (component-summary (append steps (list result)) '$a '$b projections constructors))
  (define make-point '(return_call $make (local.get $u) (local.get $v)))
  (check-equal? (summary fields make-point) '(f64.sub f64.add))
  (check-false (summary fields '(return_call $make (local.get $v) (local.get $u))))
  (check-false (summary fields '(return_call $+/2 (local.get $u) (local.get $v))))
  (check-false (summary (cons '(drop (call $effect)) fields) make-point))
  (check-false (summary (append (take fields 3) (take fields 3)) make-point))
  (check-false (summary (list-set fields 1 '(local.set $x2 (call $y (local.get $b)))) make-point))
  (check-false (summary (list-set fields 5 '(local.set $v (call $-/2 (local.get $y2) (local.get $y1))))
                        make-point))
  ;; width : symbol? symbol? -> (or/c #f natural?)
  ;;   Require the same argument order in the constructor and backing array.
  (define (width x y)
    (constructor-width
     `(func $make (param $a (ref eq)) (param $b (ref eq)) (result (ref eq))
            (return (struct.new $Vector (i32.const 0) (i32.const 0)
                                (array.new_fixed $Array 2 (local.get ,x) (local.get ,y)))))))
  (check-equal? (width '$a '$b) 2)
  (check-false (width '$b '$a))

  ;; candidate : list? -> (or/c #f list?)
  ;;   Check scope, identity and budget limits independently of ANF naming.
  (define (candidate suffix)
    (scalarize-vector
     '($a $b $k)
     (append '((local.set $tmp (call $offset (local.get $a) (local.get $b)))
               (local.set $d (call $dot (local.get $tmp) (local.get $tmp))))
             suffix)
     (hasheq '$offset '(f64.sub f64.sub)) (hasheq '$dot 2) gensym))
  (define compute '(local.set $r (call $+/2 (local.get $k) (local.get $d))))
  (define finish '(return (local.get $r)))
  ;; branches : list? list? -> list?
  ;;   Use the same source local in two mutually exclusive branches.
  (define (branches yes no)
    `((local.set $t (call $positive? (local.get $d)))
      (if (result (ref eq)) (ref.eq (local.get $t) (global.get $false))
          (then ,@no) (else ,@yes))))
  (define both (list compute finish))
  (check-not-false (candidate (branches both both)))
  (check-false (candidate (branches both (list finish))))
  (check-false (candidate (branches (list finish) both)))
  (check-false (candidate '((return (local.get $k)))))
  (check-false (candidate `((local.set $r (local.get $k)) ,finish)))
  (check-false (candidate `(,compute ,compute ,finish)))
  (check-false (candidate `((local.set $x (block $anf-rhs-region (result (ref eq))
                                                 ,compute (call $sqrt (local.get $r))))
                            ,finish)))
  (check-false (candidate
                (append (for/list ([i (in-range 4)])
                          `(local.set ,(gensym) (call $dot (local.get $tmp) (local.get $a))))
                        '((return (local.get $d)))))))

(module+ test
  (test-case "descending pass rejects stale induction and storage proofs"
    ;; candidate : list? -> (or/c #f list?)
    ;;   Insert assignments between the unit step and parallel update.
    (define (candidate extra)
      (range-pass
       `((local.set $tmp ,(Undefined))) '$test '$i #f
       `((local.set $x (call $loop-vector-ref (local.get $src) (local.get $i)))
         (drop (call $loop-vector-set! (local.get $dst) (local.get $i) (local.get $x)))
         (local.set $tmp (call $loop-fx-dec (local.get $i)))
         ,@extra
         (local.set $next (local.get $tmp))
         (local.set $i (local.get $next)))))
    (check-not-false (candidate null))
    (for ([x '($src $dst $i $tmp)])
      (check-false (candidate `((local.set ,x (local.get $x))))))
    (check-false (candidate '((local.set $tmp (call $step (local.tee $i (local.get $x)))))))))

(module+ test
  (test-case "range proof rejects stale upper bounds, vector aliases and steps"
    ;; candidate : list? -> (or/c #f list?)
    ;;   Copy the upper bound before the test and the step before the back edge.
    (define (candidate extra)
      (range-loop
       `(loop $again (result (ref eq))
          (local.set $limit (local.get $n))
          (local.set $done (call $loop-fx-eq (local.get $i) (local.get $limit)))
          (if (result (ref eq)) (ref.eq (local.get $done) (global.get $false))
              (then (local.set $x (call $loop-vector-ref (local.get $a) (local.get $i)))
                    (drop (call $loop-vector-set! (local.get $a) (local.get $i) (local.get $x)))
                    (local.set $step (call $loop-fx-inc (local.get $i)))
                    ,@extra
                    (local.set $next (local.get $step))
                    (local.set $i (local.get $next))
                    (br $again))
              (else (return (local.get $i)))))
       '((result (ref eq)))))
    (check-not-false (candidate null))
    (for ([x '($i $n $a $step)])
      (check-false (candidate `((local.set ,x (local.get $x))))))))

(module+ test
  (test-case "inward steps must update both indices from distinct unit steps"
    ;; candidate : symbol? symbol? -> (or/c #f list?)
    ;;   Vary the proof for the second induction variable.
    (define (candidate op source)
      (range-pass null '$done '$i '$j
                  `((local.set $x (call $loop-vector-ref (local.get $v) (local.get $i)))
                    (drop (call $loop-vector-set! (local.get $v) (local.get $j) (local.get $x)))
                    (local.set $a (call $loop-fx-inc (local.get $i)))
                    (local.set $b (call ,op (local.get $j)))
                    (local.set $i (local.get $a))
                    (local.set $j (local.get ,source)))
                  #t))
    (check-not-false (candidate '$loop-fx-dec '$b))
    (check-false (candidate '$loop-fx-inc '$b))
    (check-false (candidate '$loop-fx-dec '$a))
    (check-false (candidate '$loop-fx-dec '$i))))

(module+ test
  (test-case "conditional work cannot invalidate the range proof or bypass the update"
    ;; candidate : datum? -> (or/c #f list?)
    ;;   Place the conditional after the unit step so its writes must kill facts.
    (define (candidate effect)
      (range-pass null '$done '$i '$n
                  `((local.set $x (call $loop-vector-ref (local.get $v) (local.get $i)))
                    (drop (call $loop-vector-set! (local.get $v) (local.get $i) (local.get $x)))
                    (local.set $next (call $loop-fx-inc (local.get $i)))
                    (if (ref.eq (local.get $x) (global.get $false))
                        (then (drop (global.get $void)))
                        (else (block ,effect)))
                    (local.set $i (local.get $next)))))
    (check-not-false (candidate '(local.set $scratch (local.get $x))))
    (for ([x '($i $n $v $next)])
      (check-false (candidate `(local.set ,x (local.get $x)))))
    (check-false (candidate '(br $again)))
    (check-false (candidate '(drop (local.tee $next (local.get $i)))))))
