#lang racket/base

(require racket/match "wasm-utils.rkt" "bounded-induction.rkt"
         (only-in "parameters.rkt" current-debug-allocations? current-debug-procedures?)
         (only-in "immediates.rkt" fixnum-mask fixnum-shift most-negative-fixnum most-positive-fixnum))
(provide specialize-fixnum-loop)

(define comparisons
  (hasheq '$=/2 'i32.eq '$</2 'i32.lt_s '$<=/2 'i32.le_s '$>/2 'i32.gt_s '$>=/2 'i32.ge_s))

;; Defer allocating Wasm locals until the entire loop passes validation.
(struct raw (name type))
(define wide (raw 'product 'i64))

;; Bounds hold only on the current path through one iteration. Even
;; literal-seeded loop variables start each iteration with the full range.
(struct interval (lo hi))
(struct comparison (op left right))
(define full (interval most-negative-fixnum most-positive-fixnum))

;; bounds : hash? datum? -> interval?
;;   Look up an unboxed operand after the entry guards.
(define (bounds facts v)
  (match v
    [`(i32.const ,n) (interval n n)]
    [`(local.get ,x) (hash-ref facts x full)]))

;; refine : hash? comparison? boolean? -> hash?
;;   Intersect the counter and limit ranges on one arm. In particular,
;;   i < limit implies that incrementing i cannot overflow, for any limit.
(define (refine facts test true?)
  (match-define (comparison op a b) test)
  (match-define (interval al ah) (bounds facts a))
  (match-define (interval bl bh) (bounds facts b))
  ;; restrict : hash? datum? integer? integer? -> hash?
  ;;   Ignore impossible arms and constants, which need no further proof.
  (define (restrict env v lo hi)
    (if (and (eq? (car v) 'local.get) (<= lo hi))
        (hash-set env (cadr v) (interval lo hi))
        env))
  (define relation
    (if true? op
        (case op
          [($</2) '$>=/2] [($<=/2) '$>/2] [($>/2) '$<=/2] [($>=/2) '$</2]
          [else #f])))
  (case relation
    [($</2 $<=/2)
     (define gap (if (eq? relation '$</2) 1 0))
     (restrict (restrict facts a al (min ah (- bh gap))) b (max bl (+ al gap)) bh)]
    [($>/2 $>=/2)
     (define gap (if (eq? relation '$>/2) 1 0))
     (restrict (restrict facts b bl (min bh (- ah gap))) a (max al (+ bl gap)) ah)]
    [($=/2)
     (define lo (max al bl))
     (define hi (min ah bh))
     (restrict (restrict facts a lo hi) b lo hi)]
    [else facts]))

;; arithmetic-range : symbol? interval? interval? -> interval?
;;   Use exact host arithmetic on two bounded operands, without widening loops.
(define (arithmetic-range op left right)
  (match-define (interval al ah) left)
  (match-define (interval bl bh) right)
  (case op
    [($+/2) (interval (+ al bl) (+ ah bh))]
    [($-/2) (interval (- al bh) (- ah bl))]
    [($*/2)
     (define products (list (* al bl) (* al bh) (* ah bl) (* ah bh)))
     (interval (apply min products) (apply max products))]))

;; specialize-fixnum-loop : datum? list? procedure? procedure? -> (or/c datum? #f)
;;   Version small pure tail loops. A failed operation resumes the original
;;   iteration with all its parameters intact. No effects can be replayed.
(define (specialize-fixnum-loop loop initial private-locals fresh)
  (let/ec decline
    ;; reject : -> none/c
    ;;   Leave the existing numeric optimizations in charge of this loop.
    (define (reject) (decline #f))
    (unless (and (<= 1 (length initial) 4)
                 (not (current-debug-procedures?)) (not (current-debug-allocations?)))
      (reject))
    (define-values (label prefills body)
      (match loop
        [`(loop ,label (result (ref eq)) ,prefills ... ,body)
         (values label prefills body)]
        [_ (reject)]))
    (define params
      (for/hasheq ([init (in-list initial)])
        (match init
          [`(local.set ,x (local.get ,_)) (values x #f)]
          [`(local.set ,x ,v) (values x (or (fixnum-literal v) (reject)))]
          [_ (reject)])))
    (define private (private-locals))
    (when (> (hash-count private) 20) (reject))
    (for ([form (in-list prefills)])
      (match form
        [`(local.set ,x ,(== (Undefined))) (unless (hash-has-key? private x) (reject))]
        [_ (reject)]))

    (define slots (make-hasheq))
    (define invariants '())
    (define defined (hasheq))
    (define facts (hasheq))
    (define recovery? #f)
    (define committing? #f)
    (define operations 0)
    (define jumps 0)
    (define budget 64)
    ;; slot : symbol? -> raw?
    ;;   Share one unboxed i32 per source local.
    (define (slot x) (hash-ref! slots x (lambda () (raw x 'i32))))
    ;; operand : datum? -> datum?
    ;;   Only read dominating numeric temporaries or guarded inputs.
    (define (operand v)
      (match v
        [`(local.get ,x)
         (cond
           [(hash-has-key? private x)
            (unless (eq? (hash-ref defined x #f) 'number) (reject))]
           [(or (hash-has-key? params x) (hash-has-key? slots x)) (void)]
           [else
            (when (>= (length invariants) 3) (reject))
            (set! invariants (cons x invariants))])
         `(local.get ,(slot x))]
        [_ `(i32.const ,(or (fixnum-literal v) (reject)))]))
    ;; box : datum? -> datum?
    ;;   Every value reaching a return or recovery point fits a tagged fixnum.
    (define (box v) `(ref.i31 (i32.shl ,v (i32.const ,fixnum-shift))))

    ;; arithmetic : raw? symbol? datum? datum? -> datum?
    ;;   Two signed 30-bit operands fit an i32 sum or difference. Multiply
    ;;   in i64 and check the full product before narrowing it.
    (define (arithmetic dst op a b)
      (set! operations (add1 operations))
      (when (> operations 6) (reject))
      (define bias (- most-negative-fixnum))
      (define width (- most-positive-fixnum most-negative-fixnum))
      (define result (arithmetic-range op (bounds facts a) (bounds facts b)))
      (define safe?
        (<= most-negative-fixnum (interval-lo result) (interval-hi result) most-positive-fixnum))
      (unless safe? (set! recovery? #t))
      (when safe? (set! facts (hash-set facts dst result)))
      (cond
        [safe?
         (define instr (case op [($+/2) 'i32.add] [($-/2) 'i32.sub] [($*/2) 'i32.mul]))
         `(local.set ,dst (,instr ,a ,b))]
        [(eq? op '$*/2)
         `(block
            (local.set ,wide (i64.mul (i64.extend_i32_s ,a) (i64.extend_i32_s ,b)))
            (br_if $fx.recover
              (i64.gt_u (i64.add (local.get ,wide) (i64.const ,bias)) (i64.const ,width)))
            (local.set ,dst (i32.wrap_i64 (local.get ,wide))))]
        [else
         `(block
            (local.set ,dst (,(if (eq? op '$+/2) 'i32.add 'i32.sub) ,a ,b))
            (br_if $fx.recover
              (i32.gt_u (i32.add (local.get ,dst) (i32.const ,bias)) (i32.const ,width))))]))

    ;; store : symbol? datum? -> datum?
    ;;   ANF computes every next value in a private temporary before copying
    ;;   it into a parameter. Reject any further computation after that point.
    (define (store x rhs)
      (define dst (slot x))
      (cond
        [(hash-has-key? params x)
         (set! committing? #t)
         `(local.set ,dst ,(operand rhs))]
        [else
         (unless (and (not committing?) (hash-has-key? private x)
                      (not (hash-has-key? defined x))) (reject))
         (define kind 'number)
         (define binary
           (match rhs
             [`(call $add1 ,v) `(call $+/2 ,v ,(Imm 1))]
             [`(call $sub1 ,v) `(call $-/2 ,v ,(Imm 1))]
             [`(call $zero? ,v) `(call $=/2 ,v ,(Imm 0))]
             [_ rhs]))
         (define code
           (match binary
             [`(call ,op ,a ,b)
              (define left (operand a))
              (define right (operand b))
              (cond
                [(hash-ref comparisons op #f)
                 => (lambda (instr)
                      (set! kind (comparison op left right))
                      `(local.set ,dst (,instr ,left ,right)))]
                [(memq op '($+/2 $-/2 $*/2)) (arithmetic dst op left right)]
                [else (reject)])]
             [_
              (define value (operand rhs))
              (set! facts (hash-set facts dst (bounds facts value)))
              `(local.set ,dst ,value)]))
         (set! defined (hash-set defined x kind))
         code]))

    ;; arm : datum? comparison? boolean? -> datum?
    ;;   Keep branch-local definitions and the final parameter stores local.
    (define (arm form test true?)
      (define before defined)
      (define outer facts)
      (set! facts (refine facts test true?))
      (begin0 (walk form #t)
        (set! facts outer)
        (set! defined before)
        (set! committing? #f)))
    ;; walk : datum? boolean? -> datum?
    ;;   Require every path to end in a return or a jump to this loop.
    (define (walk form tail?)
      (set! budget (sub1 budget))
      (when (negative? budget) (reject))
      (match form
        [`(block ,forms ...)
         (define n (length forms))
         (when (zero? n) (reject))
         (cons 'block
               (for/list ([f (in-list forms)] [i (in-naturals 1)])
                 (walk f (and tail? (= i n)))))]
        ['(result (ref eq)) #:when (not tail?) '(nop)]
        [`(local.set ,x ,rhs) #:when (not tail?) (store x rhs)]
        [`(if ,results ... (ref.eq (local.get ,x) (global.get $false)) (then ,a) (else ,b))
         (define test (hash-ref defined x #f))
         (unless (and tail? (not committing?) (comparison? test)
                      (or (null? results) (equal? results '((result (ref eq)))))) (reject))
         `(if (local.get ,(slot x)) (then ,(arm b test #t)) (else ,(arm a test #f)))]
        [`(br ,(== label)) #:when (and tail? committing?)
         (set! jumps (add1 jumps))
         form]
        [`(return ,arg) #:when (and tail? (not committing?)) `(return ,(box (operand arg)))]
        [_ (reject)]))
    (define fast (walk body #t))
    (unless (and (positive? jumps) (>= operations 2)) (reject))

    ;; entry : symbol? -> datum?
    ;;   Check both the reference type and low tag bit before decoding.
    (define (entry x)
      (define dst (slot x))
      (cond
        [(hash-ref params x #f) => (lambda (k) `(local.set ,dst (i32.const ,k)))]
        [else
         `(block
            (br_if $fx.slow (i32.eqz (ref.test (ref i31) (local.get ,x))))
            (local.set ,dst (i31.get_s (ref.cast (ref i31) (local.get ,x))))
            (br_if $fx.slow (i32.and (local.get ,dst) (i32.const ,fixnum-mask)))
            (local.set ,dst (i32.shr_s (local.get ,dst) (i32.const ,fixnum-shift))))]))
    (define names (make-hasheq))
    ;; allocate : datum? -> datum?
    ;;   Resolve placeholders in stable instruction order.
    (define (allocate w)
      (cond
        [(raw? w) (hash-ref! names w (lambda () (fresh (raw-type w))))]
        [(pair? w) (map allocate w)]
        [else w]))
    (define keys (map cadr initial))
    (define hot `(loop ,label ,fast))
    (define guarded
      `(block $fx.slow
         ,@(map entry (append keys invariants))
         ,@(if recovery?
               `((block $fx.recover ,hot)
                 ,@(for/list ([x (in-list keys)])
                     `(local.set ,x ,(box `(local.get ,(slot x))))))
               (list hot))))
    `(block (result (ref eq)) ,(allocate guarded) ,loop)))
