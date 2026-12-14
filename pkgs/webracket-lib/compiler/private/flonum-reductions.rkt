#lang racket/base

(require racket/list racket/match "wasm-utils.rkt" "captured-flonums.rkt"
         (only-in "immediates.rkt" fixnum-shift))
(provide specialize-flonum-reduction)

(define operations
  (hasheq '$loop-fl-add 'f64.add '$loop-fl-sub 'f64.sub '$loop-fl-mul 'f64.mul
          '$+/2 'f64.add '$-/2 'f64.sub '$*/2 'f64.mul))

;; sequence : list? -> list?
;;   Expose straight-line ANF statements without crossing a branch or RHS.
(define (sequence forms)
  (let flatten ([xs forms] [tail null])
    (match xs
      ['() tail]
      [(cons `(block (result (ref eq)) ,body ...) rest) (flatten body (flatten rest tail))]
      [(cons `(block ,(? pair? x) ,body ...) rest) (flatten (cons x body) (flatten rest tail))]
      [(cons x rest) (cons x (flatten rest tail))])))

;; specialize-flonum-reduction : datum? hash? -> datum?
;;   Recognize a bounded positive induction variable and one fresh numeric
;;   accumulator. Validate the entire loop before duplicating any operations.
(define (specialize-flonum-reduction f leaves)
  (let/ec miss
    ;; reject : -> none/c
    ;;   Keep unknown effects, escaping values and unproved back edges boxed.
    (define (reject) (miss f))
    (match-define (list header forms a b)
      (match f
        [(list* 'func name `(param ,a (ref eq)) `(param ,b (ref eq)) '(result (ref eq)) body)
         (define-values (locals forms) (splitf-at body (lambda (x) (eq? (car x) 'local))))
         (when (> (length locals) 48) (reject))
         (list (take f (+ 5 (length locals))) forms a b)]
        [_ (reject)]))
    (define assigned (make-hasheq (list (cons a #t) (cons b #t))))
    ;; reserve : symbol? -> void?
    ;;   Make every temporary single-assignment apart from the two loop slots.
    (define (reserve x)
      (when (hash-has-key? assigned x) (reject))
      (hash-set! assigned x #t))
    ;; skip : list? -> list?
    ;;   Ignore only preinitializations of slots not live at this point.
    (define (skip xs)
      (dropf xs
             (lambda (x)
               (match x
                 [`(local.set ,id ,(or (== (Undefined)) '(global.get $false) '(global.get $dummy-closure)))
                  (when (hash-has-key? assigned id) (reject))
                  #t]
                 [_ #f]))))
    (match-define (list init i first acc seed label loop-body)
      (match (skip (sequence forms))
        [(list init ... `(local.set ,i (ref.i31 (i32.const ,tag))) `(local.set ,acc ,seed)
               `(loop ,label (result (ref eq)) ,body ...))
         (unless (and (exact-positive-integer? tag) (even? tag)) (reject))
         (list init i (arithmetic-shift tag (- fixnum-shift)) acc seed label body)]
        [_ (reject)]))
    (define raw (make-hasheq))
    (define slots null)
    (define target #f)
    (define callback #f)
    (define limit #f)
    (define calls 0)
    (define fuel 24)
    ;; local : symbol? -> symbol?
    ;;   Use separate names for raw temporaries and the untouched boxed path.
    (define (local id) (string->symbol (format "$reduce.~a" id)))
    ;; number : datum? -> datum?
    ;;   Read an already proven flonum. Never coerce an exact callback argument.
    (define (number x)
      (match x
        [`(local.get ,id) (hash-ref raw id reject)]
        [`(struct.new $Flonum (i32.const 0) ,(and v (list 'f64.const _))) v]
        [_ (reject)]))
    ;; value : datum? boolean? -> datum?
    ;;   The induction variable is strictly positive in the loop, so multiplying
    ;;   a flonum by it cannot produce Racket's special exact zero result.
    (define (value x inside?)
      (match x
        [`(call $literal-flonum-div ,(and v (list 'f64.const _)) (local.get ,n))
         (when (or inside? (not (memq n (list a b))) (and limit (not (eq? limit n)))) (reject))
         (set! limit n)
         `(f64.div ,v (f64.convert_i32_s (local.get $reduce.limit)))]
        [`(call ,op ,x ,y)
         (define instr (hash-ref operations op reject))
         (define index `(local.get ,i))
         (define converted '(f64.convert_i32_s (local.get $reduce.index)))
         (cond
           [(and inside? (equal? x index)) `(,instr ,converted ,(number y))]
           [(and inside? (equal? y index)) `(,instr ,(number x) ,converted)]
           [else `(,instr ,(number x) ,(number y))])]
        [`(block $anf-rhs-region (result (ref eq)) ,xs ...)
         #:when inside?
         (match (skip (sequence xs))
           [(list `(local.set ,flag (call $odd? (local.get ,(== i))))
                  `(if (result (ref eq)) (ref.eq (local.get ,flag) (global.get $false))
                       (then ,even) (else ,odd)))
            (reserve flag)
            `(select ,(number odd) ,(number even) (i32.and (local.get $reduce.index) (i32.const 1)))]
           [_ (reject)])]
        [_ (number x)]))
    ;; bind : symbol? datum? -> datum?
    ;;   Compute each value once, even if later arithmetic reads it repeatedly.
    (define (bind id rhs)
      (reserve id)
      (set! slots (cons `(local ,(local id) f64) slots))
      (hash-set! raw id `(local.get ,(local id)))
      `(local.set ,(local id) ,rhs))
    ;; application : symbol? symbol? symbol? datum? -> datum?
    ;;   Both checked and already resolved applications must use the same
    ;;   direct target and unchanged closure parameter throughout the reduction.
    (define (application fn callee dst arg)
      (define plan (hash-ref leaves callee reject))
      (unless (and (memq fn (list a b)) (or (not callback) (eq? callback fn))
                   (or (not target) (eq? plan target)))
        (reject))
      (set! callback fn)
      (set! target plan)
      (set! calls (add1 calls))
      (when (> calls 4) (reject))
      (bind dst `(call ,(leaf-name plan)
                   ,@(for/list ([field (leaf-fields plan)]) `(local.get ,(local field)))
                   ,(number arg))))
    ;; translate : list? boolean? -> list?
    ;;   Consume the complete checked application sequence. Its direct call
    ;;   supplies the target proof. A matching layout alone is insufficient.
    (define (translate xs inside?)
      (let walk ([xs xs])
        (set! fuel (sub1 fuel))
        (when (negative? fuel) (reject))
        (match xs
          ['() null]
          [(list* `(local.set ,r (local.get ,fn))
                  `(if (i32.eqz (ref.test (ref $Procedure) (local.get ,r)))
                       (then (call $raise-application-not-procedure (local.get ,r)) (unreachable)))
                  `(local.set ,p (ref.cast (ref $Procedure) (local.get ,r)))
                  `(local.set ,dst (call ,callee (ref.cast (ref $Closure) (local.get ,p)) ,arg))
                  rest)
           (reserve r)
           (reserve p)
           (cons (application fn callee dst arg) (walk rest))]
          [(cons `(local.set ,dst (call ,callee (ref.cast (ref $Closure) (local.get ,fn)) ,arg)) rest)
           (cons (application fn callee dst arg) (walk rest))]
          [(cons `(local.set ,id ,rhs) rest)
           (cons (bind id (value rhs inside?)) (walk rest))]
          [_ (reject)])))
    (define start (translate init #f))
    (reserve i)
    (define initial (bind acc (number seed)))
    (match-define (list n flag inner)
      (match (skip (sequence loop-body))
        [(list `(local.set ,flag (call ,(or '$loop-fx-eq '$=/2) (local.get ,(== i)) (local.get ,n)))
               `(if (result (ref eq)) (ref.eq (local.get ,flag) (global.get $false))
                    (then ,body ...) (else (return (local.get ,(== acc))))))
         (unless (and (memq n (list a b)) (or (not limit) (eq? limit n))) (reject))
         (list n flag (sequence body))]
        [_ (reject)]))
    (reserve flag)
    (define before calls)
    (match-define (list steps next)
      (match inner
        [(list steps ... `(local.set ,ni (local.get ,inc)) `(local.set ,ns ,next)
               `(local.set ,(== i) (local.get ,ni)) `(local.set ,(== acc) (local.get ,ns))
               `(br ,(== label)))
         (reserve ni)
         (reserve ns)
         (reserve inc)
         (define increment `(local.set ,inc (call $loop-fx-inc (local.get ,i))))
         (unless (member increment steps) (reject))
         (list (remove increment steps) next)]
        [_ (reject)]))
    (define body (translate steps #t))
    (unless (and (> calls before) (not (eq? n callback))) (reject))
    (define obj `(local.get ,callback))
    (define fields (map local (leaf-fields target)))
    (define slow '$reduce.slow)
    `(,@header
      (local $reduce.limit i32) (local $reduce.index i32)
      ,@(for/list ([field fields]) `(local ,field f64))
      ,@(reverse slots)
      (block ,slow
        (br_if ,slow (i32.eqz (ref.test (ref i31) (local.get ,n))))
        (local.set $reduce.limit (i31.get_s (ref.cast (ref i31) (local.get ,n))))
        (br_if ,slow (i32.and (local.get $reduce.limit) (i32.const 1)))
        (local.set $reduce.limit (i32.shr_s (local.get $reduce.limit) (i32.const ,fixnum-shift)))
        (br_if ,slow (i32.lt_s (local.get $reduce.limit) (i32.const ,first)))
        ,@(capture-guards target obj slow)
        ,@(for/list ([field fields] [ref (capture-refs target obj)])
            `(local.set ,field ,(flonum-payload ref)))
        ,@start
        (local.set $reduce.index (i32.const ,first))
        ,initial
        (loop $reduce.loop
          (if (i32.eq (local.get $reduce.index) (local.get $reduce.limit))
              (then (return (struct.new $Flonum (i32.const 0) ,(number `(local.get ,acc))))))
          ,@body
          (local.set ,(local acc) ,(number next))
          (local.set $reduce.index (i32.add (local.get $reduce.index) (i32.const 1)))
          (br $reduce.loop)))
      ,@forms)))
