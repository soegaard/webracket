#lang racket/base

(require racket/list racket/match "wasm-utils.rkt")
(provide compress-pending-calls)

;; simple? : datum? -> boolean?
;;   Only read already evaluated arguments. In particular a saved operand
;;   must not invoke code or look up a mutable global on return.
(define (simple? v)
  (match v
    [`(local.get ,(? symbol?)) #t]
    [`(ref.i31 (i32.const ,_)) #t]
    [_ #f]))

;; single? : datum? -> boolean?
;;   Admit only single-valued operations without callbacks or dynamic control.
(define (single? v)
  (match v
    [`(call ,(or '$zero? '$add1 '$sub1) ,a) (simple? a)]
    [`(call ,(or '$+/2 '$-/2 '$*/2 '$=/2 '$</2 '$<=/2 '$>/2 '$>=/2) ,a ,b)
     (and (simple? a) (simple? b))]
    [_ (simple? v)]))

;; inline-zero-comparison : datum? -> datum?
;;   Inline numeric equality with exact zero only for a stable local. Other
;;   immediates and all heap values still need the original numeric operation.
(define (inline-zero-comparison rhs)
  (match rhs
    [(or `(call $=/2 (local.get ,v) ,(== (Imm 0)))
         `(call $=/2 ,(== (Imm 0)) (local.get ,v)))
     (define x `(local.get ,v))
     `(block $done (result (ref eq))
        (block $slow
          (br_if $slow (i32.eqz (ref.test (ref i31) ,x)))
          (br_if $slow (i32.and (i31.get_s (ref.cast (ref i31) ,x)) (i32.const 1)))
          (br $done (select (result (ref eq)) ,(Imm #t) ,(Imm #f) (ref.eq ,x ,(Imm 0)))))
        ,rhs)]
    [_ rhs]))

;; compress-pending-calls : datum? -> (or/c #f datum?)
;;   For one nested self-call followed by f(saved, result), represent a
;;   run of identical pending calls with one argument and an unsigned count.
;;   A different saved value or a saturated count opens an ordinary frame.
(define (compress-pending-calls f)
  (let/ec reject
    ;; decline : -> none/c
    ;;   Keep the original function if any exit cannot resume pending work.
    (define (decline) (reject #f))
    (match f
      [`(func ,name (type $BinaryClosureCode)
              (param ,env (ref $Closure)) (param ,x (ref eq)) (param ,y (ref eq))
              (result (ref eq)) ,prelude ... ,body)
       (define-values (decls init)
         (splitf-at prelude (lambda (item) (eq? (car item) 'local))))
       (define locals (make-hasheq))
       (for ([decl (in-list decls)])
         (match decl
           [`(local ,v (ref eq)) (hash-set! locals v #t)]
           [_ (decline)]))
       (for ([v '($pending-key $pending-count)])
         (when (or (memq v (list env x y)) (hash-has-key? locals v)) (decline)))
       ;; Repeat the prologue on every transfer. All other locals are
       ;; non-defaultable, so Wasm already requires dominating assignments.
       (for ([w (in-list init)])
         (match w
           [`(local.set ,v ,(== (Undefined))) #:when (hash-has-key? locals v) (void)]
           [_ (decline)]))
       (define found? #f)
       ;; again : datum? datum? -> list?
       ;;   Reject moves that would overwrite a source before its last read.
       (define (again a b)
         (unless (and (simple? a) (simple? b)) (decline))
         (define same? (equal? a `(local.get ,x)))
         (when (and (not same?) (equal? b `(local.get ,x))) (decline))
         `(,@(if same? '() `((local.set ,x ,a)))
           (local.set ,y ,b)
           (br $pending-loop)))
       ;; lower : datum? -> datum?
       ;;   Turn terminal results into values for the common resumption point.
       ;;   Match the complete tail grammar so no return can bypass the count.
       (define (lower w)
         (match w
           [`(block (result (ref eq))
               (block (local.set ,r (call ,(== name) (local.get ,(== env)) ,a ,b)))
               (return_call ,(== name) (local.get ,(== env)) ,key (local.get ,r)))
            (when (or found? (not (hash-has-key? locals r))
                      (not (simple? key)) (equal? key `(local.get ,r)))
              (decline))
            (set! found? #t)
            `(block (result (ref eq))
               (if (i32.and (i32.ne (local.get $pending-count) (i32.const -1))
                            (i32.or (i32.eqz (local.get $pending-count))
                                    (ref.eq (local.get $pending-key) ,key)))
                   (then
                    (local.set $pending-key ,key)
                    (local.set $pending-count (i32.add (local.get $pending-count) (i32.const 1)))
                    ,@(again a b)))
               (local.set ,r (call ,name (local.get ,env) ,a ,b))
               ,@(again key `(local.get ,r)))]
           [`(block (result (ref eq)) (block (local.set ,v ,rhs)) ,next)
            (unless (and (hash-has-key? locals v) (single? rhs)) (decline))
            `(block (result (ref eq))
               (block (local.set ,v ,(inline-zero-comparison rhs)))
               ,(lower next))]
           [`(block (result (ref eq)) ,next) (lower next)]
           [`(if (result (ref eq)) (ref.eq ,v (global.get $false)) (then ,yes) (else ,no))
            (unless (simple? v) (decline))
            `(if (result (ref eq)) (ref.eq ,v (global.get $false))
                 (then ,(lower yes)) (else ,(lower no)))]
           [`(return_call ,(== name) (local.get ,(== env)) ,a ,b)
            `(block (result (ref eq)) ,@(again a b))]
           [`(return_call ,op ,args ...)
            (define value `(call ,op ,@args))
            (unless (single? value) (decline))
            value]
           [`(return ,v) #:when (single? v) v]
           [_ (decline)]))
       (define result (lower body))
       (and found?
            `(func ,name (type $BinaryClosureCode)
                   (param ,env (ref $Closure)) (param ,x (ref eq)) (param ,y (ref eq))
                   (result (ref eq)) ,@decls
                   (local $pending-key (ref eq)) (local $pending-count i32)
                   (local.set $pending-key (local.get ,x))
                   (loop $pending-loop (result (ref eq))
                     ,@init
                     (local.set ,y ,result)
                     (if (i32.eqz (local.get $pending-count)) (then (return (local.get ,y))))
                     (local.set $pending-count (i32.sub (local.get $pending-count) (i32.const 1)))
                     (local.set ,x (local.get $pending-key))
                     (br $pending-loop))))]
      [_ #f])))
