#lang racket/base

(require racket/list racket/match "wasm-utils.rkt")
(provide analyze-flonum-recurrence (struct-out recurrence) emit-flonum-recurrence)

;; The test selects the base case. Each step binds one fresh f64 in source
;; order. A self application uses the same representation as its argument.
(struct recurrence (argument test base steps result) #:transparent)

(define comparisons
  (hasheq '$</2 'f64.lt '$<=/2 'f64.le '$=/2 'f64.eq '$>/2 'f64.gt '$>=/2 'f64.ge))
(define arithmetic
  (hasheq '$+/2 'f64.add '$-/2 'f64.sub '$*/2 'f64.mul))

;; analyze-flonum-recurrence : datum? -> (or/c recurrence? #f)
;;   Prove closure under flonum inputs by induction on returning calls.
;;   Only the base may return the original argument. The recursive arm must
;;   finish with fresh arithmetic, so its result can be boxed at the boundary.
(define (analyze-flonum-recurrence f)
  (let/ec reject
    ;; decline : -> none/c
    ;;   Leave unrecognized instructions and mixed representations boxed.
    (define (decline) (reject #f))
    (match f
      [`(func ,name (type $UnaryClosureCode)
              (param ,env (ref $Closure)) (param ,arg (ref eq)) (result (ref eq))
              ,prelude ...
              (block (result (ref eq))
                (block (local.set ,flag (call ,cmp ,left ,right)))
                (if (result (ref eq)) (ref.eq (local.get ,condition) (global.get $false))
                    (then ,no) (else ,yes))))
       (unless (and (eq? flag condition) (hash-has-key? comparisons cmp)) (decline))
       ;; Bound both the number of declarations and the duplicated code.
       (define locals (make-hasheq))
       (define budget 24)
       (for ([item (in-list prelude)])
         (match item
           [`(local ,x (ref eq))
            (when (or (eq? x arg) (eq? x env) (> (hash-count locals) budget)) (decline))
            (hash-set! locals x 'unused)]
           [`(local.set ,x ,(== (Undefined)))
            (unless (hash-has-key? locals x) (decline))]
           [_ (decline)]))
       (unless (hash-has-key? locals flag) (decline))
       (hash-set! locals flag 'boolean)

       ;; operand : datum? -> datum?
       ;;   Require a literal, the guarded parameter or a dominating definition.
       (define (operand x)
         (match x
           [`(struct.new $Flonum (i32.const 0) ,(and v (list 'f64.const _))) v]
           [`(local.get ,v)
            (unless (or (eq? v arg) (eq? (hash-ref locals v #f) 'f64)) (decline))
            x]
           [_ (decline)]))
       (define test `(,(hash-ref comparisons cmp) ,(operand left) ,(operand right)))
       (define-values (base-test base body)
         (match* (yes no)
           [(`(return ,x) _) (values test (operand x) no)]
           [(_ `(return ,x)) (values `(i32.eqz ,test) (operand x) yes)]
           [(_ _) (decline)]))

       ;; binary : symbol? datum? datum? -> datum?
       ;;   Both arguments must be inexact, including for multiplication by zero.
       (define (binary op a b)
         `(,(hash-ref arithmetic op decline) ,(operand a) ,(operand b)))
       (define recursive? #f)
       (let walk ([w body] [steps '()] [remaining budget])
         (match w
           [`(block (result (ref eq)) (block (local.set ,x ,rhs)) ,next)
            (unless (and (positive? remaining) (eq? (hash-ref locals x #f) 'unused))
              (decline))
            (define value
              (match rhs
                [`(call ,(== name) (local.get ,(== env)) ,a)
                 (set! recursive? #t)
                 `(self ,(operand a))]
                [`(call ,op ,a ,b) (binary op a b)]
                [_ (decline)]))
            (hash-set! locals x 'f64)
            (walk next (cons (list x value) steps) (sub1 remaining))]
           [`(return_call ,op ,a ,b)
            (and recursive? (recurrence arg base-test base (reverse steps) (binary op a b)))]
           [_ (decline)]))]
      [_ #f])))

;; emit-flonum-recurrence : datum? recurrence? -> (values datum? datum?)
;;   Keep the boxed entry for other types. Only the private worker can call
;;   itself with a raw parameter and consume the raw result.
(define (emit-flonum-recurrence f plan)
  (match-define (recurrence arg test base steps result) plan)
  (define name (string->symbol (format "~a.rec-f64" (cadr f))))
  (define input `(local.get ,arg))
  (define payload (flonum-payload input))
  ;; entry-test : datum? -> datum?
  ;;   At the boundary the sole variable in the comparison is still boxed.
  (define (entry-test w)
    (match w
      [`(local.get ,(== arg)) payload]
      [(? pair?) (map entry-test w)]
      [_ w]))
  (define guard
    `(if (ref.test (ref $Flonum) ,input)
         (then
          ;; A base case returning its argument must preserve eq? identity.
          ,@(if (equal? base input)
                `((if ,(entry-test test) (then (return ,input))))
                '())
          (return (struct.new $Flonum (i32.const 0) (call ,name ,payload))))))
  (define worker
    `(func ,name (param ,arg f64) (result f64)
           ,@(for/list ([step (in-list steps)]) `(local ,(car step) f64))
           (if (result f64) ,test
               (then ,base)
               (else
                ,@(for/list ([step (in-list steps)])
                    (match step
                      [`(,x (self ,a)) `(local.set ,x (call ,name ,a))]
                      [`(,x ,v)        `(local.set ,x ,v)]))
                ,result))))
  (values (append (drop-right f 1) (list guard (last f))) worker))
