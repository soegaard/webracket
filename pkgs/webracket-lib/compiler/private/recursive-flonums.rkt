#lang racket/base

(require racket/match "wasm-utils.rkt")
(provide analyze-flonum-recurrence (struct-out recurrence))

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
