#lang racket/base

(require racket/list racket/match "wasm-utils.rkt")
(provide analyze-captured-flonums emit-captured-flonums
         leaf-name leaf-fields capture-refs capture-guards)

;; A captured arithmetic leaf has one representation for all its direct and
;; indirect callers. Fields appear in first-use order, independent of layout.
(struct leaf (name layout fields argument steps result) #:transparent)
(define arithmetic (hasheq '$+/2 'f64.add '$-/2 'f64.sub '$*/2 'f64.mul))

;; analyze-captured-flonums : datum? -> (or/c leaf? #f)
;;   Prove fresh arithmetic on a guarded argument and up to three inline fields.
(define (analyze-captured-flonums f)
  (let/ec miss
    ;; reject : -> none/c
    ;;   Retain the original entry on an unsupported use or exhausted budget.
    (define (reject) (miss #f))
    (match f
      [`(func ,name (type $UnaryClosureCode)
              (param $clos (ref $Closure)) (param ,arg (ref eq)) (result (ref eq))
              ,prelude ... ,body)
       (define locals (make-hasheq))
       (define layout #f)
       (define fields null)
       (define budget 8)
       (when (> (length prelude) (* 2 (sub1 budget))) (reject))
       (for ([w (in-list prelude)])
         (match w
           [`(local ,x (ref eq))
            (when (memq x (list arg '$clos)) (reject))
            (hash-set! locals x 'unused)]
           [`(local.set ,x ,(== (Undefined))) (unless (hash-has-key? locals x) (reject))]
           [_ (reject)]))
       ;; operand : datum? -> datum?
       ;;   Accept only dominating values, fresh literals and direct field loads.
       (define (operand x)
         (match x
           [`(local.get ,id)
            (unless (or (eq? id arg) (eq? (hash-ref locals id #f) 'f64)) (reject))
            x]
           [`(struct.new $Flonum (i32.const 0) ,(and v (list 'f64.const _))) v]
           [`(struct.get ,ty ,field (ref.cast (ref ,ty) (local.get $clos)))
            (unless (and (memq ty '($Closure1 $Closure2 $Closure3))
                         (or (not layout) (eq? layout ty))
                         (memq field '($free0 $free1 $free2)))
              (reject))
            (set! layout ty)
            (unless (memq field fields) (set! fields (cons field fields)))
            `(local.get ,field)]
           [_ (reject)]))
       ;; binary : symbol? datum? datum? -> datum?
       ;;   Keep both the order of the operands and the source rounding points.
       (define (binary op a b)
         `(,(hash-ref arithmetic op reject) ,(operand a) ,(operand b)))
       (let walk ([w body] [steps null] [fuel budget])
         (match w
           [`(block (result (ref eq)) (block (local.set ,id (call ,op ,a ,b))) ,tail)
            (unless (and (> fuel 1) (eq? (hash-ref locals id #f) 'unused)) (reject))
            (define rhs (binary op a b))
            (hash-set! locals id 'f64)
            (walk tail (cons `(local.set ,id ,rhs) steps) (sub1 fuel))]
           [`(return_call ,op ,a ,b)
            (define result (binary op a b))
            (and layout (pair? steps)
                 (leaf (string->symbol (format "~a.capture-f64" name))
                       layout (reverse fields) arg (reverse steps) result))]
           [_ #f]))]
      [_ #f])))

;; capture-refs : leaf? datum? -> list?
;;   Address the same inline fields as the original entry after a layout test.
(define (capture-refs p obj)
  (for/list ([field (in-list (leaf-fields p))])
    `(struct.get ,(leaf-layout p) ,field (ref.cast (ref ,(leaf-layout p)) ,obj))))

;; capture-guards : leaf? datum? symbol? -> list?
;;   Reject boxed mutable variables and exact numbers before extracting payloads.
(define (capture-guards p obj slow)
  `((br_if ,slow (i32.eqz (ref.test (ref ,(leaf-layout p)) ,obj)))
    ,@(for/list ([ref (in-list (capture-refs p obj))])
        `(br_if ,slow (i32.eqz (ref.test (ref $Flonum) ,ref))))))

;; emit-captured-flonums : datum? leaf? -> (values datum? datum?)
;;   Preserve the boxed interface for generic uses and compute in one raw worker.
(define (emit-captured-flonums f p)
  (define-values (head body)
    (splitf-at (cddr f) (lambda (x) (memq (car x) '(type param result local)))))
  (define arg `(local.get ,(leaf-argument p)))
  (define obj '(local.get $clos))
  (define entry
    `(func ,(cadr f) ,@head
       (block $capture.slow
         (br_if $capture.slow (i32.eqz (ref.test (ref $Flonum) ,arg)))
         ,@(capture-guards p obj '$capture.slow)
         (return
          (struct.new $Flonum (i32.const 0)
                      (call ,(leaf-name p) ,@(map flonum-payload (capture-refs p obj))
                            ,(flonum-payload arg)))))
       ,@body))
  (define worker
    `(func ,(leaf-name p)
       ,@(for/list ([field (in-list (leaf-fields p))]) `(param ,field f64))
       (param ,(leaf-argument p) f64) (result f64)
       ,@(for/list ([step (in-list (leaf-steps p))]) `(local ,(cadr step) f64))
       ,@(leaf-steps p)
       ,(leaf-result p)))
  (values entry worker))
