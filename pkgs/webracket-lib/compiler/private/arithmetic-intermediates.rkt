#lang racket/base

(require racket/match "wasm-utils.rkt")
(provide specialize-intermediates)

;; head-store : datum? -> (or/c #f list?)
;;   Expose a single ANF assignment without crossing a named block or a branch.
(define (head-store w)
  (match w
    [`(block (result (ref eq)) (block (local.set ,x ,rhs)) ,rest) (list x rhs rest #t)]
    [`(block (block (local.set ,x ,rhs)) ,rest) (list x rhs rest #f)]
    [_ #f]))

;; mixed-chain : datum? procedure? hash? -> (or/c #f list?)
;;   Follow adjacent private bindings to a tail operation. All leaves are
;;   constants or previously evaluated operands, so guards can precede the
;;   entire chain. A miss runs the untouched original code exactly once.
(define (mixed-chain start private? fallbacks)
  (let/ec miss
    (define guards null)
    (define checked (make-hasheq))
    (define scratch? #f)
    (define budget 10)
    (define previous #f)
    (define raw #f)
    (define consumed? #f)
    ;; guard! : datum? -> void?
    ;;   Leave the fast path if the condition holds.
    (define (guard! condition)
      (set! guards (cons `(br_if $mixed.slow ,condition) guards)))
    ;; mixed : symbol? datum? datum? boolean? -> datum?
    ;;   Preserve operation order and Racket's exact-zero identities.
    (define (mixed op fl fx left?)
      ;; combine : datum? datum? -> datum?
      ;;   Put the converted fixnum back on its original side.
      (define (combine f n) (if left? `(,op ,n ,f) `(,op ,f ,n)))
      (match fx
        [`(ref.i31 (i32.const ,n))
         (cond
           [(not (zero? n)) (combine fl `(f64.const ,(exact->inexact (arithmetic-shift n -1))))]
           [(eq? op 'f64.add) fl]
           [else (miss #f)])]
        [`(local.get ,id)
         (define tag `(i31.get_s (ref.cast (ref i31) ,fx)))
         (unless (hash-ref checked id #f)
           (hash-set! checked id #t)
           (guard! `(i32.eqz (ref.test (ref i31) ,fx)))
           (guard! `(i32.and ,tag (i32.const 1))))
         (define n `(f64.convert_i32_s (i32.shr_s ,tag (i32.const 1))))
         (define zero `(i32.eqz ,tag))
         (cond
           [(eq? op 'f64.add)
            ;; Adding exact zero preserves even -0.0. Evaluate fl once.
            (set! scratch? #t)
            `(block (result f64)
               (local.set $mixed.value ,fl)
               (if (result f64) ,zero
                   (then (local.get $mixed.value))
                   (else ,(combine '(local.get $mixed.value) n))))]
           [else
            ;; Exact zero can absorb a product or change division semantics.
            (guard! zero)
            (combine fl n)])]))
    ;; operand : datum? -> (values boolean? datum?)
    ;;   Return a raw double or a tagged fixnum leaf. Require at least one
    ;;   double at every operation, leaving exact-only arithmetic untouched.
    (define (operand w)
      (when (hash-ref fallbacks w #f) (miss #f))
      (match w
        [`(local.get ,id)
         (cond
           [(eq? id previous)
            (set! consumed? #t)
            (values #t raw)]
           [else (values #f w)])]
        [`(ref.i31 (i32.const ,(? even?))) (values #f w)]
        [`(struct.new $Flonum (i32.const 0) ,(and v (list 'f64.const _))) (values #t v)]
        [`(f64.const ,_) (values #t w)]
        [`(call ,target ,a ,b)
         (when (zero? budget) (miss #f))
         (set! budget (sub1 budget))
         (define op
           (case target
             [($+/2 $loop-fl-add) 'f64.add]
             [($-/2 $loop-fl-sub) 'f64.sub]
             [($*/2 $loop-fl-mul $mul-literal-left $mul-literal-right) 'f64.mul]
             [($/2 $literal-flonum-div) 'f64.div]
             [else (miss #f)]))
         (define-values (af? x) (operand a))
         (define-values (bf? y) (operand b))
         (values #t (cond
                      [(and af? bf?) `(,op ,x ,y)]
                      [af? (mixed op x y #f)]
                      [bf? (mixed op y x #t)]
                      [else (miss #f)]))]
        [_ (miss #f)]))
    (let walk ([w start] [depth 0])
      (when (hash-ref fallbacks w #f) (miss #f))
      (set! consumed? #f)
      (match (head-store w)
        [(list x rhs rest #t)
         (unless (and (< depth 6) (private? x)) (miss #f))
         (define-values (fl? value) (operand rhs))
         (unless (and fl? (or (zero? depth) consumed?)) (miss #f))
         (set! raw value)
         (set! previous x)
         (walk rest (add1 depth))]
        [_
         (match w
           [`(return_call ,op ,a ,b)
            (define-values (fl? value) (operand `(call ,op ,a ,b)))
            (and consumed? fl?
                 (list `(block (result (ref eq))
                          (block $mixed.slow
                            ,@(reverse guards)
                            (return (struct.new $Flonum (i32.const 0) ,value)))
                          ,start)
                       scratch?))]
           [_ #f])]))))

;; specialize-intermediates : datum? hash? -> datum?
;;   Count uses once per candidate function. Bound speculative work and
;;   duplicated code independently of the size of the function.
(define (specialize-intermediates f fallbacks)
  (define reads (make-hasheq))
  (define writes (make-hasheq))
  (define scratch? #f)
  (define limit 4)
  (let scan ([w f])
    (when (pair? w)
      (case (car w)
        [(local.get) (hash-update! reads (cadr w) add1 0)]
        [(local.set local.tee)
         (match w
           [`(local.set ,_ ,(== (Undefined))) (void)]
           [_ (hash-update! writes (cadr w) add1 0)])]
        [(param local) (when (eq? (cadr w) '$mixed.value) (set! limit 0))])
      (for-each scan (cdr w))))
  ;; private? : symbol? -> boolean?
  ;;   Only discard a store when its sole read is the adjacent consumer.
  (define (private? x)
    (and (= (hash-ref reads x 0) 1) (= (hash-ref writes x 0) 1)))
  ;; walk : datum? -> datum?
  ;;   Start only at a literal product with an arithmetic consumer.
  (define (walk w)
    (cond
      [(or (zero? limit) (not (pair? w)) (hash-ref fallbacks w #f)) w]
      [(and (eq? (car w) 'block)
            (match (head-store w)
              [(list _ `(call ,(or '$mul-literal-left '$mul-literal-right) ,_ ,_) _ #t)
               (mixed-chain w private? fallbacks)]
              [(list _ `(call ,_ ,a ,b) _ #t)
               (and (or (literal-product? a) (literal-product? b))
                    (mixed-chain w private? fallbacks))]
              [_ #f]))
       => (lambda (plan)
            (set! limit (sub1 limit))
            (when (cadr plan) (set! scratch? #t))
            (car plan))]
      [else (map walk w)]))
  ;; literal-product? : datum? -> boolean?
  ;;   Recognize the late helper in a nested operand.
  (define (literal-product? x)
    (match x
      [`(call ,(or '$mul-literal-left '$mul-literal-right) ,_ ,_) #t]
      [_ #f]))
  (define out (walk f))
  (cond
    [scratch?
     (match out
       [`(func ,name ,head ... (result (ref eq)) ,body ...)
        `(func ,name ,@head (result (ref eq)) (local $mixed.value f64) ,@body)]
       [_ f])]
    [else out]))
