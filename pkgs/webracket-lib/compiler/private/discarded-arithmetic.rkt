#lang racket/base

(require racket/list racket/match)
(provide discarded-call-target specialize-discarded-arithmetic)

;; discarded-call-target : datum? -> (or/c #f symbol?)
;;   Look only at direct calls whose sole source argument is a fresh flonum.
;;   The optional first operand supplies the closure environment.
(define (discarded-call-target w)
  (match w
    [(or `(drop (call ,target (struct.new $Flonum (i32.const 0) (f64.const ,_))))
         `(drop (call ,target ,_ (struct.new $Flonum (i32.const 0) (f64.const ,_)))))
     target]
    [_ #f]))

;; operand-guards : symbol? datum? list? -> (or/c #f list?)
;;   Prove that the other operand is a fixnum, nonzero for division. Only
;;   repeat inert reads on a miss, never calls or reads of skipped temporaries.
(define (operand-guards op operand skipped)
  (define divide? (eq? op '$/2))
  (and (memq op '($+/2 $-/2 $*/2 $/2 $loop-fx-add $loop-fx-sub $loop-fx-mul))
       (match operand
         [`(ref.i31 (i32.const ,n))
          (and (even? n) (or (not divide?) (not (zero? n))) '())]
         [(or `(local.get ,id) `(array.get $Free (local.get ,id) (i32.const ,_)))
          (and (not (memq id skipped))
               `((local.set $discard-operand ,operand)
                 (br_if $compute (i32.eqz (ref.test (ref i31) (local.get $discard-operand))))
                 (local.set $discard-tag (i31.get_s (ref.cast (ref i31) (local.get $discard-operand))))
                 (br_if $compute (i32.and (local.get $discard-tag) (i32.const 1)))
                 ,@(if divide? '((br_if $compute (i32.eqz (local.get $discard-tag)))) '())))]
         [_ #f])))

;; suffix-guards : datum? symbol? list? -> (or/c #f list?)
;;   Follow a left-associated chain ending in a single-valued tail primitive.
;;   No intervening instruction can observe a skipped result. Bound both the
;;   number of tests and the amount of code added for any one call.
(define (suffix-guards w input [skipped '()])
  (match w
    [`(return_call ,op (local.get ,(== input)) ,rhs)
     (operand-guards op rhs skipped)]
    [`(block (result (ref eq))
        (block (local.set ,tmp (call ,op (local.get ,(== input)) ,rhs)))
        ,next)
     (and (< (length skipped) 3)
          (let* ([first (operand-guards op rhs skipped)]
                 [rest (and first (suffix-guards next tmp (cons tmp skipped)))])
            (and rest (append first rest))))]
    [_ #f]))

;; discard-worker : list? -> (or/c #f list?)
;;   Clone a small unary body only if the argument is used exclusively by
;;   the numeric suffix. Effects execute once before its guards. Recreate
;;   the literal on a miss before executing the unmodified suffix.
(define (discard-worker f)
  (let/ec reject
    (define-values (label env arg body)
      (match f
        [`(func ,label (type $UnaryClosureCode) ,(and p `(param ,_ (ref $Closure)))
                (param ,arg (ref eq)) (result (ref eq)) ,body ...)
         (values label (list p) arg body)]
        [`(func ,label (param ,arg (ref eq)) (result (ref eq)) ,body ...)
         (values label '() arg body)]
        [_ (reject #f)]))
    (define uses 0)
    (define budget 128)
    ;; check : datum? -> void?
    ;;   Count all references, including assignments and captures in the prefix.
    (define (check w)
      (cond
        [(pair? w)
         (set! budget (sub1 budget))
         (when (negative? budget) (reject #f))
         (for-each check w)]
        [(eq? w arg) (set! uses (add1 uses))]))
    (for-each check body)
    (unless (and (= uses 1) (pair? body)) (reject #f))
    ;; finish : datum? -> datum?
    ;;   Descend only through final expressions, preserving the prefix verbatim.
    (define (finish w)
      (cond
        [(suffix-guards w arg)
         => (lambda (guards)
              `(block (result (ref eq))
                 (block $compute
                   ,@guards
                   (return (global.get $void)))
                 (local.set ,arg (struct.new $Flonum (i32.const 0) (local.get $discard-value)))
                 ,w))]
        [(and (pair? w) (eq? (car w) 'block) (pair? (cdr w)))
         (append (drop-right w 1) (list (finish (last w))))]
        [else (reject #f)]))
    `(func ,(string->symbol (format "~a.discard" label))
       ,@env (param $discard-value f64) (result (ref eq))
       (local ,arg (ref eq)) (local $discard-operand (ref eq)) (local $discard-tag i32)
       ,@(drop-right body 1) ,(finish (last body)))))

;; specialize-discarded-arithmetic : list? hash? hash? -> list?
;;   Share a private worker across eligible sites. Keep the original entry
;;   and calling convention for every use that needs a value.
(define (specialize-discarded-arithmetic functions targets callers)
  (define workers (make-hasheq))
  (define extra
    (for/list ([f (in-list functions)]
               #:when (and (eq? (car f) 'func) (hash-has-key? targets (cadr f)))
               #:do [(define worker (discard-worker f))]
               #:when worker)
      (hash-set! workers (cadr f) (cadr worker))
      worker))
  ;; rewrite : datum? -> datum?
  ;;   Consume the literal as an f64 at the dropped call only.
  (define (rewrite w)
    (cond
      [(not (pair? w)) w]
      [(and (eq? (car w) 'drop) (hash-ref workers (discarded-call-target w) #f))
       => (lambda (worker)
            (define args (cddr (cadr w)))
            `(drop (call ,worker ,@(drop-right args 1) ,(last (last args)))))]
      [else (map rewrite w)]))
  (if (null? extra) functions
      (append (for/list ([f (in-list functions)])
                (if (and (eq? (car f) 'func) (hash-has-key? callers (cadr f))) (rewrite f) f))
              extra)))
