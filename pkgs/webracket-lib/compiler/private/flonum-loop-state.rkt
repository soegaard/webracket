#lang racket/base

(require racket/match "wasm-utils.rkt" "bounded-induction.rkt"
         (only-in "parameters.rkt" current-debug-allocations? current-debug-procedures?))
(provide specialize-flonum-loop (struct-out scalar-entry))

;; The boxed loop remains the fallback. Only duplicate small, pure loops with
;; a floating-point recurrence. A local has one representation throughout the
;; fast path, including every back edge. Never expose a raw value as an object.
(define arithmetic
  (hasheq '$loop-fl-add 'f64.add '$loop-fl-sub 'f64.sub '$loop-fl-mul 'f64.mul
          '$+/2 'f64.add '$-/2 'f64.sub '$*/2 'f64.mul))
(define comparisons
  (hasheq '$=/2 'f64.eq '$</2 'f64.lt '$<=/2 'f64.le '$>/2 'f64.gt '$>=/2 'f64.ge
          '$loop-fx-eq 'f64.eq '$loop-fx-lt 'f64.lt '$loop-fx-le 'f64.le
          '$loop-fx-gt 'f64.gt '$loop-fx-ge 'f64.ge))

;; scalar marks a local name pending successful validation of the whole loop.
(struct scalar (name))
(struct scalar-entry (initial sources private body))

;; specialize-flonum-loop : datum? list? hash? procedure? [hash?] -> datum?
;;   Guard already evaluated inputs once. Reject unsupported instructions or
;;   representation conflicts before committing any extra Wasm locals.
(define (specialize-flonum-loop loop initial private fresh [loops #f])
  (let/ec reject
    ;; decline : -> none/c
    ;;   Retain the ordinary helper calls without adding a fast path.
    (define (decline) (reject loop))
    (when (or (current-debug-allocations?) (current-debug-procedures?)) (decline))
    (define label (match loop [`(loop ,name (result (ref eq)) . ,_) name] [_ (decline)]))
    (define params (make-hasheq))
    (define kinds (make-hasheq))
    (define defined (hasheq))
    (define inputs '())
    (define seeds '())
    (define copies (make-hasheq))
    (define returned (make-hasheq))
    ;; check-identity! : symbol? -> void?
    ;;   Follow copies across all arms and back edges. Arithmetic and local
    ;;   literals produce fresh boxes, but a caller's box may be observable.
    (define (check-identity! x)
      (when (hash-has-key? returned x) (decline))
      (define next (hash-ref copies x '()))
      (hash-remove! copies x)
      (for-each check-identity! next))
    (define updates 0)
    (define operations 0)
    ;; Bound code growth independently of the nesting depth. Each accepted
    ;; statement has fixed-size operands and only one version is generated.
    (define budget 96)

    ;; require-kind! : symbol? symbol? -> void?
    ;;   Enforce agreement between stores and reads, even on separate paths.
    (define (require-kind! x kind)
      (unless (eq? kind (hash-ref! kinds x (lambda () kind))) (decline)))

    ;; operand : datum? -> (values boolean? datum?)
    ;;   Read a dominated f64 local, a literal, or an unchanged boxed operand.
    (define (operand arg)
      (match arg
        [`(local.get ,x)
         (case (hash-ref kinds x 'boxed)
           [(f64)
            (unless (hash-has-key? defined x) (decline))
            (values #t `(local.get ,(scalar x)))]
           [else (require-kind! x 'boxed) (values #f arg)])]
        [`(struct.new $Flonum (i32.const 0) ,(and v (list 'f64.const _)))
         (values #t v)]
        [`(ref.i31 (i32.const ,_)) (values #f arg)]
        [_ (decline)]))

    ;; boxed : datum? -> datum?
    ;;   Reject escapes, including returning a loop input whose identity matters.
    (define (boxed arg)
      (define-values (raw? v) (operand arg))
      (when raw? (decline))
      v)

    ;; expression : datum? -> (values boolean? datum?)
    ;;   Preserve operation order and keep integer counters on the checked path.
    (define (expression rhs)
      (match rhs
        [`(call $loop-fx-inc ,x)
         (values #f `(call $loop-fx-inc ,(boxed x)))]
        [`(call ,op ,x ,y)
         (define-values (raw-x? a) (operand x))
         (define-values (raw-y? b) (operand y))
         ;; In particular, exact zero times a flonum can be exact zero.
         (unless (eq? raw-x? raw-y?) (decline))
         (cond
           [(and raw-x? (hash-ref arithmetic op #f))
            => (lambda (instr)
                 (set! operations (add1 operations))
                 (values #t `(,instr ,a ,b)))]
           [(hash-ref comparisons op #f)
            => (lambda (instr)
                 (values #f (if raw-x?
                                `(select (result (ref eq)) ,(Imm #t) ,(Imm #f) (,instr ,a ,b))
                                rhs)))]
           [else (decline)])]
        [_ (operand rhs)]))

    ;; arm : datum? -> datum?
    ;;   Definitions in one arm cannot justify reads in or after another arm.
    (define (arm form)
      (define before defined)
      (begin0 (walk form) (set! defined before)))

    ;; walk : datum? -> datum?
    ;;   Accept only structured control, local arithmetic and single-value exits.
    (define (walk form)
      (set! budget (sub1 budget))
      (when (negative? budget) (decline))
      (match form
        [`(block ,forms ...) (cons 'block (map walk forms))]
        ['(result (ref eq)) form]
        [`(local.set ,x ,rhs)
         (define param? (hash-has-key? params x))
         (unless (or param? (hash-has-key? private x)) (decline))
         (define-values (raw? v) (expression rhs))
         (require-kind! x (if raw? 'f64 'boxed))
         (when raw?
           (match rhs
             [`(local.get ,src) (hash-update! copies src (lambda (xs) (cons x xs)) '())]
             [_ (void)])
           (when param? (set! updates (add1 updates)))
           (set! defined (hash-set defined x #t)))
         `(local.set ,(if raw? (scalar x) x) ,v)]
        [`(if ,results ... (ref.eq ,arg (global.get $false)) (then ,a) (else ,b))
         (unless (or (null? results) (equal? results '((result (ref eq))))) (decline))
         `(if ,@results (ref.eq ,(boxed arg) (global.get $false))
              (then ,(arm a)) (else ,(arm b)))]
        [`(br ,(== label)) form]
        [`(return ,arg)
         (define-values (raw? v) (operand arg))
         (cond
           [raw?
            (match arg
              [`(local.get ,x) (hash-set! returned x #t)]
              [_ (void)])
            `(return (struct.new $Flonum (i32.const 0) ,v))]
           [else form])]
        [_ (decline)]))

    (define names (make-hasheq))
    ;; allocate : datum? -> datum?
    ;;   Resolve only the scalar references used by the accepted version.
    (define (allocate w)
      (cond
        [(scalar? w) (hash-ref! names (scalar-name w) (lambda () (fresh 'f64)))]
        [(pair? w) (map allocate w)]
        [else w]))

    ;; Skip large loops and loops without an entry value to guard. Parameters
    ;; live outside the private temporary set and are initialized by the caller.
    (when (or (> (length initial) 6) (> (hash-count private) 24)) (decline))
    (for ([store (in-list initial)])
      (match store
        [`(local.set ,x ,rhs)
         (hash-set! params x #t)
         (match rhs
           [`(ref.i31 (i32.const ,_)) (require-kind! x 'boxed)]
           [`(struct.new $Flonum (i32.const 0) ,(and v (list 'f64.const _)))
            (require-kind! x 'f64)
            (set! defined (hash-set defined x #t))
            (set! seeds (cons (cons x v) seeds))]
           [`(local.get ,source)
            ;; The same input can also occur as an invariant in the body.
            (for ([v (in-list (list x source))])
              (require-kind! v 'f64)
              (set! defined (hash-set defined v #t)))
            (set! inputs (cons (cons x source) inputs))]
           [_ (decline)])]
        [_ (decline)]))
    (when (or (and (null? inputs) (null? seeds)) (> (length inputs) 4)) (decline))
    (for ([input (in-list inputs)])
      (when (or (hash-has-key? params (cdr input))
                (hash-has-key? private (cdr input)))
        (decline)))
    (match loop
      [`(loop ,_ (result (ref eq)) ,prefills ... ,body)
       (for ([init (in-list prefills)])
         (match init
           [`(local.set ,x ,(== (Undefined)))
            (unless (hash-has-key? private x) (decline))]
           [_ (decline)]))
       (define fast (walk body))
       (unless (and (positive? updates) (>= operations 2)) (decline))
       (for ([input (in-list inputs)])
         (check-identity! (car input))
         (check-identity! (cdr input)))
       (define-values (induction code)
         (lower-bounded-induction (allocate fast) initial private fresh))
       (define guards
         (for/list ([input (in-list inputs)])
           `(ref.test (ref $Flonum) (local.get ,(car input)))))
       ;; entries : boolean? -> list?
       ;;   A private worker receives the original input names as f64 params.
       (define (entries raw?)
         (for/list ([input (in-list inputs)])
           (define param (hash-ref names (car input) #f))
           (define invariant (hash-ref names (cdr input) #f))
           (define value
             (if raw? `(local.get ,(cdr input)) (flonum-payload `(local.get ,(car input)))))
           (cond
             [(and param invariant) `(local.set ,param (local.tee ,invariant ,value))]
             [(or param invariant) => (lambda (x) `(local.set ,x ,value))]
             [else '(nop)])))
       (define kept
         (for/list ([init (in-list prefills)] #:unless (hash-has-key? names (cadr init))) init))
       (define init-seeds
         (for/list ([seed (in-list seeds)] #:when (hash-has-key? names (car seed)))
           `(local.set ,(hash-ref names (car seed)) ,(cdr seed))))
       (define tail `(,@init-seeds ,@induction (loop ,label (result (ref eq)) ,@kept ,code)))
       (define guarded
         (if (null? guards)
             `(block (result (ref eq)) ,@tail)
             `(if (result (ref eq))
                  ,(foldl (lambda (a b) `(i32.and ,a ,b)) (car guards) (cdr guards))
                  (then ,@(entries #f) ,@tail)
                  (else ,loop))))
       ;; The only non-floating parameter must be independently initialized
       ;; by the induction proof. Require every other boxed local to be private.
       (when (and loops (= (length inputs) 2) (= (length initial) 3) (pair? induction)
                  (for/and ([(x k) (in-hash kinds)])
                    (or (eq? k 'f64) (hash-has-key? params x) (hash-has-key? private x))))
         (hash-set! loops guarded
                    (scalar-entry initial (map cdr inputs) private (append (entries #t) tail))))
       guarded]
      [_ loop])))
