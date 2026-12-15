#lang racket/base

(require racket/list racket/match "wasm-utils.rkt" "bounded-induction.rkt"
         (only-in "immediates.rkt" fixnum-shift most-positive-fixnum))
(provide specialize-mixed-loop)

(define binary (hasheq '$+/2 'f64.add '$-/2 'f64.sub '$*/2 'f64.mul '$/2 'f64.div))

;; specialize-mixed-loop : datum? list? hash? hash? hash? procedure? -> datum?
;;   Keep independent flonum recurrences unboxed in a single-entry counted
;;   loop. The caller has ruled out nested loops and multiple back edges.
;;   Replace the straight-line step in place, leaving the exit code intact.
(define (specialize-mixed-loop loop initial private reads assigned fresh)
  (let/ec miss
    ;; decline : -> none/c
    ;;   Do not allocate any Wasm locals until the entire proof succeeds.
    (define (decline) (miss loop))
    (define budget 192)
    ;; statements : list? -> list?
    ;;   Flatten only anonymous blocks. Stop at the branch and at each RHS.
    (define (statements forms)
      (define out '())
      ;; visit : datum? -> void?
      ;;   Charge each block and statement once, even for nested ANF blocks.
      (define (visit w)
        (set! budget (sub1 budget))
        (when (negative? budget) (decline))
        (match w
          [`(block (result (ref eq)) ,xs ...) (for-each visit xs)]
          [(list* 'block (? pair? x) xs) (visit x) (for-each visit xs)]
          [_ (set! out (cons w out))]))
      (for-each visit forms)
      (reverse out))
    (match-define (list label result prefills header)
      (match loop
        [`(loop ,label ,prefix ... ,body)
         (define-values (result prefills)
           (match prefix
             [(cons '(result (ref eq)) rest) (values '((result (ref eq))) rest)]
             [_ (values '() prefix)]))
         (for ([form prefills])
           (match form
             [`(local.set ,x ,(== (Undefined))) (unless (hash-has-key? private x) (decline))]
             [_ (decline)]))
         (list label result prefills (statements (list body)))]
        [_ (decline)]))
    (match-define (list index end hot cold)
      (match header
        [(list `(local.set ,flag (call ,op (local.get ,i) ,bound))
               `(if ,results ... (ref.eq (local.get ,test) (global.get $false))
                    (then ,a) (else ,b)))
         (unless (and (equal? results result) (eq? flag test) (hash-has-key? private flag)
                      (= (hash-ref reads flag 0) 1)) (decline))
         (define n (fixnum-literal bound))
         (unless n (decline))
         (case op
           [($>/2)  (list i (add1 n) a b)]
           [($=/2 $>=/2) (list i n a b)]
           [($</2) (list i n b a)]
           [else (decline)])]
        [_ (decline)]))
    (define seeds (make-hasheq))
    (define start #f)
    (for ([store initial])
      (match store
        [`(local.set ,(== index) ,rhs) (set! start (fixnum-literal rhs))]
        [`(local.set ,x (struct.new $Flonum (i32.const 0) ,(and v (list 'f64.const _))))
         (hash-set! seeds x v)]
        [_ (decline)]))
    ;; Strict positivity rules out exact zero multiplication, division by
    ;; exact zero and negative square roots. The final increment must fit.
    (unless (and start (<= 1 start end most-positive-fixnum)) (decline))
    (define count (length initial))
    (define steps (statements (list hot)))
    (unless (and (> (length steps) count) (equal? (last steps) `(br ,label))) (decline))
    (define-values (bindings tail) (split-at-right (drop-right steps 1) count))
    (define definitions (make-hasheq))
    (define uses (make-hasheq))
    (define dependents (make-hasheq))
    (define roots (make-hasheq))
    (define divisors (make-hasheq))
    (define boxed (make-hasheq))
    (define pending '())
    ;; pin! : symbol? -> void?
    ;;   Propagate loss of a proof through a worklist, including back edges.
    (define (pin! x)
      (unless (hash-has-key? boxed x)
        (hash-set! boxed x #t)
        (set! pending (cons x pending))))
    ;; depend! : symbol? symbol? -> void?
    ;;   A raw destination requires its source to stay raw on every iteration.
    (define (depend! x src)
      (hash-update! dependents src (lambda (xs) (cons x xs)) '()))
    ;; read! : symbol? -> void?
    ;;   Read only an input or a private definition dominating this use.
    (define (read! x)
      (unless (or (eq? x index) (hash-has-key? seeds x) (hash-has-key? definitions x))
        (decline))
      (hash-update! uses x add1 0))
    ;; copy! : symbol? symbol? -> void?
    ;;   Keep copies in one representation. Shared copies must retain identity.
    (define (copy! x src)
      (read! src)
      (when (or (eq? src index) (> (hash-ref reads src 0) 1)) (pin! x))
      (depend! x src)
      (depend! src x))
    ;; operand! : symbol? datum? -> void?
    ;;   A positive index can be converted only alongside a known flonum.
    (define (operand! x arg)
      (match arg
        [`(local.get ,src) (read! src) (unless (eq? src index) (depend! x src))]
        [`(struct.new $Flonum (i32.const 0) (f64.const ,_)) (void)]
        [(? fixnum-literal) (pin! x)]
        [_ (decline)]))
    (define idx `(local.get ,index))
    (define increment `(call $+/2 ,idx ,(Imm 1)))
    (for ([form bindings])
      (unless (match form [(list 'local.set _ _) #t] [_ #f]) (decline))
      (match-define (list 'local.set x rhs) form)
      (unless (and (hash-has-key? private x) (= (hash-ref assigned x 0) 1)) (decline))
      (match rhs
        [`(local.get ,src) (copy! x src)]
        [`(call $sqrt ,(== idx)) (read! index) (hash-set! roots x #t)]
        [`(call $literal-flonum-div (f64.const ,_) ,arg)
         (operand! x arg)
         (match arg [`(local.get ,src) (hash-set! divisors src #t)] [_ (void)])]
        [`(call $- ,arg (global.get $null))
         (operand! x arg)
         (when (equal? arg idx) (pin! x))]
        [`(call ,(or '$sin '$cos) ,arg)
         (operand! x arg)
         (when (equal? arg idx) (pin! x))]
        [`(call ,op ,a ,b) #:when (hash-has-key? binary op)
         (operand! x a)
         (operand! x b)
         (when (and (equal? a idx) (equal? b idx)) (pin! x))]
        [`(call ,_ ,args ...) #:when (<= (length args) 2)
         ;; A generic call may expose its arguments or return one of them.
         ;; Materialize only unique inputs and keep the result boxed.
         (pin! x)
         (for ([arg args])
           (operand! x arg)
           (match arg
             [`(local.get ,src) (when (> (hash-ref reads src 0) 1) (pin! src))]
             [_ (void)]))]
        [_ (decline)])
      (hash-set! definitions x rhs))
    ;; The compiler saves all next arguments before any parameter is set.
    ;; Require the index to receive exactly the previous index plus one.
    (for ([store tail] [init initial])
      (match store
        [`(local.set ,(== (cadr init)) (local.get ,src))
         (unless (hash-has-key? definitions src) (decline))
         (cond
           [(eq? (cadr init) index)
            (read! src)
            (match (hash-ref definitions src)
              [`(local.get ,next) (unless (equal? (hash-ref definitions next #f) increment) (decline))]
              [_ (decline)])]
           [else (copy! (cadr init) src)])]
        [_ (decline)]))
    (for ([x (in-hash-keys definitions)])
      ;; No private step value may be observed in the exit arm.
      (unless (= (hash-ref uses x 0) (hash-ref reads x 0)) (decline))
      ;; A perfect square yields an exact integer. Only a sole inexact
      ;; division can consume its root without observing that distinction.
      (when (and (hash-has-key? roots x)
                 (not (and (= (hash-ref reads x 0) 1) (hash-has-key? divisors x))))
        (pin! x)))
    (let drain ()
      (when (pair? pending)
        (define src (car pending))
        (set! pending (cdr pending))
        (for-each pin! (hash-ref dependents src '()))
        (drain)))
    ;; raw? : symbol? -> boolean?
    ;;   Test membership in the surviving closed set of scalar definitions.
    (define (raw? x) (and (not (eq? x index)) (not (hash-has-key? boxed x))))
    (unless (for/or ([x (in-hash-keys seeds)]) (raw? x)) (decline))
    (define locals (make-hasheq))
    ;; slot : symbol? -> symbol?
    ;;   Allocate in program order for reproducible function bodies.
    (define (slot x) (hash-ref! locals x (lambda () (fresh 'f64))))
    (define tag `(i31.get_s (ref.cast (ref i31) ,idx)))
    (define fp-index `(f64.convert_i32_s (i32.shr_s ,tag (i32.const ,fixnum-shift))))
    ;; number : datum? -> datum?
    ;;   Read a proven numeric operand in the inexact context of its consumer.
    (define (number arg)
      (match arg
        [(== idx) fp-index]
        [`(local.get ,x) `(local.get ,(slot x))]
        [`(struct.new $Flonum (i32.const 0) ,v) v]))
    ;; object : datum? -> datum?
    ;;   Materialize a scalar at a numeric runtime call or once on loop exit.
    (define (object arg)
      (match arg
        [`(local.get ,(? raw? x)) `(struct.new $Flonum (i32.const 0) (local.get ,(slot x)))]
        [_ arg]))
    ;; emit : datum? -> datum?
    ;;   Preserve the evaluation order of every definition and generic call.
    (define (emit form)
      (match-define (list 'local.set x rhs) form)
      (cond
        [(raw? x)
         (define value
           (match rhs
             [`(call $sqrt ,_) `(f64.sqrt ,fp-index)]
             [`(call $literal-flonum-div ,a ,b) `(f64.div ,a ,(number b))]
             [`(call $- ,a (global.get $null)) `(f64.neg ,(number a))]
             [`(call ,(and op (or '$sin '$cos)) ,a) (flonum-payload `(call ,op ,(object a)))]
             [`(call ,op ,a ,b) `(,(hash-ref binary op) ,(number a) ,(number b))]
             [_ (number rhs)]))
         `(local.set ,(slot x) ,value)]
        [(equal? rhs increment)
         `(local.set ,x (ref.i31 (i32.add ,tag (i32.const ,(imm 1)))))]
        [else
         (match rhs
           [`(call ,op ,args ...) `(local.set ,x (call ,op ,@(map object args)))]
           [_ form])]))
    (define params (for/list ([s initial] #:when (raw? (cadr s))) (cadr s)))
    (define init (for/list ([x params]) `(local.set ,(slot x) ,(hash-ref seeds x))))
    (define exit (for/list ([x params]) `(local.set ,x ,(object `(local.get ,x)))))
    (define step (map emit (append bindings tail)))
    (define kept (filter (lambda (s) (not (hash-has-key? locals (cadr s)))) prefills))
    `(block ,@result
            ,@init
            (loop ,label ,@result
                  ,@kept
                  (if ,@result (i32.lt_s ,tag (i32.const ,(imm end)))
                      (then ,@step (br ,label))
                      (else ,@exit ,cold))))))
