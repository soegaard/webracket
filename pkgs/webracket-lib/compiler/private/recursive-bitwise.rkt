#lang racket/base

(require racket/list racket/match "unsigned-word.rkt" (only-in "wasm-utils.rkt" Undefined))
(provide specialize-recursive-bitwise)

;; Nonnegative integers fitting in two limbs are closed under these operations.
(define updates (hasheq '$bitwise-ior/2 'i64.or '$bitwise-xor/2 'i64.xor '$bitwise-and/2 'i64.and))

(define predicates '($=/2 $bitwise-disjoint? $bitwise-bit-set?))

;; word-test : symbol? -> datum?
;;   Wasm masks shift counts. Explicitly exclude indices above 63 from a hit.
(define (word-test op)
  (case op
    [($=/2) '(i64.eq (local.get $w) (local.get $b))]
    [($bitwise-disjoint?) '(i64.eqz (i64.and (local.get $w) (local.get $b)))]
    [($bitwise-bit-set?)
     '(i32.and (i64.lt_u (local.get $b) (i64.const 64))
               (i64.ne (i64.and (local.get $w) (i64.shl (i64.const 1) (local.get $b)))
                       (i64.const 0)))]))

;; binary-helper : symbol? symbol? boolean? -> datum?
;;   Keep a slow update boxed. Call the original operation in source order
;;   on failure, without replaying effects or restarting the recursion.
(define (binary-helper label op reversed?)
  (define box '(call $u64.box (local.get $v) (local.get $w)))
  (define other '(local.get $y))
  (define args (if reversed? (list other box) (list box other)))
  (define update (hash-ref updates op #f))
  `(func ,label (param $v (ref null eq)) (param $w i64) (param $y (ref eq))
     ,(if update '(result (ref null eq) i64) '(result (ref eq)))
     (local $z (ref null eq)) (local $b i64)
     (block $fail
       (br_if $fail (i32.eqz (ref.is_null (local.get $v))))
       (call $u64.unpack (local.get $y)) (local.set $b) (local.set $z)
       (br_if $fail (i32.eqz (ref.is_null (local.get $z))))
       ,(if update
            `(return (ref.null eq) (,update (local.get $w) (local.get $b)))
            `(return (select (result (ref eq)) (global.get $true) (global.get $false)
                             ,(word-test op)))))
     ,@(if update
           `((call ,op ,@args) (i64.const 0))
           `((return_call ,op ,@args)))))

;; negated-bit-test? : datum? -> boolean?
;;   Summarize only a closed scalar leaf whose entire body is a negated test.
;;   A wrapper with additional work or reordered arguments must retain its call.
(define (negated-bit-test? f)
  (match f
    [`(func ,_ (param ,x (ref eq)) (param ,y (ref eq)) (result (ref eq))
        (local ,t (ref eq)) (local.set ,t ,(== (Undefined)))
        (block (result (ref eq))
          (block (local.set ,t (call $bitwise-bit-set? (local.get ,x) (local.get ,y))))
          (return_call $not (local.get ,t)))) #t]
    [_ #f]))

;; state-update : list? symbol? list? natural? -> (or/c #f list?)
;;   Follow a local update to the same argument of a direct self call. Use a
;;   single scan for all parameters and decline ambiguous recurrences.
(define (state-update body name params prefix)
  (define producers (make-hasheq))
  (define consumers (make-hasheq))
  (let scan ([x body])
    (when (pair? x)
      (match x
        [`(local.set ,t (call ,op (local.get ,a) (local.get ,b)))
         #:when (hash-has-key? updates op)
         (hash-set! producers t (list op a b))]
        [`(,(or 'call 'return_call) ,(== name) ,args ...)
         (for ([param (in-list params)] [arg (in-list args)] [i (in-naturals)] #:when (>= i prefix))
           (match* (param arg)
             [(`(param ,p (ref eq)) `(local.get ,t))
              (unless (eq? p t) (hash-set! consumers t (cons i p)))]
             [(_ _) (void)]))]
        [_ (void)])
      (for-each scan x)))
  (define candidates
    (for/list ([(t operands) (in-hash producers)]
               #:do [(define position (hash-ref consumers t #f))]
               #:when (and position (memq (cdr position) (cdr operands))))
      (list position t (car operands) (eq? (cdr position) (caddr operands)))))
  (and (= (length candidates) 1) (car candidates)))

;; word-worker : datum? natural? hash? hash? -> (or/c #f list?)
;;   Retain the scalar entry and move its body into a private worker. Only
;;   the selected argument and its single-use successor change representation.
(define (word-worker f prefix helpers leaves)
  (let/ec reject
    ;; decline : -> none/c
    ;;   Abandon the entire rewrite on any unaccounted use or assignment.
    (define (decline) (reject #f))
    (match-define `(func ,name . ,body) f)
    (define-values (head code)
      (splitf-at body (lambda (item) (memq (car item) '(export type param result)))))
    (define params (filter (lambda (x) (eq? (car x) 'param)) head))
    (unless (and (member '(result (ref eq)) head)
                 (for/and ([p (in-list params)])
                   (and (= (length p) 3) (symbol? (cadr p))
                        (not (memq (cadr p) '($u64.bits $u64.next))))))
      (decline))
    (define plan (state-update code name params prefix))
    (unless plan (decline))
    (match-define (list (cons index state) next op reversed?) plan)
    (unless (member `(local ,next (ref eq)) code) (decline))
    (define worker (string->symbol (format "$u64.~a" name)))
    (define pending (make-hasheq))
    ;; request : symbol? boolean? -> symbol?
    ;;   Delay helper emission until all uses in this worker have passed.
    (define (request op reversed?)
      (define label (string->symbol (format "$u64.~a~a" op (if reversed? ".right" ""))))
      (hash-set! pending label (cons op reversed?))
      label)
    (define update (request op reversed?))
    (define input `(local.get ,state))
    (define pair `(,input (local.get $u64.bits)))
    (define stored? #f)
    (define forwarded? #f)
    ;; splice : list? list? -> list?
    ;;   Replace the state operand without moving the evaluation of other arguments.
    (define (splice xs replacement)
      (append (take xs index) replacement (drop xs (add1 index))))
    ;; walk : datum? -> datum?
    ;;   Keep the parent word live across ordinary calls and preserve tail calls.
    (define (walk x)
      (match x
        [(? symbol?)
         (when (or (eq? x state) (eq? x next) (memq x '($u64.bits $u64.next))) (decline))
         x]
        [`(local ,(== next) (ref eq)) `(local ,next (ref null eq))]
        [`(local.set ,(== next) ,(== (Undefined))) x]
        [`(local.set ,(== next) (call ,(== op) ,left ,right))
         (when (or stored? (not (equal? input (if reversed? right left)))) (decline))
         (set! stored? #t)
         `(block (call ,update ,@pair ,(walk (if reversed? left right)))
                 (local.set $u64.next) (local.set ,next))]
        [`(,(and kind (or 'call 'return_call)) ,(== name) ,args ...)
         (unless (= (length args) (length params)) (decline))
         (define arg (list-ref args index))
         (define bits
           (cond
             [(equal? arg input) '(local.get $u64.bits)]
             [(and (equal? arg `(local.get ,next)) (not forwarded?))
              (set! forwarded? #t)
              '(local.get $u64.next)]
             [else (decline)]))
         `(,kind ,worker ,@(map walk (take args index)) ,arg ,bits
                         ,@(map walk (drop args (add1 index))))]
        [`(,(and kind (or 'call 'return_call)) ,test ,a ,b)
         #:when (and (memq test predicates)
                     (or (equal? a input) (and (not (eq? test '$bitwise-bit-set?)) (equal? b input))))
         (define right? (equal? b input))
         `(,kind ,(request test right?) ,@pair ,(walk (if right? a b)))]
        [`(,(and kind (or 'call 'return_call)) ,test ,(== input) ,index)
         #:when (hash-has-key? leaves test)
         `(,kind $not (call ,(request '$bitwise-bit-set? #f) ,@pair ,(walk index)))]
        [(? pair?) (map walk x)]
        [_ x]))
    (define rewritten (map walk code))
    (unless (and stored? forwarded?) (decline))
    (for ([(label spec) (in-hash pending)])
      (hash-ref! helpers label (lambda () (binary-helper label (car spec) (cdr spec)))))
    (define args (for/list ([p (in-list params)]) `(local.get ,(cadr p))))
    (define expanded (splice params `((param ,state (ref null eq)) (param $u64.bits i64))))
    (list `(func ,name ,@head
             (return_call ,worker ,@(splice args `((call $u64.unpack ,input)))))
          `(func ,worker ,@expanded (result (ref eq)) (local $u64.next i64) ,@rewritten))))

;; specialize-recursive-bitwise : list? hash? -> list?
;;   Use candidates discovered by the arithmetic pass. Emit each helper once
;;   in a deterministic order, and leave all other functions untouched.
(define (specialize-recursive-bitwise functions used)
  (define candidates (hash-ref used 'recursive-bitwise #f))
  (cond
    [(not candidates) functions]
    [else
     (define helpers (make-hasheq))
     (define leaves
       (for/hasheq ([f (in-list functions)] #:when (negated-bit-test? f))
         (values (cadr f) #t)))
     (define result
       (append-map
        (lambda (f)
          (define prefix (and (eq? (car f) 'func) (hash-ref candidates (cadr f) #f)))
          (or (and prefix (word-worker f prefix helpers leaves)) (list f)))
        functions))
     (if (hash-empty? helpers)
         functions
         (append result (unsigned-word-helpers)
                 (for/list ([key (in-list (sort (hash-keys helpers) symbol<?))])
                   (hash-ref helpers key))))]))
