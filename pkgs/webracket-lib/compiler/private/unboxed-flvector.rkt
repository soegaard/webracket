#lang racket/base

(require racket/list racket/match
         (only-in "immediates.rkt" fixnum-shift)
         (only-in "wasm-utils.rkt" Undefined))

(provide specialize-flvector-locals)

;; Work on folded code, after ANF temporaries and scoped RHSs have become
;; locals and blocks. Only the exact flonum primitives have this contract.
;; In particular, generic arithmetic may produce other kinds of numbers.
(define binary-ops
  (hasheq '$fl+/2 'f64.add '$fl-/2 'f64.sub '$fl*/2 'f64.mul '$fl//2 'f64.div))

;; arithmetic? : datum? -> boolean?
;;   Recognize checked operations returning one flonum on every normal exit.
(define (arithmetic? e)
  (match e
    [`(call $flsqrt ,_) #t]
    [`(call ,op ,_ ,_) (hash-has-key? binary-ops op)]
    [_ #f]))

;; index-offset : datum? -> (or/c #f exact-nonnegative-integer?)
;;   Decode a constant nonnegative tagged fixnum without folding arbitrary i31s.
(define (index-offset e)
  (match e
    [`(ref.i31 (i32.const ,(? exact-nonnegative-integer? n)))
     (and (< n (expt 2 30)) (even? n) (arithmetic-shift n (- fixnum-shift)))]
    [_ #f]))

;; literal : datum? -> (or/c #f list?)
;;   Keep the original f64 constant, including its sign and NaN representation.
(define (literal e)
  (match e
    [`(struct.new $Flonum (i32.const 0) ,(and v `(f64.const ,_))) v]
    [_ #f]))

;; specialize-flvector-locals : list? -> list?
;;   Specialize functions independently, leaving the public calling convention intact.
(define (specialize-flvector-locals forms)
  (for/list ([f (in-list forms)])
    (if (and (pair? f) (eq? (car f) 'func)) (specialize-function f) f)))

;; specialize-function : list? -> list?
;;   Require a numeric definition before each read and reject any observable box.
(define (specialize-function f)
  (define declared (make-hasheq))
  (define rejected (make-hasheq))
  (define producers (make-hasheq))
  (define copies (make-hasheq))
  (define written (make-hasheq))
  (define ready (make-hasheq))
  (define additions '())
  (define has-load? #f)
  (define supported? #t)

  ;; reject! : symbol? -> void?
  ;;   Preserve the original value at all uses if a single use needs its identity.
  (define (reject! x) (hash-set! rejected x #t))

  ;; link! : symbol? symbol? -> void?
  ;;   Record a representation constraint without moving the copy itself.
  (define (link! x y)
    (hash-update! copies x (lambda (ys) (cons y ys)) '()))

  ;; spread! : hash? -> void?
  ;;   Visit each reached local once, including cycles through loop temporaries.
  (define (spread! table)
    (let loop ([pending (hash-keys table)])
      (unless (null? pending)
        (define more
          (for/fold ([work (cdr pending)]) ([y (in-list (hash-ref copies (car pending) '()))])
            (cond
              [(hash-ref table y #f) work]
              [else (hash-set! table y #t) (cons y work)])))
        (loop more))))

  ;; in-region : (-> void?) -> void?
  ;;   Definitions in a branch, loop or jump target cannot establish dominance
  ;;   on exit. Undo only the entries added here, without copying environments.
  (define (in-region visit)
    (define saved additions)
    (visit)
    (let restore ()
      (unless (eq? saved additions)
        (hash-remove! ready (car additions))
        (set! additions (cdr additions))
        (restore))))

  ;; operand! : datum? -> void?
  ;;   A direct operand can consume a double. Visit other uses normally.
  (define (operand! e)
    (match e
      [`(local.get ,x) (unless (hash-ref ready x #f) (reject! x))]
      [_ (walk e)]))

  ;; result! : datum? symbol? -> void?
  ;;   Follow only the final expression of a single-result ANF block.
  (define (result! e x)
    (match e
      [`(call $unsafe-flvector-ref ,v ,(? index-offset))
       (set! has-load? #t)
       (hash-set! producers x #t)
       (walk v)]
      [(or (? arithmetic?) (? literal))
       (hash-set! producers x #t)
       (walk e)]
      [`(local.get ,y)
       (link! x y)
       (link! y x)
       (operand! e)]
      [`(block $anf-rhs-region (result (ref eq)) ,body ... ,last)
       (in-region (lambda () (for-each walk body) (result! last x)))]
      [`(block (result (ref eq)) ,body ... ,last)
       (for-each walk body)
       (result! last x)]
      [_ (reject! x) (walk e)]))

  ;; walk : datum? -> void?
  ;;   Check all assignments and uses, including cold arms and closure captures.
  (define (walk e)
    (match e
      [`(local ,x (ref eq)) (hash-set! declared x #t)]
      [`(local.set ,x ,v)
       (cond
         [(equal? v (Undefined))
          ;; Only an initial prefill can disappear. It never makes a read
          ;; safe, and any later reset disqualifies this local everywhere.
          (when (hash-ref written x #f) (reject! x))]
         [else
          (result! v x)
          (unless (hash-ref ready x #f)
            (hash-set! ready x #t)
            (set! additions (cons x additions)))])
       (hash-set! written x #t)]
      [`(local.get ,x) (reject! x)]
      [`(,(or 'local.tee 'local.set) ,x . ,args) (reject! x) (for-each walk args)]
      [(? arithmetic?) (for-each operand! (cddr e))]
      [`(,(or 'call 'return_call) $unsafe-flvector-set! ,v ,(? index-offset) ,value)
       (walk v) (operand! value)]
      [`(,(or 'then 'else 'loop) . ,body) (in-region (lambda () (for-each walk body)))]
      [`(block ,(? symbol?) . ,body) (in-region (lambda () (for-each walk body)))]
      ;; A branch to a converted result block could supply a boxed result.
      ;; Only named branches to other blocks are supported. Exception edges
      ;; need a separate dominance proof.
      [`(,(or 'br 'br_if 'br_on_cast 'br_on_cast_fail 'br_on_null 'br_on_non_null) ,label . ,args)
       (unless (and (symbol? label) (not (eq? label '$anf-rhs-region))) (set! supported? #f))
       (for-each walk args)]
      [`(,(or 'br_table 'try 'try_table 'catch 'catch_all) . ,_) (set! supported? #f)]
      [(? pair?) (for-each walk (cdr e))]
      [_ (void)]))

  (walk f)
  ;; Either the entire component has a numeric source and no boxed uses,
  ;; or every copy keeps its original representation and object identity.
  (when (and supported? has-load? (positive? (hash-count copies)))
    (for ([x (in-hash-keys copies)] #:unless (hash-ref declared x #f))
      (reject! x))
    (spread! rejected)
    (spread! producers))
  ;; raw? : symbol? -> boolean?
  ;;   Never change a parameter, escaping binding or unproven local.
  (define (raw? x)
    (and (hash-ref declared x #f) (hash-ref producers x #f) (not (hash-ref rejected x #f))))
  (if (and supported? has-load? (for/or ([x (in-hash-keys producers)]) (raw? x)))
      (rewrite-function f raw?)
      f))

;; rewrite-function : list? (symbol? -> boolean?) -> list?
;;   Preserve statement order and all ordinary Racket value boundaries.
(define (rewrite-function f raw?)
  ;; Cap the duplicated cold paths. One scratch suffices because the other
  ;; operand must be a plain local or literal and guards cannot nest.
  (define scratch-free?
    (not (for/or ([part (in-list (cddr f))])
           (match part
             [`(,(or 'param 'local) $flvector.operand . ,_) #t]
             [_ #f]))))
  (define guards 0)

  ;; operand : datum? -> (or/c #f list?)
  ;;   Only forward already evaluated locals and fresh literals.
  (define (operand e)
    (match e
      [`(local.get ,(? raw?)) e]
      [_ (literal e)]))

  ;; array : datum? -> list?
  ;;   Use the same cast and storage as the unsafe runtime primitives.
  (define (array v)
    `(struct.get $FlVector $arr (ref.cast (ref $FlVector) ,(rewrite v))))

  ;; unbox : list? -> list?
  ;;   Extract the value of a proven flonum or a successful checked call.
  (define (unbox e)
    `(struct.get $Flonum $v (ref.cast (ref $Flonum) ,e)))

  ;; guarded : symbol? list? list? -> (or/c #f list?)
  ;;   Evaluate a boxed input once. On a type error preserve the primitive,
  ;;   argument positions and the original boxed input for the diagnostic.
  (define (guarded op x y)
    (define left (operand x))
    (define other (if left y x))
    (and scratch-free? (< guards 8)
         (or left (operand y))
         (match other
           [`(local.get ,_) #t]
           [`(struct.get ,_ ,_ (ref.cast (ref ,_) (local.get ,_))) #t]
           [_ #f])
         (let ([tmp '(local.get $flvector.operand)])
           (set! guards (add1 guards))
           `(block (result f64)
                   (local.set $flvector.operand ,other)
                   ;; Each checked binary flonum primitive raises on a non-flonum.
                   ;; Only the error path needs to reconstruct the boxed arguments.
                   (if (i32.eqz (ref.test (ref $Flonum) ,tmp))
                       (then (drop (call ,op ,(if left (rewrite x) tmp)
                                             ,(if left tmp (rewrite y))))
                             (unreachable)))
                   (,(hash-ref binary-ops op)
                    ,(or left (unbox tmp)) ,(or (operand y) (unbox tmp)))))))

  ;; result : datum? -> list?
  ;;   Change the result type along the proven path, retaining checked calls
  ;;   for operands whose types are unknown.
  (define (result e)
    (match e
      [`(call $unsafe-flvector-ref ,v ,i)
       `(array.get $F64Array ,(array v) (i32.const ,(index-offset i)))]
      [`(block $anf-rhs-region (result (ref eq)) ,body ... ,last)
       `(block $anf-rhs-region (result f64) ,@(map rewrite body) ,(result last))]
      [`(block (result (ref eq)) ,body ... ,last)
       `(block (result f64) ,@(map rewrite body) ,(result last))]
      [`(call $flsqrt ,x) #:when (operand x)
       ;; Unlike generic sqrt, flsqrt returns a NaN for a negative input.
       `(f64.sqrt ,(operand x))]
      [`(call ,op ,x ,y)
       (cond
         [(and (operand x) (operand y)) `(,(hash-ref binary-ops op) ,(operand x) ,(operand y))]
         [else (or (guarded op x y) (unbox (rewrite e)))])]
      [_ (or (operand e) (unbox (rewrite e)))]))

  ;; rewrite : datum? -> datum?
  ;;   Rebox only at remaining boxed consumers, including checked arithmetic.
  (define (rewrite e)
    (match e
      [`(local ,(? raw? x) (ref eq)) `(local ,x f64)]
      [`(local.set ,(? raw? x) ,v)
       (if (equal? v (Undefined)) '(nop) `(local.set ,x ,(result v)))]
      [`(local.get ,(? raw?)) `(struct.new $Flonum (i32.const 0) ,e)]
      [`(,(or 'call 'return_call) $unsafe-flvector-set! ,v ,(? index-offset i) ,value)
       #:when (operand value)
       (define store
         `(block (result (ref eq))
                 (array.set $F64Array ,(array v) (i32.const ,(index-offset i)) ,(operand value))
                 (global.get $void)))
       (if (eq? (car e) 'return_call) `(return ,store) store)]
      [(? pair?) (cons (car e) (map rewrite (cdr e)))]
      [_ e]))
  (define revised (rewrite f))
  (cond
    [(zero? guards) revised]
    [else
     (define-values (decls body)
       (splitf-at (cddr revised)
                  (lambda (e) (and (pair? e) (memq (car e) '(type export import param result local))))))
     `(func ,(cadr revised) ,@decls (local $flvector.operand (ref eq)) ,@body)]))

(module+ test
  (require rackunit)
  (define load0 '(call $unsafe-flvector-ref (local.get $v) (ref.i31 (i32.const 0))))
  (define store1 '(return_call $unsafe-flvector-set! (local.get $v) (ref.i31 (i32.const 2)) (local.get $y)))
  (define header '(func $f (param $v (ref eq)) (result (ref eq))))
  (define locals '((local $x (ref eq)) (local $y (ref eq))))
  (define init `(local.set $x ,(Undefined)))
  (define read-x `(local.set $x ,load0))
  (define square '(local.set $y (call $fl*/2 (local.get $x) (local.get $x))))

  (test-case "a scoped expression keeps its local and block result unboxed"
    (define input
      `(,@header ,@locals ,init
        (local.set $y (block $anf-rhs-region (result (ref eq))
                             ,read-x (call $flsqrt (local.get $x))))
        ,store1))
    (check-match (specialize-function input)
      `(func $f ,_ ,_ (local $x f64) (local $y f64) (nop)
             (local.set $y (block $anf-rhs-region (result f64)
                                  (local.set $x (array.get $F64Array ,_ (i32.const 0)))
                                  (f64.sqrt (local.get $x))))
             (return (block (result (ref eq))
                            (array.set $F64Array ,_ (i32.const 1) (local.get $y))
                            (global.get $void))))))

  (test-case "prefills, unproven branches and escaping values stay boxed"
    (for ([body (in-list
                 (list `(,init (if (i32.const 0) (then ,read-x)) ,square ,store1)
                       `(,read-x ,init ,square ,store1)
                       `(,read-x (drop (call $observe (local.get $x))) ,square ,store1)
                       `(,read-x (drop (local.tee $x (local.get $v))) ,square ,store1)))])
      (check-match (specialize-function `(,@header ,@locals ,@body))
                   `(func $f ,_ ,_ (local $x (ref eq)) . ,_))))
  (test-case "loop transfers use one representation for the entire cycle"
    (define copy '(local.set $y (local.get $x)))
    (define cycle `(loop $again ,copy (local.set $x (local.get $y)) (br_if $again (i32.const 0))))
    (check-match (specialize-function `(,@header ,@locals ,read-x ,copy ,cycle ,store1))
                 `(func $f ,_ ,_ (local $x f64) (local $y f64) ,_ ,copy ,cycle ,_))
    (for ([extra (in-list '((drop (call $observe (local.get $y)))
                            (local.set $v (local.get $y))
                            (if (i32.const 0) (then (local.set $y (local.get $v))))))])
      (define input `(,@header ,@locals ,read-x ,copy ,cycle ,extra ,store1))
      (check-eq? (specialize-function input) input)))

  (test-case "guarded division reads a captured operand once and preserves its position"
    (define capture '(struct.get $Closure1 $free0 (ref.cast (ref $Closure1) (local.get $v))))
    (define input
      `(,@header ,@locals ,read-x (local.set $y (call $fl//2 ,capture (local.get $x))) ,store1))
    (check-match (specialize-function input)
      `(func $f ,_ ,_ ,_ ,_ (local $flvector.operand (ref eq)) ,_
             (local.set $y
               (block (result f64) (local.set $flvector.operand ,capture)
                      (if (i32.eqz (ref.test (ref $Flonum) (local.get $flvector.operand)))
                          (then (drop (call $fl//2 (local.get $flvector.operand)
                                            (struct.new $Flonum (i32.const 0) (local.get $x))))
                                (unreachable)))
                      (f64.div ,_ (local.get $x))))
             ,_)))

  (test-case "a failed right operand check cannot supply the arithmetic result"
    (define diff '(local.set $y (call $fl-/2 (local.get $x) (local.get $v))))
    (check-match (specialize-function `(,@header ,@locals ,read-x ,diff ,store1))
      `(func $f ,_ ,_ ,_ ,_ ,_ ,_
             (local.set $y
               (block (result f64) (local.set $flvector.operand (local.get $v))
                      (if ,_ (then (drop (call $fl-/2 (struct.new $Flonum ,_ (local.get $x))
                                               (local.get $flvector.operand)))
                                   (unreachable)))
                      (f64.sub (local.get $x) ,_)))
             ,_)))

  (test-case "effectful operands keep their checked call"
    (define op '(local.set $y (call $fl-/2 (local.get $x) (call $effect))))
    (check-match (specialize-function `(,@header ,@locals ,read-x ,op ,store1))
      `(func $f ,_ ,_ ,_ ,_ ,_
             (local.set $y (struct.get $Flonum $v (ref.cast (ref $Flonum)
                                                   (call $fl-/2 ,_ (call $effect))))) ,_)))

  (test-case "a branch can supply a boxed result to its target"
    (define input
      `(,@header ,@locals
        (local.set $y (block $anf-rhs-region (result (ref eq))
                             (br $anf-rhs-region (local.get $v)) ,load0))
        ,store1))
    (check-eq? (specialize-function input) input)))
