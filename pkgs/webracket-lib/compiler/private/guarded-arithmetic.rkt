#lang racket/base

(require racket/match "wasm-utils.rkt" "discarded-arithmetic.rkt" "numeric-vectors.rkt")
(provide specialize-arithmetic-chains)

;; Each intermediate is either a normal Racket value and an unused f64,
;; or a null reference and a raw f64. Racket values are non-null. No NaN
;; payload, signed zero or numeric tag is reserved for this convention.
(define materialize
  '(func $chain-box (param $v (ref null eq)) (param $d f64) (result (ref eq))
     (if (result (ref eq)) (ref.is_null (local.get $v))
         (then (struct.new $Flonum (i32.const 0) (local.get $d)))
         (else (ref.as_non_null (local.get $v))))))

;; Use the same host operation and negative test as $sqrt. In particular,
;; -0.0 and NaN follow the real-valued path. Keep exact and complex cases
;; and promotion of negative inputs in the ordinary runtime.
(define chain-sqrt
  '(func $chain-sqrt (param $v (ref null eq)) (param $d f64) (result (ref eq))
     (if (ref.is_null (local.get $v))
         (then
          (if (i32.eqz (f64.lt (local.get $d) (f64.const 0.0)))
              (then (return (struct.new $Flonum (i32.const 0)
                                        (call $js-raw-math-sqrt (local.get $d))))))))
     (return_call $sqrt (call $chain-box (local.get $v) (local.get $d)))))

;; sqrt-local : datum? -> (or/c #f list?)
;;   Recognize a single already evaluated argument in either call position.
(define (sqrt-local w)
  (match w
    [`(,(or 'call 'return_call) $sqrt ,(and v (list 'local.get _))) v]
    [_ #f]))

(define operations
  '(($chain-add f64.add $+/2)
    ($chain-sub f64.sub $-/2)
    ($chain-mul f64.mul $*/2)))

;; chain-helper : symbol? symbol? symbol? -> datum?
;;   Execute the original binary operation once. Rebuild boxes on a guard miss.
(define (chain-helper name op fallback)
  ;; floating? : symbol? -> datum?
  ;;   Accept a raw payload or a boxed flonum.
  (define (floating? x)
    `(i32.or (ref.is_null (local.get ,x)) (ref.test (ref $Flonum) (local.get ,x))))
  ;; payload : symbol? symbol? -> datum?
  ;;   Extract the validated operand without changing its bits.
  (define (payload x d)
    `(if (result f64) (ref.is_null (local.get ,x))
         (then (local.get ,d))
         (else ,(flonum-payload `(local.get ,x)))))
  `(func ,name (param $x (ref null eq)) (param $a f64)
               (param $y (ref null eq)) (param $b f64)
               (result (ref null eq) f64)
     ;; The front end starts a variadic sum with exact zero. In particular
     ;; (+ 0 -0.0) must preserve the sign of the right operand.
     ,@(if (eq? op 'f64.add)
           `((if (i32.and (ref.eq (local.get $x) ,(Imm 0)) (ref.is_null (local.get $y)))
                 (then (return (ref.null eq) (local.get $b)))))
           '())
     (if (i32.and ,(floating? '$x) ,(floating? '$y))
         (then (return (ref.null eq) (,op ,(payload '$x '$a) ,(payload '$y '$b)))))
     (call ,fallback (call $chain-box (local.get $x) (local.get $a))
                     (call $chain-box (local.get $y) (local.get $b)))
     (f64.const 0)))

;; operation : datum? -> (or/c symbol? #f)
;;   Recognize only complete, non-tail binary calls with generic semantics.
(define (operation w)
  (match w
    ;; The exact-one seed of a nonfinite product must take the generic
    ;; path. No product with an immediate operand can hit our f64 guard.
    [(list 'call (or '$*/2 '$loop-fx-mul) x y)
     (and (not (and (pair? x) (eq? (car x) 'ref.i31)))
          (not (and (pair? y) (eq? (car y) 'ref.i31)))
          '$chain-mul)]
    [(list 'call (or '$+/2 '$loop-fx-add) _ _) '$chain-add]
    [(list 'call (or '$-/2 '$loop-fx-sub) _ _) '$chain-sub]
    [_ #f]))

;; comparison-op : symbol? -> (or/c #f symbol?)
;;   Map generic binary comparisons to their two-flonum operation.
(define (comparison-op op)
  (case op
    [($=/2) 'f64.eq] [($</2) 'f64.lt] [($<=/2) 'f64.le]
    [($>/2) 'f64.gt] [($>=/2) 'f64.ge]
    [else #f]))

;; literal-comparison : datum? -> (or/c #f list?)
;;   Restrict speculation to evaluated locals and fresh literals.
(define (literal-comparison w)
  (match w
    [`(,(or 'call 'return_call) ,op ,x ,y)
     #:when (comparison-op op)
     (match* (x y)
       [(`(local.get ,id) `(struct.new $Flonum (i32.const 0) (f64.const ,v)))
        (list id (comparison-op op) v #f)]
       [(`(struct.new $Flonum (i32.const 0) (f64.const ,v)) `(local.get ,id))
        (list id (comparison-op op) v #t)]
       [(_ _) #f])]
    [_ #f]))

;; specialize-comparisons : list? -> list?
;;   Forward a private guarded result straight to an adjacent comparison.
;;   Otherwise guard the local and leave the generic call on a miss.
(define (specialize-comparisons f)
  (define reads (make-hasheq))
  (define writes (make-hasheq))
  (let scan ([w f])
    (when (pair? w)
      (case (car w)
        [(local.get) (hash-update! reads (cadr w) add1 0)]
        [(local.set local.tee)
         (unless (and (pair? (cddr w)) (equal? (caddr w) (Undefined)))
           (hash-update! writes (cadr w) add1 0))])
      (for-each scan (cdr w))))
  ;; compare : list? datum? -> datum?
  ;;   Preserve operand order, including for unordered comparisons.
  (define (compare info raw)
    (match-define (list _ op v left?) info)
    (define lit `(f64.const ,v))
    `(select (result (ref eq)) (global.get $true) (global.get $false)
             ,(if left? `(,op ,lit ,raw) `(,op ,raw ,lit))))
  ;; fuse : datum? -> (or/c #f datum?)
  ;;   Keep the producer guard and run its fallback once in the same order.
  (define (fuse w)
    (match w
      [`(block (block (local.set ,x
                        (if (result (ref eq)) ,guard
                            (then (struct.new $Flonum (i32.const 0) ,raw))
                            (else ,slow))))
               (local.set ,dest ,call))
       (define info (literal-comparison call))
       (and info (eq? (car call) 'call) (eq? (car info) x)
            (= (hash-ref reads x 0) 1) (= (hash-ref writes x 0) 1)
            `(local.set ,dest
               (if (result (ref eq)) ,guard
                   (then ,(compare info raw))
                   (else (call ,(cadr call)
                               ,@(if (cadddr info)
                                     (list (caddr call) slow)
                                     (list slow (cadddr call))))))))]
      [_ #f]))
  ;; walk : datum? -> datum?
  ;;   Do not specialize calls again inside their own fallback.
  (define (walk w)
    (cond
      [(not (pair? w)) w]
      [(and (eq? (car w) 'block) (fuse w)) => values]
      [(and (memq (car w) '(call return_call)) (literal-comparison w))
       => (lambda (info)
            (define x `(local.get ,(car info)))
            (define result
              `(if (result (ref eq)) (ref.test (ref $Flonum) ,x)
                   (then ,(compare info (flonum-payload x)))
                   (else (call ,@(cdr w)))))
            (if (eq? (car w) 'return_call) `(return ,result) result))]
      [else (map walk w)]))
  (walk f))

;; candidates : datum? hash? hash? -> (values boolean? boolean?)
;;   Favor products in reductions, vector updates and floating-point code.
;;   Avoid expanding the slow branches of already unboxed arithmetic.
(define (candidates f targets callers)
  (define comparison? #f)
  (define product? #f)
  (define consumer? #f)
  (define vector-read? #f)
  (define vector-write? #f)
  (define decline? #f)
  ;; scan : datum? -> void?
  ;;   Inspect only immediate operands at each node.
  (define (scan w)
    (when (and (pair? w) (not (and decline? comparison?)))
      (when (and (not comparison?) (memq (car w) '(call return_call))
                 (comparison-op (cadr w)) (literal-comparison w))
        (set! comparison? #t))
      (case (car w)
        [(drop)
         (define target (discarded-call-target w))
         (when target
           (hash-set! targets target #t)
           (hash-set! callers (cadr f) #t))]
        [(f64.add f64.sub f64.mul) (set! decline? #t)]
        [(call)
         (case (cadr w)
           [($*/2 $loop-fx-mul) (set! product? #t)]
           [($sin $cos $tan $exp $log) (set! consumer? #t)]
           [($vector-ref $loop-vector-ref $loop-vector-ref/i32) (set! vector-read? #t)]
           [($vector-set! $loop-vector-set! $loop-vector-set!/i32) (set! vector-write? #t)]
           ;; Integer division is strong evidence for an exact product.
           [($quotient $remainder $modulo) (set! decline? #t)])
         (when (and (operation w) (or (operation (caddr w)) (operation (cadddr w))))
           (set! consumer? #t))])
      (for-each scan (cdr w))))
  (scan f)
  (values (and product? (not decline?) (or consumer? (and vector-read? vector-write?)))
          comparison?))

;; rewrite-function : list? hash? -> list?
;;   Prove single use and dominance within one straight-line region. A second
;;   write, stack operand, escaping read or branch boundary rejects the local.
(define (rewrite-function f used)
  (define locals (make-hasheq))
  (define names (make-hasheq))
  (define stores (make-hasheq))
  (define reads (make-hasheq))
  (define eligible (make-hasheq))
  (define products (make-hasheq))
  (define nested-product? #f)
  (define region 0)
  ;; scan : datum? boolean? -> void?
  ;;   Visit definitions after their operands. Only anonymous blocks sequence
  ;;   their children transparently. Sibling branches cannot share facts.
  (define (scan w input?)
    (when (pair? w)
      (define op (operation w))
      (when (and input? (eq? op '$chain-mul)) (set! nested-product? #t))
      (case (car w)
        [(param local)
         (hash-set! names (cadr w) #t)
         (when (and (eq? (car w) 'local) (equal? (caddr w) '(ref eq)))
           (hash-set! locals (cadr w) #t))]
        [(local.get)
         (define x (cadr w))
         (cond
           [(hash-ref reads x #f) (hash-remove! eligible x)]
           [(and input? (equal? region (hash-ref stores x #f)))
            (define raw (string->symbol (format "$chain.~a" x)))
            (unless (hash-ref names raw #f) (hash-set! eligible x raw))])
         (hash-set! reads x #t)]
        [(local.set local.tee)
         (define x (cadr w))
         (define rhs (and (pair? (cddr w)) (caddr w)))
         (scan rhs #f)
         (cond
           [(or (hash-has-key? stores x) (hash-ref reads x #f) (eq? (car w) 'local.tee))
            (hash-remove! eligible x)
            (hash-set! stores x #f)]
           [(and (hash-ref locals x #f) (operation rhs))
            (when (eq? (operation rhs) '$chain-mul) (hash-set! products x #t))
            (hash-set! stores x region)]
           [(not (equal? rhs (Undefined))) (hash-set! stores x #f)])]
        [else
         (define boundary?
           (or (memq (car w) '(loop then else try catch catch_all try_table))
               (and (eq? (car w) 'block) (pair? (cdr w)) (symbol? (cadr w)))))
         (when boundary? (set! region (add1 region)))
         (define input (or op (and (memq (car w) '(call return_call)) (sqrt-local w))))
         (for ([v (in-list (cdr w))]) (scan v input))
         (when boundary? (set! region (add1 region)))])))
  (scan f #f)

  ;; raw-local : datum? -> (or/c symbol? #f)
  ;;   Identify a private payload read.
  (define (raw-local v)
    (and (pair? v) (eq? (car v) 'local.get) (hash-ref eligible (cadr v) #f)))
  ;; operand : datum? -> list?
  ;;   Produce precisely two stack values without duplicating evaluation.
  (define (operand v)
    (cond
      [(operation v) (list (chain v))]
      [(raw-local v) => (lambda (d) (list v `(local.get ,d)))]
      [else (list (rewrite v) '(f64.const 0))]))
  ;; chain : datum? -> datum?
  ;;   Keep the exact original grouping and sequence of operators.
  (define (chain w)
    (define name (operation w))
    (hash-set! used name #t)
    `(call ,name ,@(operand (caddr w)) ,@(operand (cadddr w))))
  ;; rewrite : datum? -> datum?
  ;;   Keep the raw value inside a chain and materialize it at the boundary.
  (define (rewrite w)
    (cond
      [(not (pair? w)) w]
      [(and (eq? (car w) 'local.set) (hash-ref eligible (cadr w) #f)
            (operation (caddr w)))
       (define x (cadr w))
       `(block (local.set ,(hash-ref eligible x) ,(chain (caddr w))) (local.set ,x))]
      [(and (memq (car w) '(call return_call)) (sqrt-local w) (raw-local (caddr w)))
       => (lambda (d)
            (hash-set! used '$chain-sqrt #t)
            `(,(car w) $chain-sqrt ,(caddr w) (local.get ,d)))]
      [(and (operation w)
            (or (operation (caddr w)) (operation (cadddr w))
                (raw-local (caddr w)) (raw-local (cadddr w))))
       `(call $chain-box ,(chain w))]
      [else (map rewrite w)]))
  (cond
    ;; A product elsewhere in the function does not justify expanding a
    ;; chain of unrelated additions (often indices or parser counters).
    [(not (or nested-product?
              (for/or ([x (in-hash-keys eligible)]) (hash-ref products x #f)))) f]
    [else
     (for*/list ([w (in-list f)]
                 [v (in-list
                     (cond
                       [(and (pair? w) (eq? (car w) 'local) (hash-ref eligible (cadr w) #f))
                        => (lambda (d) `((local ,(cadr w) (ref null eq)) (local ,d f64)))]
                       [else (list (rewrite w))]))])
       v)]))

;; specialize-arithmetic-chains : list? [procedure?] -> list?
;;   Share the materializer and only the arithmetic helpers used by this module.
(define (specialize-arithmetic-chains functions [approve-record? #f])
  (define used (make-hasheq))
  (define targets (make-hasheq))
  (define callers (make-hasheq))
  (define vector-candidates '())
  (define lowered
    (for/list ([f (in-list functions)])
      (cond
        [(eq? (car f) 'func)
         (define-values (chains? comparisons?) (candidates f targets callers))
         (define body (if chains? (rewrite-function f used) f))
         (when (and chains? (not (eq? f body)))
           (set! vector-candidates (cons (cadr f) vector-candidates)))
         (if comparisons? (specialize-comparisons body) body)]
        [else f])))
  (define out
    (if (hash-empty? targets) lowered
        (specialize-discarded-arithmetic lowered targets callers)))
  (if (hash-empty? used)
      out
      (let ([vectors (specialize-numeric-vectors out vector-candidates used approve-record?)])
        (cons materialize
              (append (for/list ([spec (in-list operations)] #:when (hash-ref used (car spec) #f))
                        (apply chain-helper spec))
                      (if (hash-ref used '$chain-sqrt #f) (list chain-sqrt) '())
                      vectors)))))

(module+ test
  (require rackunit (only-in racket/list last))

  (define lit '(struct.new $Flonum (i32.const 0) (f64.const 2.0)))
  (define guard '(ref.test (ref $Flonum) (local.get $x)))
  (define raw '(f64.add (f64.const 1.0) (f64.const 0.0)))
  (define boxed `(struct.new $Flonum (i32.const 0) ,raw))
  (define branch `(if (result (ref eq)) ,guard (then ,boxed) (else (call $fallback))))
  (define test-call `(call $>/2 (local.get $tmp) ,lit))
  (define pair-code
    `(block (block (local.set $tmp ,branch)) (local.set $answer ,test-call)))
  (test-case "a private result goes straight to its comparison, preserving the slow path"
    (check-equal?
     (specialize-comparisons pair-code)
     `(local.set $answer
        (if (result (ref eq)) ,guard
            (then (select (result (ref eq)) (global.get $true) (global.get $false)
                          (f64.gt ,raw (f64.const 2.0))))
            (else (call $>/2 (call $fallback) ,lit)))))
    (for ([other '((drop (local.get $tmp)) (local.set $tmp (local.get $x)))])
      (check-equal? (cadr (cadr (specialize-comparisons `(block ,pair-code ,other))))
                    `(block (local.set $tmp ,branch)))))
  (test-case "comparison guards never duplicate a call"
    (define expr `(call $</2 (call $effect) ,lit))
    (check-equal? (specialize-comparisons expr) expr))

  (define product '(call $*/2 (local.get $x) (local.get $y)))
  (define store `(local.set $t ,product))
  (define consumer '(call $+/2 (local.get $t) (local.get $x)))
  ;; worker : datum? ... -> list?
  ;;   Exercise local proofs independently of profitability.
  (define (worker . instructions)
    `(func $test (param $x (ref eq)) (param $y (ref eq)) (result (ref eq))
       (local $t (ref eq)) (local.set $t ,(Undefined)) ,@instructions))

  (test-case "only a dominated, private square root input can cross the boundary unboxed"
    (define root '(return_call $sqrt (local.get $t)))
    (define used (make-hasheq))
    (check-equal? (last (rewrite-function (worker store root) used))
                  '(return_call $chain-sqrt (local.get $t) (local.get $chain.$t)))
    (check-true (hash-ref used '$chain-sqrt))
    (for ([other '((drop (local.get $t)) (local.set $t (local.get $x)) (loop $again (nop)))])
      (define original (worker store other root))
      (check-eq? (rewrite-function original (make-hasheq)) original)))

  (define transformed (rewrite-function (worker store consumer) (make-hasheq)))
  (check-not-false (member '(local $t (ref null eq)) transformed))
  (check-not-false (member '(local $chain.$t f64) transformed))
  (check-equal? (last transformed)
                '(call $chain-box (call $chain-add (local.get $t) (local.get $chain.$t)
                                                   (local.get $x) (f64.const 0))))
  (for ([f (in-list
            (list (worker store '(call $cons (local.get $t) (local.get $x)))
                  (worker store '(call $+/2 (local.get $t) (local.get $t)))
                  (worker store '(local.set $t (local.get $x)) consumer)
                  (worker store '(drop (local.tee $t (local.get $y))) consumer)
                  (worker store '(loop $loop (nop)) consumer)
                  (worker store `(if (result (ref eq)) (i32.const 1)
                                     (then ,consumer) (else (local.get $y))))
                  (worker `(if (i32.const 1) (then ,store)) consumer)
                  (worker `(drop ,consumer) store '(local.get $x))))])
    (check-eq? (rewrite-function f (make-hasheq)) f)))
