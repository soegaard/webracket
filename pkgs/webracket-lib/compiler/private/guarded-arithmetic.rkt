#lang racket/base

(require racket/match "wasm-utils.rkt")
(provide specialize-arithmetic-chains)

;; Each intermediate is either a normal Racket value and an unused f64,
;; or a null reference and a raw f64. Racket values are non-null. No NaN
;; payload, signed zero or numeric tag is reserved for this convention.
(define materialize
  '(func $chain-box (param $v (ref null eq)) (param $d f64) (result (ref eq))
     (if (result (ref eq)) (ref.is_null (local.get $v))
         (then (struct.new $Flonum (i32.const 0) (local.get $d)))
         (else (ref.as_non_null (local.get $v))))))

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

;; profitable? : datum? -> boolean?
;;   Favor products in reductions, vector updates and floating-point code.
;;   Avoid expanding the slow branches of already unboxed arithmetic.
(define (profitable? f)
  (define product? #f)
  (define consumer? #f)
  (define vector-read? #f)
  (define vector-write? #f)
  (define decline? #f)
  ;; scan : datum? -> void?
  ;;   Inspect only immediate operands at each node.
  (define (scan w)
    (when (and (pair? w) (not decline?))
      (case (car w)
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
  (and product? (not decline?) (or consumer? (and vector-read? vector-write?))))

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
         (for ([v (in-list (cdr w))]) (scan v op))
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

;; specialize-arithmetic-chains : list? -> list?
;;   Share at most three guarded helpers and a materializer in a module.
(define (specialize-arithmetic-chains functions)
  (define used (make-hasheq))
  (define out
    (for/list ([f (in-list functions)])
      (if (and (eq? (car f) 'func) (profitable? f)) (rewrite-function f used) f)))
  (if (hash-empty? used)
      functions
      (cons materialize
            (append (for/list ([spec (in-list operations)] #:when (hash-ref used (car spec) #f))
                      (apply chain-helper spec))
                    out))))

(module+ test
  (require rackunit (only-in racket/list last))

  (define product '(call $*/2 (local.get $x) (local.get $y)))
  (define store `(local.set $t ,product))
  (define consumer '(call $+/2 (local.get $t) (local.get $x)))
  ;; worker : datum? ... -> list?
  ;;   Exercise local proofs independently of profitability.
  (define (worker . instructions)
    `(func $test (param $x (ref eq)) (param $y (ref eq)) (result (ref eq))
       (local $t (ref eq)) (local.set $t ,(Undefined)) ,@instructions))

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
