#lang racket/base

;; Specialize direct runtime calls in the folded Wasm of local loops.
;; Nested loops are visited as part of their outermost loop only.
(require racket/match "wasm-utils.rkt")
(provide optimize-numeric-loop numeric-loop-helpers shared-vector-helpers)

(define helpers
  '(($+/2         $loop-fl-add      f64.add)
    ($-/2         $loop-fl-sub      f64.sub)
    ($*/2         $loop-fl-mul      f64.mul)
    ($vector-ref  $loop-vector-ref  #f)
    ($vector-set! $loop-vector-set! #f)))

;; shared-vector-helpers : hash? -> hash?
;;   Redirect other direct accesses only when a loop already pays for the
;;   checked helper. Keep its own runtime fallback outside this rewrite.
(define (shared-vector-helpers used)
  (for/hasheq ([target '($vector-ref $vector-set!)] #:when (hash-ref used target #f))
    (values target (cadr (assq target helpers)))))

;; numeric-loop-helpers : hash? -> (listof datum?)
;;   Emit each requested helper once, in stable order. Failed guards retain
;;   the runtime primitive's full numerical and contract behavior.
(define (numeric-loop-helpers used)
  (for/list ([spec (in-list helpers)] #:when (hash-ref used (car spec) #f))
    (match-define (list target name op) spec)
    (define write? (eq? target '$vector-set!))
    (define args (cond [op '($x $y)] [write? '($v $i $val)] [else '($v $i)]))
    `(func ,name ,@(for/list ([arg (in-list args)]) `(param ,arg (ref eq)))
           (result (ref eq))
           ,@(if op (list (flonum-binary-fast-path op)) (vector-access-fast-path write?))
           (return_call ,target ,@(for/list ([arg (in-list args)]) `(local.get ,arg))))))

;; A product keeps its original boxed local on the generic path. The flag
;; distinguishes this from the f64 path even for signed zero and NaNs.
(struct product (boxed flag raw))

;; produce : product? datum? -> datum?
;;   Multiply now, preserving evaluation and exception order. Initialize the
;;   non-nullable boxed local on both paths for Wasm definite assignment.
(define (produce p call)
  (match-define (product boxed flag raw) p)
  (match-define (list 'call '$*/2 x y) call)
  `(block
     (local.set ,flag ,(flonum-pair-test x y))
     (local.set ,boxed
       (if (result (ref eq)) (local.get ,flag)
           (then (local.set ,raw (f64.mul ,(flonum-payload x) ,(flonum-payload y)))
                 (global.get $void))
           (else ,call)))))

;; materialize : product? -> datum?
;;   Restore a delayed box only if the consumer needs generic arithmetic.
(define (materialize p)
  (match-define (product boxed flag raw) p)
  `(if (result (ref eq)) (local.get ,flag)
       (then (struct.new $Flonum (i32.const 0) (local.get ,raw)))
       (else (local.get ,boxed))))

;; combine : symbol? product? product? -> datum?
;;   Keep separate f64 operations and the original operand order.
(define (combine op a b)
  `(if (result (ref eq))
       (i32.and (local.get ,(product-flag a)) (local.get ,(product-flag b)))
       (then (struct.new $Flonum (i32.const 0)
                         (,(if (eq? op '$+/2) 'f64.add 'f64.sub)
                          (local.get ,(product-raw a)) (local.get ,(product-raw b)))))
       (else (call ,op ,(materialize a) ,(materialize b)))))

;; simplify-straight-lines : datum? procedure? hash? procedure? -> datum?
;;   Value-number local copies in straight-line code. A successful read of
;;   a plain vector has no user hook. Even a write through an unknown alias
;;   kills all reads. Keep the saved local's version as it can be reassigned.
(define (simplify-straight-lines body eligible? replacements fresh)
  (define versions (make-hasheq))
  (define reads (make-hash))
  (define pending (make-hasheq))
  ;; version : symbol? -> symbol?
  ;;   Use the local's own name for its value on entry to the region.
  (define (version x) (hash-ref versions x x))
  ;; assign! : symbol? symbol? -> void?
  ;;   Invalidate the previous product when a local is overwritten.
  (define (assign! dst id)
    (hash-remove! pending dst)
    (hash-set! versions dst id))
  ;; reset! : -> void?
  ;;   End the current straight-line region.
  (define (reset!)
    (hash-clear! versions)
    (hash-clear! reads)
    (hash-clear! pending))
  ;; select! : symbol? -> product?
  ;;   Record the store by instruction identity, leaving prefills and later
  ;;   assignments to the same local untouched.
  (define (select! name)
    (define p (product name (fresh 'i32) (fresh 'f64)))
    (define store (hash-ref pending name))
    (hash-set! replacements store (produce p (caddr store)))
    p)
  ;; consume! : datum? -> void?
  ;;   Require both products to dominate their sole use in this region.
  (define (consume! call)
    (match-define (list 'call op (list 'local.get a) (list 'local.get b)) call)
    (when (and (hash-has-key? pending a) (hash-has-key? pending b))
      (hash-set! replacements call (combine op (select! a) (select! b)))))
  ;; walk : datum? -> datum?
  ;;   Rewrite reads in execution order and plan delayed boxes.
  (define (walk w)
    (match w
      [(list 'local.set dst (list 'local.get src))
       (assign! dst (version src))
       w]
      [(list 'local.set dst
             (list 'call '$vector-ref (list 'local.get v) (list 'local.get i)))
       (define key (cons (version v) (version i)))
       (define prior (hash-ref reads key #f))
       (cond
         [(and prior (eq? (version (car prior)) (cdr prior)))
          (assign! dst (cdr prior))
          `(local.set ,dst (local.get ,(car prior)))]
         [else
          (define id (gensym))
          (assign! dst id)
          (hash-set! reads key (cons dst id))
          w])]
      [(list 'local.set dst (list 'call '$*/2 (list 'local.get _) (list 'local.get _)))
       (assign! dst (gensym))
       (when (eligible? dst) (hash-set! pending dst w))
       w]
      [(list 'local.set dst
             (and call (list 'call (or '$+/2 '$-/2) (list 'local.get _) (list 'local.get _))))
       (consume! call)
       (assign! dst (gensym))
       w]
      ;; A scoped binding RHS may yield the sum directly as a block result.
      [(list 'call (or '$+/2 '$-/2) (list 'local.get _) (list 'local.get _))
       (consume! w)
       w]
      ;; Only anonymous sequencing blocks are transparent. Start afresh
      ;; inside and after any other instruction, including branch arms,
      ;; loops, label joins, local.tee, stores and arbitrary calls.
      [(list* 'block (and result (list 'result _)) forms)
       (list* 'block result (map walk forms))]
      [(list* 'block (? pair?) _) (map walk w)]
      [(? pair?)
       (reset!)
       (begin0 (map walk w) (reset!))]
      [_ w]))
  (walk body))

;; optimize-numeric-loop : datum? hash? procedure? procedure? -> datum?
;;   Keep fixnum-first arithmetic in loops without flonum evidence. This
;;   profitability heuristic never substitutes for the runtime type guards.
(define (optimize-numeric-loop body used private-locals fresh)
  (define floats? #f)
  (define vectors? #f)
  (define reads (make-hasheq))
  (define replacements (make-hasheq))
  ;; scan : datum? -> void?
  ;;   Count local uses across all branches, including inner loops.
  (define (scan w)
    (when (pair? w)
      (match w
        [(list 'local.get x) (hash-update! reads x add1 0)]
        [(list* 'struct.new '$Flonum _) (set! floats? #t)]
        [(list* (or 'call 'return_call) (or '$vector-ref '$vector-set!) _) (set! vectors? #t)]
        [_ (void)])
      (for-each scan w)))
  ;; rewrite : datum? -> datum?
  ;;   Request helpers only for calls that survive the product rewrite.
  (define (rewrite w)
    (match w
      [(? (lambda (x) (hash-has-key? replacements x))) (hash-ref replacements w)]
      [(list* (and kind (or 'call 'return_call)) target args)
       (define spec (assq target helpers))
       (define callee
         (cond
           [(and spec (or floats? (not (caddr spec))))
            (hash-set! used target #t)
            (cadr spec)]
           [else target]))
       (list* kind callee (map rewrite args))]
      [(? pair?) (map rewrite w)]
      [_ w]))
  (scan body)
  (cond
    [(or vectors? floats?)
     (define private (and floats? (private-locals)))
     ;; eligible? : symbol? -> boolean?
     ;;   Exclude bindings that might be read outside this loop.
     (define (eligible? x)
       (and private (hash-has-key? private x) (= 1 (hash-ref reads x 0))))
     (rewrite (simplify-straight-lines body eligible? replacements fresh))]
    [else body]))
