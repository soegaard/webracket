#lang racket/base

;; Specialize direct runtime calls in the folded Wasm of local loops.
;; Nested loops are visited as part of their outermost loop only.
(require racket/list "vector-loops.rkt" "arithmetic-intermediates.rkt" "fixnum-regions.rkt"
         racket/match "wasm-utils.rkt" "flonum-loop-state.rkt" "mixed-flonum-loop.rkt" "scalar-control.rkt"
         "bounded-induction.rkt" "fixnum-loop-state.rkt" "grouped-vector-reads.rkt" "vector-validation.rkt"
         "pending-calls.rkt" "recursive-flonums.rkt" "captured-flonums.rkt" "flonum-reductions.rkt"
         (only-in "parameters.rkt" current-debug-allocations? current-debug-procedures?)
         (only-in "immediates.rkt" most-negative-fixnum most-positive-fixnum
                  fixnum-shift))
(provide specialize-recursive-arithmetic optimize-numeric-loop numeric-loop-helpers shared-vector-helpers
         specialize-late-arithmetic specialize-uniform-fixnums specialize-vector-indices)

(define helpers
  '(($+/2         $loop-fl-add      f64.add)
    ($-/2         $loop-fl-sub      f64.sub)
    ($*/2         $loop-fl-mul      f64.mul)
    ($vector-ref  $loop-vector-ref  #f)
    ($vector-set! $loop-vector-set! #f)))

(define comparisons
  '(($=/2  $loop-fx-eq i32.eq   f64.eq)
    ($</2  $loop-fx-lt i32.lt_s f64.lt)
    ($<=/2 $loop-fx-le i32.le_s f64.le)
    ($>/2  $loop-fx-gt i32.gt_s f64.gt)
    ($>=/2 $loop-fx-ge i32.ge_s f64.ge)))

(define one (Imm 1))
(define two (Imm 2))

;; fixnum-candidate? : datum? -> boolean?
;;   Accept simple variable reads and tagged integer literals. In particular,
;;   a comparison against a boxed flonum can never take the integer path.
(define (fixnum-candidate? x)
  (match x
    [(list (or 'local.get 'global.get) _) #t]
    [(list 'ref.i31 (list 'i32.const (? exact-integer? n))) (even? n)]
    [_ #f]))

;; fixnum-literal? : datum? -> boolean?
;;   Require the canonical signed encoding. Other i31 immediates have odd tags.
(define (fixnum-literal? x)
  (match x
    [`(ref.i31 (i32.const ,(? exact-integer? n)))
     (and (even? n) (<= (imm most-negative-fixnum) n (imm most-positive-fixnum)))]
    [_ #f]))

;; fixnum-tags : (or/c #f 'left 'right) -> datum?
;;   Check the low bit of each operand whose tag is unknown.
(define (fixnum-tags known)
  (case known
    [(left)  '(local.get $y/tag)]
    [(right) '(local.get $x/tag)]
    [else    '(i32.or (local.get $x/tag) (local.get $y/tag))]))

;; comparison-helper : hash? symbol? symbol? symbol? symbol? [(or/c #f 'left 'right)] -> datum?
;;   Signed order is preserved by tagging. Check both low bits since other
;;   immediates, including booleans and characters, also inhabit i31.
(define (comparison-helper used target name op float-op [known #f])
  (define x '(local.get $x))
  (define y '(local.get $y))
  (define test-x `(ref.test (ref i31) ,x))
  (define test-y `(ref.test (ref i31) ,y))
  (define test (case known
                 [(left)  test-y]
                 [(right) test-x]
                 [else    `(i32.and ,test-x ,test-y)]))
  `(func ,name (param $x (ref eq)) (param $y (ref eq)) (result (ref eq))
     (local $x/tag i32) (local $y/tag i32)
     (if ,test
         (then
          (local.set $x/tag (i31.get_s (ref.cast (ref i31) (local.get $x))))
          (local.set $y/tag (i31.get_s (ref.cast (ref i31) (local.get $y))))
          (if (i32.eqz (i32.and ,(fixnum-tags known) (i32.const 1)))
              (then (return (select (result (ref eq)) ,(Imm #t) ,(Imm #f)
                                    (,op (local.get $x/tag) (local.get $y/tag))))))))
     ,@(if (and (not known) (hash-ref used float-op #f))
           `((if ,(flonum-pair-test x y)
                 (then (return (select (result (ref eq)) ,(Imm #t) ,(Imm #f)
                                       (,float-op ,(flonum-payload x) ,(flonum-payload y)))))))
           '())
     (return_call ,target (local.get $x) (local.get $y))))

;; unit-step-spec : symbol? -> (values symbol? symbol? exact-integer? symbol?)
;;   Share the operation, safe range and generic fallback across both forms.
(define (unit-step-spec name)
  (case name
    [($loop-fx-inc) (values 'i32.add 'i32.lt_s most-positive-fixnum '$+/2)]
    [($loop-fx-dec) (values 'i32.sub 'i32.gt_s most-negative-fixnum '$-/2)]))

;; unit-step-helper : symbol? -> datum?
;;   Keep binary arithmetic for non-fixnums and the overflowing endpoint.
(define (unit-step-helper name)
  (define-values (op safe? limit fallback) (unit-step-spec name))
  `(func ,name (param $x (ref eq)) (result (ref eq))
     (local $x/tag i32)
     (if (ref.test (ref i31) (local.get $x))
         (then
          (local.set $x/tag (i31.get_s (ref.cast (ref i31) (local.get $x))))
          (if (i32.and (i32.eqz (i32.and (local.get $x/tag) (i32.const 1)))
                       (,safe? (local.get $x/tag) (i32.const ,(imm limit))))
              (then (return (ref.i31 (,op (local.get $x/tag) (i32.const ,(imm 1)))))))))
     (return_call ,fallback (local.get $x) ,one)))

;; inline-unit-step : symbol? datum? -> datum?
;;   Re-read only a local. No operation on the fast path can change it.
(define (inline-unit-step name x)
  (define-values (op _safe? limit fallback) (unit-step-spec name))
  (define tag `(i31.get_s (ref.cast (ref i31) ,x)))
  `(block $done (result (ref eq))
     (block $slow
       (br_if $slow (i32.eqz (ref.test (ref i31) ,x)))
       (br_if $slow (i32.and ,tag (i32.const 1)))
       ;; Only one endpoint can overflow when stepping by one.
       (br_if $slow (i32.eq ,tag (i32.const ,(imm limit))))
       (br $done (ref.i31 (,op ,tag (i32.const ,(imm 1))))))
     (call ,fallback ,x ,one)))

;; fixnum-guards : (or/c #f 'left 'right) -> list?
;;   Keep both casts for the reference signature and short-circuit unknown inputs.
(define (fixnum-guards known)
  `(,@(for/list ([name '($x $y)] [side '(left right)] #:unless (eq? side known))
        `(br_if $slow (i32.eqz (ref.test (ref i31) (local.get ,name)))))
    (local.set $x/tag (i31.get_s (ref.cast (ref i31) (local.get $x))))
    (local.set $y/tag (i31.get_s (ref.cast (ref i31) (local.get $y))))
    (br_if $slow (i32.and ,(fixnum-tags known) (i32.const 1)))))

;; fixnum-product-helper : [(or/c #f 'left 'right)] -> datum?
;;   Multiply one tagged and one untagged operand in i64. The product is
;;   already tagged, so check the full signed i31 range before narrowing.
(define (fixnum-product-helper [known #f])
  (define bias (- (imm most-negative-fixnum)))
  `(func $loop-fx-mul (param $x (ref eq)) (param $y (ref eq)) (result (ref eq))
     (local $x/tag i32) (local $y/tag i32) (local $product/tag i64)
     (block $slow
       ,@(fixnum-guards known)
       (local.set $product/tag
         (i64.mul (i64.extend_i32_s (local.get $x/tag))
                  (i64.extend_i32_s (i32.shr_s (local.get $y/tag) (i32.const 1)))))
       (br_if $slow (i64.ge_u (i64.add (local.get $product/tag) (i64.const ,bias))
                              (i64.const ,(* 2 bias))))
       (return (ref.i31 (i32.wrap_i64 (local.get $product/tag)))))
     (return_call $*/2 (local.get $x) (local.get $y))))

;; twice-helper : -> datum?
;;   Double a tagged fixnum only when the product still fits. The signed
;;   tag already equals twice the integer, so test it against the untagged
;;   fixnum bounds with one biased unsigned comparison.
(define (twice-helper)
  (define bias (- most-negative-fixnum))
  (define span (+ bias most-positive-fixnum 1))
  `(func $loop-fx-twice (param $x (ref eq)) (result (ref eq))
     (local $x/tag i32)
     (if (ref.test (ref i31) (local.get $x))
         (then
          (local.set $x/tag (i31.get_s (ref.cast (ref i31) (local.get $x))))
          (if (i32.and (i32.eqz (i32.and (local.get $x/tag) (i32.const 1)))
                       (i32.lt_u (i32.add (local.get $x/tag) (i32.const ,bias))
                                 (i32.const ,span)))
              (then (return (ref.i31 (i32.add (local.get $x/tag) (local.get $x/tag))))))))
     (return_call $*/2 ,two (local.get $x))))

;; flonum-lt-helper : -> datum?
;;   Compare two flonums directly and defer all other operands to the runtime.
(define (flonum-lt-helper)
  (define x '(local.get $x))
  (define y '(local.get $y))
  `(func $loop-fl-lt (param $x (ref eq)) (param $y (ref eq)) (result (ref eq))
     (if ,(flonum-pair-test x y)
         (then (return (select (result (ref eq)) ,(Imm #t) ,(Imm #f)
                               (f64.lt ,(flonum-payload x) ,(flonum-payload y))))))
     (return_call $</2 ,x ,y)))

;; guarded-zero-helper : -> datum?
;;   Test tagged fixnums directly and let the runtime handle all other inputs.
(define (guarded-zero-helper)
  `(func $loop-zero (param $x (ref eq)) (result (ref eq))
     (local $x/tag i32)
     (if (ref.test (ref i31) (local.get $x))
         (then
          (local.set $x/tag (i31.get_s (ref.cast (ref i31) (local.get $x))))
          (if (i32.eqz (i32.and (local.get $x/tag) (i32.const 1)))
              (then (return (select (result (ref eq)) ,(Imm #t) ,(Imm #f)
                                    (i32.eqz (local.get $x/tag))))))))
     (return_call $zero? (local.get $x))))

;; shared-vector-helpers : hash? -> hash?
;;   Redirect other direct accesses only when a loop already pays for the
;;   checked helper. Keep its own runtime fallback outside this rewrite.
(define (shared-vector-helpers used)
  (for/hasheq ([target '($vector-ref $vector-set!)] #:when (hash-ref used target #f))
    (values target (cadr (assq target helpers)))))

;; literal-product-helper : symbol? -> datum?
;;   Preserve operand order, boxing the literal only for generic dispatch.
(define (literal-product-helper name)
  (define x '(local.get $x))
  (define y '(local.get $y))
  ;; ordered : datum? datum? -> list?
  ;;   Place the literal parameter on the same side as the source literal.
  (define (ordered a b)
    (if (eq? name '$mul-literal-left) (list a b) (list b a)))
  ;; product : datum? -> datum?
  ;;   Return a boxed product of two raw doubles.
  (define (product other)
    `(return (struct.new $Flonum (i32.const 0) (f64.mul ,@(ordered x other)))))
  `(func ,name ,@(ordered '(param $x f64) '(param $y (ref eq))) (result (ref eq))
     (local $y/tag i32)
     (if (ref.test (ref i31) ,y)
         (then
          (local.set $y/tag (i31.get_s (ref.cast (ref i31) ,y)))
          (if (i32.eqz (i32.and (local.get $y/tag) (i32.const 1)))
              (then
               ;; Exact zero absorbs even an infinite or NaN literal.
               (if (i32.eqz (local.get $y/tag)) (then (return ,y)))
               ,(product '(f64.convert_i32_s (i32.shr_s (local.get $y/tag) (i32.const 1)))))))
         (else
          (if (ref.test (ref $Flonum) ,y) (then ,(product (flonum-payload y))))))
     (return_call $*/2 ,@(ordered `(struct.new $Flonum (i32.const 0) ,x) y))))

;; literal-product-target : datum? -> (or/c #f symbol?)
;;   Accept only a fresh flonum constant paired with a single local read.
(define (literal-product-target w)
  (match w
    [`(,(or 'call 'return_call) ,(or '$*/2 '$loop-fl-mul)
       (struct.new $Flonum (i32.const 0) (f64.const ,_)) (local.get ,_))
     '$mul-literal-left]
    [`(,(or 'call 'return_call) ,(or '$*/2 '$loop-fl-mul)
       (local.get ,_) (struct.new $Flonum (i32.const 0) (f64.const ,_)))
     '$mul-literal-right]
    [_ #f]))

;; integer-source? : datum? -> boolean?
;;   Recognize cheap evidence for guarded arithmetic, never a type proof.
(define (integer-source? x)
  (match x
    [(list 'ref.i31 (list 'i32.const (? exact-integer? n))) (even? n)]
    [(list* 'call (or '$quotient '$remainder '$modulo '$length '$vector-length
                      '$bytes-length '$string-length '$loop-fx-inc '$loop-fx-dec
                      '$loop-fx-add '$loop-fx-sub) _) #t]
    [_ #f]))

;; floating-source? : datum? -> boolean?
;;   Avoid a second guard on values already produced by floating arithmetic.
(define (floating-source? x)
  (match x
    [(list* 'struct.new '$Flonum _) #t]
    [(list* 'call (or '$loop-fl-add '$loop-fl-sub '$loop-fl-mul
                      '$mul-literal-left '$mul-literal-right '$sqrt '$/2) _) #t]
    [_ #f]))

;; arithmetic-hints : datum? [(or/c #f symbol?)] -> hash?
;;   Collect local producer and consumer hints in one pass. A competing float
;;   hint wins regardless of traversal order. Reassignment is safe because
;;   helpers still check both actual arguments and the result range.
(define (arithmetic-hints f [self #f])
  (define hints (make-hasheq))
  (define products '())
  (define consumers (make-hasheq))
  (define floating? #f)
  ;; consume! : datum? -> void?
  ;;   Mark inputs to a non-unit sum, difference, or integer operation.
  (define (consume! x)
    (match x
      [`(local.get ,name) (hash-set! consumers name #t)]
      [_ (void)]))
  ;; note! : symbol? symbol? -> void?
  ;;   Associate a local name with a likely representation.
  (define (note! name kind)
    (unless (eq? (hash-ref hints name #f) 'float)
      (hash-set! hints name kind)))
  ;; operand! : datum? -> void?
  ;;   Record the local used as an index or integer operand.
  (define (operand! x)
    (match x
      [`(local.get ,name) (note! name 'integer)]
      [_ (void)]))
  (let scan ([w f])
    (when (pair? w)
      (case (car w)
        [(local.set local.tee)
         ;; Multiple-result stores can pop a value from the Wasm stack.
         (when (pair? (cddr w))
           (define rhs (caddr w))
           (cond
             [(and (pair? rhs) (eq? (car rhs) 'call) (eq? (cadr rhs) '$*/2))
              (set! products (cons (cadr w) products))]
             [(integer-source? rhs) (note! (cadr w) 'integer)]
             ;; A recursive result can justify a checked sum or difference.
             ;; Keep stronger evidence and never use this as a type proof.
             [(and self (pair? rhs) (eq? (car rhs) 'call) (eq? (cadr rhs) self))
              (unless (hash-has-key? hints (cadr w))
                (note! (cadr w) 'recursive))]
             [(floating-source? rhs) (note! (cadr w) 'float)]))]
        [(f64.const f64.add f64.sub f64.mul f64.div) (set! floating? #t)]
        [(call return_call)
         (case (cadr w)
           [($loop-fx-inc $loop-fx-dec $loop-fx-twice) (operand! (caddr w))]
           [($vector-ref $loop-vector-ref $vector-set! $loop-vector-set! $bytes-ref $bytes-set!)
            (operand! (cadddr w))
            (consume! (cadddr w))]
           [($quotient $remainder $modulo)
            (operand! (caddr w))
            (operand! (cadddr w))
            (consume! (caddr w))
            (consume! (cadddr w))]
           [($+/2 $-/2 $=/2 $</2 $<=/2 $>/2 $>=/2)
            (when (and (memq (cadr w) '($+/2 $-/2)) (not (equal? (cadddr w) one)))
              (consume! (caddr w))
              (consume! (cadddr w)))
            (when (integer-source? (caddr w)) (operand! (cadddr w)))
            (when (integer-source? (cadddr w)) (operand! (caddr w)))])])
      (for-each scan (cdr w))))
  ;; The wide multiply costs more than a unit step. Limit it to products
  ;; feeding other arithmetic or indices in workers with integer evidence.
  ;; In particular, a lone increment of a product is insufficient.
  (when (and (pair? products) (not floating?)
             (for/or ([hint (in-hash-values hints)]) (eq? hint 'integer)))
    (for ([name (in-list products)] #:when (hash-ref consumers name #f))
      (note! name 'product)))
  hints)

;; binary-fixnum-target : symbol? datum? datum? (or/c #f symbol?) hash? hash? -> (or/c #f symbol?)
;;   Select a shared checked operation from evidence about either operand
;;   or the result. An index calculation can live in a mixed numeric worker.
(define (binary-fixnum-target op a b dest hints used)
  ;; hint : datum? -> (or/c #f symbol?)
  ;;   Inspect only the immediate operand, keeping nested sums linear.
  (define (hint w)
    (cond
      [(eq? (car w) 'local.get) (hash-ref hints (cadr w) #f)]
      [(integer-source? w) 'integer]
      [(floating-source? w) 'float]
      [else #f]))
  (define left   (hint a))
  (define right  (hint b))
  (define result (hash-ref hints dest #f))
  (cond
    [(or (eq? left 'float) (eq? right 'float) (eq? result 'float)) #f]
    [(eq? op '$*/2) (and (eq? result 'product) '$loop-fx-mul)]
    [else
     (define helper (if (eq? op '$+/2) '$loop-fx-add '$loop-fx-sub))
     (and (or left right result (hash-ref used helper #f)) helper)]))

;; specialize-late-arithmetic : list? hash? -> list?
;;   Recheck flagged workers after unboxing and emit only surviving helpers.
(define (specialize-late-arithmetic functions used)
  (define pending (hash-ref used 'literal-products #f))
  (define updates (hash-ref used 'product-updates #f))
  (define fallbacks (hash-ref used 'numeric-fallbacks #f))
  (define requested (make-hasheq))
  (define late (hash-ref used 'late-arithmetic #f))
  (define regions (hash-ref used 'fixnum-regions #f))
  ;; rewrite : datum? -> datum?
  ;;   Keep the original argument positions and the tail-call convention.
  (define (rewrite w)
    (cond
      [(not (pair? w)) w]
      ;; Only skip the actual subtrees retained by earlier optimizations.
      ;; If an intervening pass rebuilt one, the usual checked rewrite is safe.
      [(and fallbacks (hash-has-key? fallbacks w)) w]
      [(literal-product-target w)
       => (lambda (target)
            (hash-set! requested target #t)
            (match-define (list kind _ a b) w)
            (if (eq? target '$mul-literal-left)
                (list kind target (cadddr a) b)
                (list kind target a (cadddr b))))]
      [else (map rewrite w)]))
  ;; rewrite-fixnums : datum? symbol? -> datum?
  ;;   Visit surviving calls only after unboxing has seen the original operators.
  ;;   The enclosing compiler has already emitted the earlier loop helpers.
  (define (rewrite-fixnums body mode)
    (define hints
      (case mode
        [(recursive-lt) (arithmetic-hints body (cadr body))]
        [(binary)       (arithmetic-hints body)]
        [else           (hasheq)]))
    ;; walk : datum? [(or/c #f symbol?)] -> datum?
    ;;   Retain the destination only for the immediate right-hand side.
    (define (walk w [dest #f])
      (cond
        [(or (not (pair? w)) (and fallbacks (hash-has-key? fallbacks w))) w]
        [else
         (match w
           [(list (and store (or 'local.set 'local.tee)) name rhs)
            (list store name (walk rhs name))]
           [(list 'call '$</2 (and a (list 'local.get _)) (? fixnum-literal? b))
            #:when (eq? mode 'recursive-lt)
            (inline-recursive-lt a b)]
           [(list (and kind (or 'call 'return_call)) (and op (or '$+/2 '$-/2 '$*/2)) x y)
            (define a (walk x))
            (define b (walk y))
            (define step? (and (not (eq? op '$*/2)) (equal? b one)))
            (define helper
              (if step?
                  (if (eq? op '$+/2) '$loop-fx-inc '$loop-fx-dec)
                  (binary-fixnum-target op a b dest hints used)))
            (define fresh? (and helper (not (hash-ref used helper #f))))
            (cond
              [(and step? fresh? (eq? kind 'call) (match a [`(local.get ,_) #t] [_ #f])
                    (hash-ref used (if (eq? op '$+/2) 'inline-inc 'inline-dec) #f))
               (inline-unit-step helper a)]
              [else
               (when fresh? (hash-set! requested helper #t))
               (if step? (list kind helper a) (list kind (or helper op) a b))])]
           [_ (map walk w)])]))
    (walk body))
  (cond
    [(not (or pending updates late regions)) functions]
    [else
     (define out
       (for/list ([f (in-list functions)])
         (define name (and (eq? (car f) 'func) (cadr f)))
         (define body
           (cond
             [(and pending (hash-ref pending name #f))
              (specialize-intermediates (rewrite f) (or fallbacks (hasheq)))]
             [(and updates (hash-ref updates name #f))
              (specialize-intermediates f (or fallbacks (hasheq)))]
             [else f]))
         (define mode (and late (hash-ref late name #f)))
         (define result (if mode (rewrite-fixnums body mode) body))
         (if (and regions (hash-ref regions name #f))
             (fuse-fixnum-regions result (or fallbacks (hasheq)))
             result)))
     (append (for/list ([name '($mul-literal-left $mul-literal-right)]
                        #:when (hash-ref requested name #f))
               (literal-product-helper name))
             (numeric-loop-helpers requested)
             out)]))

(define fixnum-sums '(($loop-fx-add i32.add $+/2) ($loop-fx-sub i32.sub $-/2)))

(define uniform-helpers
  (make-immutable-hasheq
   (append
    (list (cons '$loop-fx-mul fixnum-product-helper))
    (for/list ([spec (in-list fixnum-sums)])
      (match-define (list name op fallback) spec)
      (cons name (lambda (side) (recursive-fixnum-helper name op fallback side))))
    (for/list ([spec (in-list comparisons)])
      (match-define (list target name op float-op) spec)
      (cons name (lambda (side) (comparison-helper (hasheq) target name op float-op side)))))))

;; specialize-uniform-fixnums : list? list? list? -> list?
;;   Intersect the literal positions of every surviving direct call, including
;;   initializers and tail calls. Only replace private helpers in their own slots.
(define (specialize-uniform-fixnums functions modules entry)
  (define candidates (make-hasheq))
  (define live (make-hasheq))
  (define left  1)
  (define right 2)
  ;; scan : datum? boolean? -> void?
  ;;   Fused slow paths constrain the proof but cannot justify a rewrite alone.
  (define (scan w slow?)
    (when (pair? w)
      (case (car w)
        [(call return_call)
         (define name (cadr w))
         (define mask (hash-ref candidates name #f))
         (when mask
           (define common
             (match w
               [(list _ _ x y)
                (bitwise-and mask (bitwise-ior (if (fixnum-literal? x) left 0)
                                               (if (fixnum-literal? y) right 0)))]
               [_ 0]))
           (cond
             [(zero? common) (hash-remove! candidates name)]
             [else
              (hash-set! candidates name common)
              (unless slow? (hash-set! live name #t))]))]
        [(ref.func) (hash-remove! candidates (cadr w))])
      (define fallback?
        (or slow? (and (eq? (car w) 'block) (pair? (cdr w)) (eq? (cadr w) '$fx.done))))
      (for ([child (in-list w)] #:when (pair? child)) (scan child fallback?))))
  (unless (or (current-debug-allocations?) (current-debug-procedures?))
    (for ([f (in-list functions)])
      (when (and (eq? (car f) 'func)
                 (hash-has-key? uniform-helpers (cadr f)))
        (hash-set! candidates (cadr f) (bitwise-ior left right)))))
  (unless (hash-empty? candidates)
    (scan functions #f)
    (scan modules #f)
    (scan entry #f))
  (cond
    [(or (hash-empty? candidates) (hash-empty? live)) functions]
    [else
     (for/list ([f (in-list functions)])
       (define name (and (eq? (car f) 'func) (cadr f)))
       (define mask (and (hash-ref live name #f) (hash-ref candidates name #f)))
       (cond
         [mask
          (define generate (hash-ref uniform-helpers name))
          (generate (if (zero? (bitwise-and mask left)) 'right 'left))]
         [else f]))]))

;; numeric-loop-helpers : hash? -> (listof datum?)
;;   Emit each requested helper once, in stable order. Failed guards retain
;;   the runtime primitive's full numerical and contract behavior.
(define (numeric-loop-helpers used)
  (append
   (for/list ([spec (in-list fixnum-sums)]
              #:when (hash-ref used (car spec) #f))
     (apply recursive-fixnum-helper spec))
   (for/list ([name '($loop-fx-inc $loop-fx-dec)] #:when (hash-ref used name #f))
     (unit-step-helper name))
   (if (hash-ref used '$loop-fx-mul #f) (list (fixnum-product-helper)) '())
   (if (hash-ref used '$loop-fl-lt #f) (list (flonum-lt-helper)) '())
   (if (hash-ref used '$loop-fx-twice #f) (list (twice-helper)) '())
   (if (hash-ref used '$loop-zero #f) (list (guarded-zero-helper)) '())
   (for/list ([spec (in-list comparisons)] #:when (hash-ref used (car spec) #f))
     (apply comparison-helper used spec))
   (arithmetic-and-vector-helpers used)))

;; shared-flonum-payload : datum? -> datum?
;;   Call the local reader only after the two flonum checks succeed.
(define (shared-flonum-payload x)
  `(call $loop-fl-value ,x))

;; vector-core-name : symbol? -> (or/c #f symbol?)
;;   Give each private vector operation one shared unboxed entry.
(define (vector-core-name name)
  (case name
    [($loop-vector-ref)  '$loop-vector-ref/i32]
    [($loop-vector-set!) '$loop-vector-set!/i32]
    [else #f]))

;; literal-vector-index : datum? -> (or/c #f exact-integer?)
;;   Decode only complete calls. Stack operands can shift the index slot.
(define (literal-vector-index call)
  (match call
    [(or (list _ '$loop-vector-ref _ (? fixnum-literal? index))
         (list _ '$loop-vector-set! _ (? fixnum-literal? index) _))
     (arithmetic-shift (cadadr index) (- fixnum-shift))]
    [_ #f]))

(define range-locals
  '((local $of.i i32) (local $of.a (ref $Array))
    (local $vr.i i32) (local $vr.n i32)
    (local $vr.a (ref $Array)) (local $vr.b (ref $Array))
    (local $vr.va (ref eq)) (local $vr.vb (ref eq))))
;; A strided reduction emits its original loop as a sibling of its guard
;; directly in the function body. Avoid cloning that fallback.
(define reserved-range-locals (cons '$range.k (map cadr range-locals)))

;; specialize-vector-indices : list? list? list? -> list?
;;   Bypass the tagged entry only for an emitted private core. Retain the
;;   call kind and operand order, including nested reads in vectors or values.
(define (specialize-vector-indices functions modules entry)
  (define forms (list functions modules entry))
  (define cores
    (for/hasheq ([f (in-list functions)]
                 #:when (and (eq? (car f) 'func)
                             (memq (cadr f) '($loop-vector-ref/i32 $loop-vector-set!/i32))))
      (values (cadr f) #t)))
  ;; Track reads and writes independently. A surviving call (even one with
  ;; stack arguments) or a function reference keeps the original signature.
  (define bypassed (make-hasheq))
  (define live (make-hasheq))
  (define budget 3)
  (define validate (make-vector-validation-pass))
  (define group-available? (hash-has-key? cores '$loop-vector-ref/i32))
  ;; worker : datum? -> datum?
  ;;   Share the late vector traversal and declare only scratch locals used
  ;;   by successful proofs. Reuse those slots across disjoint loops.
  (define (worker f)
    (cond
      [(not (eq? (car f) 'func)) (walk f #f #f #f)]
      [else
       (define-values (head body)
         (splitf-at (cddr f) (lambda (s) (and (pair? s) (memq (car s) '(param local type export result))))))
       (define eligible?
         (not (for/or ([h (in-list head)])
                (and (memq (car h) '(param local)) (memq (cadr h) reserved-range-locals)))))
       (define used #f)
       ;; use! : symbol? -> void?
       ;;   Allocate the set lazily, after finding a profitable range.
       (define (use! name)
         (unless used (set! used (make-hasheq)))
         (hash-set! used name #t))
       (define-values (validation-locals rewritten)
         (validate head (lambda (observe) (walk-list body (and eligible? use!) #f observe))))
       (cond
         [(eq? body rewritten) f]
         [else
          (define scratch
            (if used (filter (lambda (d) (hash-has-key? used (cadr d))) range-locals) null))
          `(func ,(cadr f) ,@head ,@scratch ,@validation-locals ,@rewritten)])]))
  ;; walk-list : list? (or/c #f procedure?) (or/c #f procedure?) (or/c #f procedure?) -> list?
  ;;   Share unchanged instruction trees, especially in dynamic-only modules.
  (define (walk-list xs use! group! observe)
    (cond
      [(null? xs) xs]
      [else
       (define a (walk (car xs) use! group! observe))
       ;; The original loop follows its guard. Keep tracking wrapper liveness
       ;; there without generating an extra fast path on the slow branch.
       (define tail-observer
         (and observe
              (let ([e (car xs)])
                (not (and (pair? e) (eq? (car e) 'block) (pair? (cdr e))
                          (memq (cadr e) '($vr.exit $range.slow $stride.slow)))))
              observe))
       (define d (walk-list (cdr xs) use! group! tail-observer))
       (if (and (eq? a (car xs)) (eq? d (cdr xs))) xs (cons a d))]))
  ;; walk : datum? (or/c #f procedure?) (or/c #f procedure?) (or/c #f procedure?) -> datum?
  ;;   Still track literal calls and wrapper liveness in generated code,
  ;;   without analyzing cloned loops a second time.
  (define (walk w use! group! observe)
    (cond
      [(not (pair? w)) w]
      [observe
       (observe w (lambda (track?) (instruction w use! group! (and track? observe))))]
      [else (instruction w use! group! #f)]))
  ;; instruction : pair? (or/c #f procedure?) (or/c #f procedure?) (or/c #f procedure?) -> datum?
  ;;   Visit the final shape of generated loops before choosing shared accesses.
  (define (instruction w use! group! observe)
    (cond
      [(and use! (positive? budget) (eq? (car w) 'loop) (pair? (cdr w))
            (resumable-range w use!))
       => (lambda (fast)
            (set! budget (sub1 budget))
            ;; Permit one offset group inside the fast loop, without
            ;; attempting to specialize the generated range again.
            (walk-list fast #f use! observe))]
      [(and use! group-available? (eq? (car w) 'loop))
       (walk-list w use! use! observe)]
      [(and group! group-available? (eq? (car w) 'block) (group-offset-reads w))
       => (lambda (replacement)
            (set! group-available? #f)
            (group! '$of.i)
            (group! '$of.a)
            (walk-list replacement use! #f observe))]
      [(and use! (eq? (car w) 'block)
            (for/or ([child (in-list (cdr w))])
              (and (pair? child) (eq? (car child) 'block) (pair? (cdr child))
                   (memq (cadr child) '($range.slow $stride.slow)))))
       (walk-list w #f #f observe)]
      [(and (memq (car w) '(call return_call ref.func))
            (vector-core-name (cadr w)))
       => (lambda (core)
            (define name (cadr w))
            (define idx (and (not (eq? (car w) 'ref.func))
                             (hash-ref cores core #f)
                             (literal-vector-index w)))
            (cond
              [idx
               (hash-set! bypassed name #t)
               (list* (car w) core (walk (caddr w) use! group! observe)
                      `(i32.const ,idx) (walk-list (cddddr w) use! group! observe))]
              [else
               (hash-set! live name #t)
               (walk-list w use! group! observe)]))]
      [else (walk-list w use! group! observe)]))
  (cond
    [(or (hash-empty? cores) (current-debug-allocations?) (current-debug-procedures?))
     forms]
    [else
     (define rewritten (cons (map worker functions) (walk-list (cdr forms) #f #f #f)))
     ;; Wait until module initializers and entry code have also been visited.
     (for ([name (in-hash-keys live)]) (hash-remove! bypassed name))
     (cond
       [(hash-empty? bypassed) rewritten]
       [else
        (cons (for/list ([f (in-list (car rewritten))]
                         #:unless (and (eq? (car f) 'func) (hash-ref bypassed (cadr f) #f)))
                f)
              (cdr rewritten))])]))

;; arithmetic-and-vector-helpers : hash? -> (listof datum?)
;;   Generate the requested flonum and checked vector operations.
(define (arithmetic-and-vector-helpers used)
  (define requested
    (for/list ([spec (in-list helpers)] #:when (hash-ref used (car spec) #f))
      spec))
  ;; Smaller arithmetic helpers leave V8 more room to inline vector accesses.
  ;; Avoid the extra call in arithmetic-only modules and for a single operation.
  (define share?
    (and (or (hash-ref used '$vector-ref #f) (hash-ref used '$vector-set! #f))
         (>= (for/sum ([spec (in-list requested)] #:when (caddr spec)) 1) 2)))
  (define read-payload (if share? shared-flonum-payload flonum-payload))
  (define split? (not (or (current-debug-allocations?) (current-debug-procedures?))))
  (define operations
    (for/list ([spec (in-list requested)])
      (match-define (list target name op) spec)
      (define write? (eq? target '$vector-set!))
      (define args (cond [op '($x $y)] [write? '($v $i $val)] [else '($v $i)]))
      `(func ,name ,@(for/list ([arg (in-list args)]) `(param ,arg (ref eq)))
             (result (ref eq))
             ,@(cond
                 [op     (list (flonum-binary-fast-path op read-payload))]
                 [split? (vector-index-wrapper (vector-core-name name) write?)]
                 [else   (vector-access-fast-path write?)])
             (return_call ,target ,@(for/list ([arg (in-list args)]) `(local.get ,arg))))))
  (append
   (if share?
       `((func $loop-fl-value (param $v (ref eq)) (result f64)
               ,(flonum-payload '(local.get $v))))
       '())
   operations
   (for/list ([spec (in-list requested)] #:when (and split? (not (caddr spec))))
     (match-define (list target name _) spec)
     (vector-index-core (vector-core-name name) (eq? target '$vector-set!) target))))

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

;; simplify-straight-lines : datum? procedure? hash? procedure? (or/c hash? #f) -> datum?
;;   Value-number local copies in straight-line code. A successful read of
;;   a plain vector has no user hook. Even a write through an unknown alias
;;   kills all reads. Keep the saved local's version as it can be reassigned.
(define (simplify-straight-lines body eligible? replacements fresh producers)
  (define versions (make-hasheq))
  (define reads (make-hash))
  (define pending (make-hasheq))
  (define booleans (make-hasheq))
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
    (hash-clear! booleans)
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
      (define result (combine op (select! a) (select! b)))
      (when producers (hash-set! producers result #t))
      (hash-set! replacements call result)))
  ;; walk : datum? -> datum?
  ;;   Rewrite reads in execution order and plan delayed boxes.
  (define (walk w)
    (match w
      [(list 'local.set dst (list 'local.get src))
       (assign! dst (version src))
       w]
      [`(local.set ,dst (call ,op (local.get ,_) (local.get ,_)))
       #:when (assq op comparisons)
       (define id (gensym))
       (assign! dst id)
       (hash-set! booleans id #t)
       w]
      [`(local.set ,dst (call $eq? (local.get ,a) (local.get ,b)))
       #:when (and (hash-ref booleans (version a) #f) (hash-ref booleans (version b) #f))
       (assign! dst (gensym))
       `(local.set ,dst
          (select (result (ref eq)) ,(Imm #t) ,(Imm #f) (ref.eq (local.get ,a) (local.get ,b))))]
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

;; specialize-affine-rhs : datum? procedure? procedure? -> datum?
;;   Fuse the representation of (+ offset (* index scale)), keeping both
;;   rounding points. The private product cannot be observed outside the RHS.
(define (specialize-affine-rhs rhs eligible? fresh)
  (match rhs
    [`(block $anf-rhs-region (result (ref eq))
             (local.set ,tmp ,(== (Undefined)))
             (block (result (ref eq))
                    (block (local.set ,tmp
                            (call $loop-fl-mul (local.get ,index)
                                  (struct.new $Flonum (i32.const 0) ,(and scale (list 'f64.const _))))))
                    (call $loop-fl-add (struct.new $Flonum (i32.const 0) ,(and offset (list 'f64.const _)))
                          (local.get ,tmp))))
     #:when (and (not (eq? index tmp)) (eligible? tmp))
     (define tag (fresh 'i32))
     (define guard
       `(if (result i32) (ref.test (ref i31) (local.get ,index))
            (then (i32.eqz (i32.and (local.tee ,tag (i31.get_s (ref.cast (ref i31) (local.get ,index))))
                                    (i32.const 1))))
            (else (i32.const 0))))
     ;; Exact zero times even an infinity or NaN is exact zero. Adding
     ;; that zero preserves the offset, including its sign for -0.0.
     (define value
       `(if (result f64) (i32.eqz (local.get ,tag))
            (then ,offset)
            (else (f64.add ,offset
                           (f64.mul (f64.convert_i32_s (i32.shr_s (local.get ,tag) (i32.const 1)))
                                    ,scale)))))
     `(if (result (ref eq)) ,guard
          (then (struct.new $Flonum (i32.const 0) ,value))
          (else ,rhs))]
    [_ rhs]))

;; comparison-tree : datum? procedure? -> (or/c #f datum?)
;;   Recognize at most eight consecutive arithmetic bindings ending in a
;;   comparison. Each intermediate must flow into that comparison exactly
;;   once. Keep the entire sequence as the fallback, including error order.
(define (comparison-tree w private-use?)
  (define pending (make-hasheq))
  (define leaves (make-hasheq))
  (define guard #f)
  ;; operand : symbol? -> datum?
  ;;   Consume a private intermediate or guard a distinct input local.
  (define (operand x)
    (cond
      [(hash-ref pending x #f) =>
       (lambda (value) (hash-remove! pending x) value)]
      [else
       (define ref `(local.get ,x))
       (unless (hash-has-key? leaves x)
         (hash-set! leaves x #t)
         (define test `(ref.test (ref $Flonum) ,ref))
         (set! guard (if guard `(i32.and ,guard ,test) test)))
       (flonum-payload ref)]))
  (let walk ([form w] [depth 0])
    (match form
      [`(block (block (local.set ,dst (call ,op (local.get ,a) (local.get ,b)))) ,rest)
       (define instr (case op [($+/2) 'f64.add] [($-/2) 'f64.sub]
                            [($*/2) 'f64.mul] [($/2) 'f64.div] [else #f]))
       (and instr (< depth 8) (private-use? dst)
            (let ([value `(,instr ,(operand a) ,(operand b))])
              (and (not (hash-has-key? leaves dst))
                   (begin (hash-set! pending dst value) (walk rest (add1 depth))))))]
      [`(local.set ,out (call ,op (local.get ,a) (local.get ,b)))
       (define cmp (assq op comparisons))
       (and cmp (>= depth 2)
            (let ([test `(,(cadddr cmp) ,(operand a) ,(operand b))])
              (and (hash-empty? pending)
                   `(if ,guard
                        (then (local.set ,out (select (result (ref eq)) ,(Imm #t) ,(Imm #f) ,test)))
                        (else ,w)))))]
      [_ #f])))

;; leading-length : datum? hash? -> (or/c #f datum?)
;;   Only move a length read that runs unconditionally on loop entry. A local
;;   cannot be rebound by a callback, and changing elements cannot resize it.
(define (leading-length loop assigned)
  (match loop
    [`(loop ,_ ,forms ...)
     (let first ([xs forms])
       (match xs
         [(cons (or '(result (ref eq)) `(local.set ,_ ,(== (Undefined)))) rest) (first rest)]
         [(cons (list* 'block body) _) (first body)]
         [(cons `(local.set ,_ ,(and len `(call $vector-length (local.get ,v)))) _)
          (and (not (hash-has-key? assigned v)) len)]
         [_ #f]))]
    [_ #f]))

;; optimize-numeric-loop : datum? hash? procedure? procedure? [list? hash? hash? hash?] -> datum?
;;   Keep fixnum-first arithmetic in loops without flonum evidence. This
;;   profitability heuristic never substitutes for the runtime type guards.
(define (optimize-numeric-loop body used private-locals fresh [initial '()]
                               [producers #f] [loops #f] [combined #f])
  (define floats? #f)
  (define vectors? #f)
  (define increments? #f)
  (define unary-step? #f)
  (define outer-label (match body [(list* 'loop label _) label] [_ #f]))
  (define nested? #f)
  (define back-edges 0)
  (define countdown-uses #f)
  ;; record-use! : symbol? (or/c 'test 'step) -> void?
  ;;   Record the two uses in either order during the existing loop scan.
  (define (record-use! name use)
    (unless countdown-uses (set! countdown-uses (make-hasheq)))
    (define previous (hash-ref countdown-uses name #f))
    (cond
      [(not previous) (hash-set! countdown-uses name use)]
      [(not (eq? previous use)) (hash-set! countdown-uses name 'both)]))
  ;; countdown? : symbol? -> boolean?
  ;;   Sharing a local is a cost hint. The helper must check its current value.
  (define (countdown? name)
    (and countdowns? (eq? (hash-ref countdown-uses name #f) 'both)))
  (define reads (make-hasheq))
  (define assigned (make-hasheq))
  (define numeric-results (make-hasheq))
  ;; A use in another branch is a cost hint, never a proof. The helper
  ;; still checks both current operands and the signed i31 result.
  (define integer-uses #f)
  ;; note-integer! : datum? -> void?
  ;;   Record only direct local reads at exact-integer argument positions.
  (define (note-integer! arg)
    (match arg
      [`(local.get ,name)
       (unless integer-uses (set! integer-uses (make-hasheq)))
       (hash-set! integer-uses name #t)]
      [_ (void)]))
  (define replacements (make-hasheq))
  (define private #f)
  ;; record-fallback! : datum? -> void?
  ;;   Keep boxed fallback code out of the late literal multiplication pass.
  (define (record-fallback! original)
    (hash-set! (hash-ref! used 'numeric-fallbacks make-hasheq) original #t))
  ;; specialize-loop : datum? -> datum?
  ;;   Only guarded scalar loops retain the original boxed loop.
  (define (specialize-loop original)
    (define result (specialize-flonum-loop original initial private fresh loops))
    (when (and (not (eq? result original)) (eq? (car result) 'if))
      (record-fallback! original))
    result)
  (define tree-budget 2)
  ;; private-use? : symbol? -> boolean?
  ;;   Exclude reassigned temporaries, shared results and loop parameters.
  (define (private-use? x)
    (and (= 1 (hash-ref assigned x 0)) (eligible? x)))
  (define affine-budget 4)
  ;; eligible? : symbol? -> boolean?
  ;;   Exclude bindings that might be read outside this loop.
  (define (eligible? x)
    (and private (hash-has-key? private x) (= 1 (hash-ref reads x 0))))
  ;; scan : datum? -> void?
  ;;   Count local uses across all branches, including inner loops.
  (define (scan w)
    (when (pair? w)
      (match w
        [(list (or 'local.set 'local.tee) dst rhs)
         (hash-update! assigned dst (if (equal? rhs (Undefined)) values add1) 0)
         (match rhs
           [(list* 'call (and op (or '$vector-ref '$+/2 '$-/2 '$*/2 '$/2)) _)
            (hash-set! numeric-results dst op)]
           [(list 'call (or '$add1 '$sub1) _) (set! unary-step? #t)]
           [_ (void)])]
        [(list* 'loop _)
         (unless (eq? w body) (set! nested? #t))]
        [(list 'br label)
         (when (eq? label outer-label) (set! back-edges (add1 back-edges)))]
        [(list 'call '$zero? (list 'local.get name))
         (record-use! name 'test)]
        [(list 'call '$-/2 (list 'local.get name) (== one))
         (record-use! name 'step)]
        [(list 'local.get x) (hash-update! reads x add1 0)]
        [(list* 'struct.new '$Flonum _) (set! floats? #t)]
        [(list* (or 'call 'return_call) (or '$vector-ref '$vector-set!) _ index _)
         (set! vectors? #t)
         (note-integer! index)]
        [(list* (or 'call 'return_call) (or '$bytes-ref '$bytes-set!) _ index _)
         (note-integer! index)]
        [(list* (or 'call 'return_call)
                (or '$arithmetic-shift '$bitwise-and/2 '$bitwise-ior/2 '$bitwise-xor/2 '$bitwise-not)
                args)
         (for-each note-integer! args)]
        [(list (or 'call 'return_call) '$+/2 (? fixnum-candidate?) (== one))
         (set! increments? #t)]
        [_ (void)])
      (for-each scan w)))
  ;; rewrite : datum? [symbol?] -> datum?
  ;;   Request helpers only for calls that survive the product rewrite.
  (define (rewrite w [destination #f])
    (match w
      [(? (lambda (x) (hash-has-key? replacements x))) (hash-ref replacements w)]
      [`(block (block (local.set ,_ (call ,(or '$+/2 '$-/2 '$*/2 '$/2) ,_ ,_))) ,_)
       #:when (and vectors? (not floats?) (positive? tree-budget))
       ;; Without flonum literals the fallback already uses ordinary
       ;; arithmetic. Keep its original calls to avoid duplicating subtrees.
       (cond
         [(comparison-tree w private-use?) =>
          (lambda (tree) (set! tree-budget (sub1 tree-budget)) tree)]
         [else (map rewrite w)])]
      [(list 'local.set dst (and rhs (list* 'block '$anf-rhs-region _)))
       (define ordinary (rewrite rhs))
       (define specialized
         (if (and private (positive? affine-budget))
             (specialize-affine-rhs ordinary eligible? fresh)
             ordinary))
       (unless (eq? ordinary specialized)
         (record-fallback! ordinary)
         (set! affine-budget (sub1 affine-budget))
         (when (and producers (eligible? dst)) (hash-set! producers specialized #t)))
       `(local.set ,dst ,specialized)]
      [`(local.set ,dst ,rhs)
       `(local.set ,dst ,(rewrite rhs dst))]
      [(list 'call '$modulo (and v (list 'local.get name))
             (list 'ref.i31 (and divisor/tag (list 'i32.const (? exact-integer? p)))))
       ;; Limit code growth to sums reduced by a positive literal fixnum.
       ;; The producer is a cost hint, never a proof of the dividend's type.
       #:when (and (even? p) (<= (imm 1) p (imm most-positive-fixnum))
                   (eq? (hash-ref numeric-results name #f) '$+/2)
                   (= (hash-ref assigned name 0) 1))
       (define rem/tag (fresh 'i32))
       (define x/tag `(i31.get_s (ref.cast (ref i31) ,v)))
       ;; Scaling both operands by two leaves the remainder already tagged.
       ;; A negative remainder needs one addition to implement modulo.
       `(block $ok (result (ref eq))
          (block $slow
            (br_if $slow (i32.eqz (ref.test (ref i31) ,v)))
            (br_if $slow (i32.and ,x/tag (i32.const 1)))
            (local.set ,rem/tag (i32.rem_s ,x/tag ,divisor/tag))
            (br $ok (ref.i31 (select (i32.add (local.get ,rem/tag) ,divisor/tag)
                                     (local.get ,rem/tag)
                                     (i32.lt_s (local.get ,rem/tag) (i32.const 0))))))
          ,w)]
      [(list 'call '$zero? (and x (list 'local.get (? countdown?))))
       (hash-set! used '$loop-zero #t)
       (list 'call '$loop-zero x)]
      [(list 'call '$-/2 (and x (list 'local.get (? countdown?))) (== one))
       (hash-set! used '$loop-fx-dec #t)
       (list 'call '$loop-fx-dec x)]
      [(list (and kind (or 'call 'return_call)) '$+/2 (? fixnum-candidate? x) (== one))
       (hash-set! used '$loop-fx-inc #t)
       (list kind '$loop-fx-inc x)]
      [(list (and kind (or 'call 'return_call)) '$+/2
             (and x (list 'local.get a)) (and y (list 'local.get b)))
       #:when (and integer-uses (not floats?)
                   (not (hash-has-key? flonum-seeds a))
                   (not (hash-has-key? flonum-seeds b))
                   (or (and destination (hash-ref integer-uses destination #f)
                            (= (hash-ref assigned destination 0) 1))
                       (and (hash-ref integer-uses a #f) (hash-ref integer-uses b #f)))
                   (not (current-debug-allocations?)) (not (current-debug-procedures?)))
       (hash-set! used '$loop-fx-add #t)
       (list kind '$loop-fx-add x y)]
      [(list* (and kind (or 'call 'return_call)) target args)
       (define spec (assq target helpers))
       (define cmp (and (or vectors? increments?) (assq target comparisons)))
       (define callee
         (cond
           ;; Prefer comparisons in loops with evidence of integer indexing.
           [(and cmp (andmap fixnum-candidate? args))
            (hash-set! used target #t)
            ;; A profitability hint only. The helper still tests both inputs.
            (when (and vectors?
                       (for/or ([x (in-list args)])
                         (and (eq? (car x) 'local.get) (hash-ref numeric-results (cadr x) #f))))
              (hash-set! used (cadddr cmp) #t))
            (cadr cmp)]
           [(and spec (or floats? (not (caddr spec))))
            (hash-set! used target #t)
            (cadr spec)]
           [else target]))
       (list* kind callee (map rewrite args))]
      [(? pair?) (map rewrite w)]
      [_ w]))
  (scan body)
  ;; Keep simple loops small, even when another optimization requests a rewrite.
  (define countdowns?
    (and outer-label (or nested? (> back-edges 1)) countdown-uses
         (for/or ([use (in-hash-values countdown-uses)]) (eq? use 'both))))
  ;; A vector loop can have an integer index and a flonum accumulator.
  ;; Keep the index eligible even when both occur in the same reduction.
  (define flonum-seeds (make-hasheq))
  (for ([store (in-list initial)])
    (match store
      [`(local.set ,name (struct.new $Flonum . ,_)) (hash-set! flonum-seeds name #t)]
      [_ (void)]))
  ;; Try literal-seeded reductions before registering helpers. The cold
  ;; fallback can use the original calls without pulling in extra functions.
  (define seeded? (and (not vectors?) (not (hash-empty? flonum-seeds))))
  (define seeded
    (and seeded?
         (begin
           (set! private (private-locals))
           (specialize-loop body))))
  (cond
    [(and seeded (not (eq? seeded body))) seeded]
    [(and seeded? increments? (not nested?) (= back-edges 1)
          (<= (length initial) 16) (<= (hash-count private) 96)
          (not (current-debug-allocations?)) (not (current-debug-procedures?))
          (let ([mixed (specialize-mixed-loop body initial private reads assigned fresh)])
            (and (not (eq? mixed body)) mixed))) => values]
    [(and (not floats?) (not vectors?) (not seeded?)
          (or unary-step? (>= (hash-count numeric-results) 2))
          (specialize-fixnum-loop body initial private-locals fresh)) => values]
    [(or vectors? floats?)
     (unless private (set! private (private-locals)))
     (define simplified
       (simplify-straight-lines body (lambda (x) (and floats? (eligible? x))) replacements fresh combined))
     (define len (and vectors? (leading-length simplified assigned)))
     (define cached (and len (fresh '(ref eq))))
     (when len (hash-set! replacements len `(local.get ,cached)))
     (define ordinary (rewrite simplified))
     (cond
       [len
        `(block ,@(if (equal? (caddr body) '(result (ref eq))) '((result (ref eq))) '())
                (local.set ,cached ,len) ,ordinary)]
       [(and floats? (not vectors?) (not seeded?) (pair? initial))
        (specialize-loop ordinary)]
       [else ordinary])]
    ;; Prove the counter before registering helpers. Only surviving calls
    ;; request declarations, including calls from other loops in this module.
    [(and increments? (match initial [`((local.set ,_ (ref.i31 (i32.const ,_)))) #t] [_ #f])
          (not (current-debug-procedures?)) (not (current-debug-allocations?))
          (match body
            [`(loop ,(? symbol?) (result ,_) ,_ ...) #f]
            [(list* 'loop (? symbol?) _) #t]
            [_ #f]))
     (define label (cadr body))
     (define-values (prep fast)
       (lower-bounded-induction (cons 'block (cddr body)) initial (private-locals) fresh label))
     (if (null? prep)
         (rewrite body)
         `(block ,@prep (loop ,label ,@(map rewrite (cdr fast)))))]
    [(or increments? countdowns?) (rewrite body)]
    [else body]))

;; recursive-fixnum-helper : symbol? symbol? symbol? [(or/c #f 'left 'right)] -> datum?
;;   Add or subtract tagged fixnums. Their sum/difference fits i32, but
;;   must round-trip through signed i31 before it can be returned.
(define (recursive-fixnum-helper name op fallback [known #f])
  `(func ,name (param $x (ref eq)) (param $y (ref eq)) (result (ref eq))
     (local $x/tag i32) (local $y/tag i32) (local $result/tag i32)
     (block $slow
       ,@(fixnum-guards known)
       (local.set $result/tag (,op (local.get $x/tag) (local.get $y/tag)))
       (br_if $slow (i32.ne (local.get $result/tag) (i31.get_s (ref.i31 (local.get $result/tag)))))
       (return (ref.i31 (local.get $result/tag))))
     (return_call ,fallback (local.get $x) (local.get $y))))

;; inline-recursive-lt : datum? datum? -> (or/c datum? #f)
;;   Only duplicate stable reads. A literal must already be a signed tagged
;;   fixnum, since comparing the raw i32 bypasses ref.i31 truncation.
(define (inline-recursive-lt a b)
  ;; tagged : datum? -> (or/c datum? #f)
  ;;   Read a local after its i31 guard, or use the literal's tagged bits.
  (define (tagged v)
    (match v
      [`(local.get ,_) `(i31.get_s (ref.cast (ref i31) ,v))]
      [(? fixnum-literal?) (cadr v)]
      [_ #f]))
  (define x (tagged a))
  (define y (tagged b))
  (cond
    [(not (and x y)) #f]
    [else
     (define locals (filter (lambda (v) (eq? (car v) 'local.get)) (list a b)))
     (define tags
       (cond
         [(null? locals) #f]
         [(pair? (cdr locals)) `(i32.or ,x ,y)]
         [else (tagged (car locals))]))
     (and tags
          `(block $done (result (ref eq))
             (block $slow
               ,@(for/list ([v (in-list locals)])
                   `(br_if $slow (i32.eqz (ref.test (ref i31) ,v))))
               (br_if $slow (i32.and ,tags (i32.const 1)))
               (br $done (select (result (ref eq)) ,(Imm #t) ,(Imm #f) (i32.lt_s ,x ,y))))
             (call $</2 ,a ,b)))]))

;; specialize-recursive-arithmetic : list? hash? [hash?] -> list?
;;   Local loops miss recursive workers that tail-call a continuation and
;;   pass fresh callbacks to themselves. Follow their code references once.
;;   This is a profitability filter only. The helpers guard both operands.
(define (specialize-recursive-arithmetic functions used [scalar-prefixes (hasheq)])
  (define edges (make-hasheq))
  (define selected (make-hasheq))
  (define lt-counts (make-hasheq))
  ;; Count ordinary and tail sites together, even across workers. An earlier
  ;; optimization may consume a site, so this can conservatively miss a win.
  (define increments 0)
  (define decrements 0)
  (define control (make-hasheq))
  (define indexed-tail (make-hasheq))
  (define vector-workers (make-hasheq))
  (define instrumented? (or (current-debug-allocations?) (current-debug-procedures?)))
  (define flonum-workers '())
  (define leaves (make-hasheq))
  (define pending-leaves null)
  (define index-callbacks (make-hasheq))
  ;; record-builder! : datum? -> void?
  ;;   A fresh callback passed directly to a builder receives an exact index.
  ;;   Its boxed argument would always miss the flonum entry guard.
  (define (record-builder! call)
    (when (memq (cadr call) '($build-list $build-vector $build-string))
      (match call
        [(list _ _ _ (list* 'struct.new (or '$Closure1 '$Closure2 '$Closure3)
                             _ _ _ _ (list 'ref.func target) _))
         (hash-set! index-callbacks target #t)]
        [_ (void)])))
  (define worker-entries (make-hasheq))
  (define roots '())
  (for ([f (in-list functions)] #:when (eq? (car f) 'func))
    (define name (cadr f))
    (define refs '())
    (define recursive? #f)
    (define invokes? #f)
    (define identity-test? #f)
    (define binary-call? #f)
    (define eq-call? #f)
    (define self-tail? #f)
    (define self-call? #f)
    (define bitwise-update? #f)
    (define increment? #f)
    (define local-product? #f)
    (define flonum-seed? #f)
    (define shared-reads 0)
    (define indexed-reads 0)
    (define late-mode #f)
    (define unit-step? #f)
    (define arithmetic-sites 0)
    (let scan ([x f])
      (when (pair? x)
        ;; Rewriting here would hide arithmetic from later loop optimizations.
        (when (and (memq (car x) '(call return_call)) (not instrumented?))
          ;; Reuse discovery to skip workers that cannot form a chain.
          (when (memq (cadr x) '($+/2 $-/2 $*/2 $loop-fx-add $loop-fx-sub
                                 $loop-fx-mul $loop-fx-inc $loop-fx-dec))
            (set! arithmetic-sites (add1 arithmetic-sites)))
          (when (literal-product-target x)
            (hash-set! (hash-ref! used 'literal-products make-hasheq) name #t))
          (case (cadr x)
            [($+/2 $-/2)
             (cond
               [(equal? (cadddr x) one)
                (set! unit-step? #t)
                (if (eq? (cadr x) '$+/2)
                    (set! increments (add1 increments))
                    (set! decrements (add1 decrements)))
                (unless late-mode (set! late-mode 'steps))]
               [else (set! late-mode 'binary)])]
            [($bitwise-ior/2 $bitwise-and/2 $bitwise-xor/2) (set! bitwise-update? #t)]
            [($*/2) (set! late-mode 'binary)]))
        (case (car x)
          [(local.set)
           (when (match x [`(local.set ,_ (struct.new $Flonum (i32.const 0) (f64.const ,_))) #t]
                          [_ #f])
             (set! flonum-seed? #t))]
          [(call)
           (record-builder! x)
           (when (eq? (cadr x) name) (set! self-call? #t))
           (case (cadr x)
             [($*/2 $loop-fl-mul)
              (when (match x [`(call ,_ (local.get ,_) (local.get ,_)) #t] [_ #f])
                (set! local-product? #t))]
             [($+/2)
              (when (match x [`(call ,_ (local.get ,_) ,(== one)) #t] [_ #f])
                (set! increment? #t))]
             [($vector-ref $loop-vector-ref)
              (match x
                [`(call $vector-ref ,_ (local.get ,_)) (set! indexed-reads (add1 indexed-reads))]
                [`(call $loop-vector-ref ,_ (local.get ,_)) (set! shared-reads (add1 shared-reads))]
                [_ (void)])])
           (when (eq? (cadr x) '$eq?) (set! eq-call? #t))
           (when (eq? (cadr x) '$</2)
             (hash-update! lt-counts name add1 0))]
          [(select)
           (when (match x [(list 'select _ _ _ (list 'ref.eq _ _)) #t] [_ #f])
             (set! identity-test? #t))]
          [(call_ref)
           (when (eq? (cadr x) '$BinaryClosureCode) (set! binary-call? #t))]
          [(return_call_ref)
           (when (eq? (cadr x) '$ContinuationCode) (set! invokes? #t))]
          [(return_call)
           (record-builder! x)
           (when (eq? (cadr x) '$eq?) (set! eq-call? #t))
           (when (eq? (cadr x) name) (set! self-tail? #t))
           (cond
             [(eq? (cadr x) '$dispatch-unary) (set! invokes? #t)]
             [(and (eq? (cadr x) name)
                   (for/or ([a (in-list (cddr x))])
                     (and (pair? a) (eq? (car a) 'struct.new)
                          (memq (cadr a) '($Closure $Closure1 $Closure2 $Closure3 $ArrayClosure
                                          $Continuation $Continuation1 $Continuation2 $Continuation3
                                          $Continuation4 $Continuation5)))))
              (set! recursive? #t)])]
          [(ref.func) (set! refs (cons (cadr x) refs))])
        (for-each scan (cdr x))))
    ;; Record only uninstrumented direct scalar recurrences. Recheck their
    ;; uses after loop lowering and before inserting flonum guards.
    (when (and bitwise-update? (or self-call? self-tail?) (hash-has-key? scalar-prefixes name))
      (hash-set! (hash-ref! used 'recursive-bitwise make-hasheq) name
                 (hash-ref scalar-prefixes name)))
    ;; Defer until loop transformations have had their opportunity.
    (when (and (>= arithmetic-sites 2) (member '(result (ref eq)) (cddr f)))
      (hash-set! (hash-ref! used 'fixnum-regions make-hasheq) name #t))
    (when late-mode
      ;; Limit code growth to a single comparison in a non-tail scalar
      ;; recurrence. A unit step suggests integer arithmetic but proves
      ;; nothing about the operand. Recheck the surviving call and its tags.
      (define inline?
        (and self-call? (not self-tail?) unit-step? (eq? late-mode 'binary)
             (not flonum-seed?) (zero? indexed-reads) (zero? shared-reads)
             (hash-has-key? scalar-prefixes name) (= 1 (hash-ref lt-counts name 0))))
      (hash-set! (hash-ref! used 'late-arithmetic make-hasheq) name
                 (if inline? 'recursive-lt late-mode)))
    (when (and local-product? flonum-seed? (not instrumented?))
      (hash-set! (hash-ref! used 'product-updates make-hasheq) name #t))
    ;; Direct-call specialization can already have redirected some reads
    ;; to shared vector helpers. Count both kinds for this profitability test.
    (when (and self-tail? increment? (>= (+ indexed-reads shared-reads) 2)
               (not instrumented?) (hash-has-key? scalar-prefixes name))
      (hash-set! indexed-tail name #t))
    ;; A recursive worker may do its reads before the local loop that calls it.
    ;; Require repeated dynamic indices to justify adding a module-local helper.
    (when (and self-call? (not instrumented?) (hash-has-key? scalar-prefixes name))
      (cond
        [(and self-tail? (compress-pending-calls f))
         => (lambda (entry) (hash-set! worker-entries name entry))]
        [(>= indexed-reads 2) (hash-set! vector-workers name #t)]
        [(and (zero? indexed-reads) (not self-tail?) (analyze-flonum-recurrence f))
         => (lambda (plan)
              (define-values (entry worker) (emit-flonum-recurrence f plan))
              (hash-set! worker-entries name entry)
              (set! flonum-workers (cons worker flonum-workers)))]))
    (when (and (not self-call?) (not self-tail?) (not instrumented?)
               (hash-has-key? scalar-prefixes name))
      (define plan (analyze-captured-flonums f))
      (when plan (set! pending-leaves (cons (cons f plan) pending-leaves))))
    ;; Limit code growth to scalar workers consuming a binary callback.
    (define prefix (and binary-call? (hash-ref scalar-prefixes name #f)))
    (when (and (or identity-test? (and prefix (or eq-call? self-tail?))) (not instrumented?))
      (hash-set! control name prefix))
    (when (pair? refs) (hash-set! edges name refs))
    (when (and recursive? invokes?) (set! roots (cons name roots))))
  (when (= increments 1) (hash-set! used 'inline-inc #t))
  (when (= decrements 1) (hash-set! used 'inline-dec #t))
  ;; Resolve uses independently of definition order, emitting in source order.
  (for ([candidate (in-list (reverse pending-leaves))])
    (define f (car candidate))
    (define plan (cdr candidate))
    (define name (cadr f))
    (unless (hash-has-key? index-callbacks name)
      (define-values (entry worker) (emit-captured-flonums f plan))
      (hash-set! leaves name plan)
      (hash-set! worker-entries name entry)
      (set! flonum-workers (cons worker flonum-workers))))
  ;; visit! : symbol? -> void?
  ;;   Share the visited set across all roots, including cycles.
  (define (visit! name)
    (unless (hash-ref selected name #f)
      (hash-set! selected name #t)
      (for-each visit! (hash-ref edges name '()))))
  (for-each visit! roots)
  ;; Only remove a single-use helper. Count all selected callers, including
  ;; callbacks, and respect requests from previously specialized local loops.
  (define inline-lt?
    (and (not (hash-ref used '$</2 #f))
         (for/or ([name (in-list roots)]) (hash-has-key? lt-counts name))
         (= 1 (for/sum ([(name count) (in-hash lt-counts)]
                        #:when (hash-ref selected name #f))
                count))))
  ;; rewrite : datum? -> datum?
  ;;   Leave argument order, evaluation count and the generic fallback intact.
  (define (rewrite x)
    (match x
      [`(call ,(and op (or '$</2 '$+/2 '$-/2)) ,a ,b)
       (cond
         [(and inline-lt? (eq? op '$</2) (inline-recursive-lt a b)) => values]
         [else
          (define helper (case op [($</2) '$loop-fx-lt] [($+/2) '$loop-fx-add] [else '$loop-fx-sub]))
          (hash-set! used (if (eq? op '$</2) op helper) #t)
          `(call ,helper ,(rewrite a) ,(rewrite b))])]
      [(? pair?) (map rewrite x)]
      [_ x]))
  ;; rewrite-indexed : datum? -> datum?
  ;;   Share guarded arithmetic across the step and its index calculations.
  ;;   Only stable local reads and exact literals change calling convention.
  (define (rewrite-indexed body)
    ;; A read is a per-worker cost hint only. Branches or a later assignment
    ;; can change either operand, so the helper checks both actual tags.
    (define elements (make-hasheq))
    (let walk ([w body])
      (match w
        [`(local.set ,x (call ,(or '$vector-ref '$loop-vector-ref) ,_ ,_))
         (hash-set! elements x #t)
         (map walk w)]
        [`(call $+/2 (local.get ,x) ,(== one))
         (hash-set! used '$loop-fx-inc #t)
         `(call $loop-fx-inc (local.get ,x))]
        [`(call $*/2 ,(== two) (local.get ,x))
         (hash-set! used '$loop-fx-twice #t)
         `(call $loop-fx-twice (local.get ,x))]
        [`(call $</2 (local.get ,x) (local.get ,y))
         #:when (or (hash-ref elements x #f) (hash-ref elements y #f))
         (hash-set! used '$loop-fl-lt #t)
         `(call $loop-fl-lt (local.get ,x) (local.get ,y))]
        [`(call ,(and op (or '$</2 '$>=/2)) (local.get ,x) (local.get ,y))
         (hash-set! used op #t)
         `(call ,(if (eq? op '$</2) '$loop-fx-lt '$loop-fx-ge) (local.get ,x) (local.get ,y))]
        [(? pair?) (map walk w)]
        [_ w])))
  ;; rewrite-worker : datum? -> datum?
  ;;   Share the checked loop helper and leave its runtime fallback untouched.
  (define (rewrite-worker x)
    (match x
      [`(call $vector-ref ,v ,i)
       (hash-set! used '$vector-ref #t)
       `(call $loop-vector-ref ,(rewrite-worker v) ,(rewrite-worker i))]
      [(list (and kind (or 'call 'return_call)) '$-/2 (list 'local.get v) (== one))
       (hash-set! used '$loop-fx-dec #t)
       `(,kind $loop-fx-dec (local.get ,v))]
      [(? pair?) (map rewrite-worker x)]
      [_ x]))
  (cond
    [(and (null? roots) (hash-empty? control) (hash-empty? vector-workers)
          (hash-empty? indexed-tail) (hash-empty? worker-entries))
     functions]
    [else
     (append
      (reverse flonum-workers)
      (for/list ([f (in-list functions)])
        (cond
          [(not (eq? (car f) 'func)) f]
          [(hash-ref worker-entries (cadr f) #f) => values]
          [(hash-ref selected (cadr f) #f) (rewrite f)]
          [else
           (define name (cadr f))
           (define body
             (if (hash-has-key? control name)
                 (simplify-scalar-control f (hash-ref control name))
                 f))
           (cond
             [(hash-has-key? vector-workers name)
              (define indexed (if (hash-has-key? indexed-tail name) (rewrite-indexed body) body))
              (group-vector-reads (rewrite-worker indexed))]
             [(hash-has-key? indexed-tail name) (rewrite-indexed body)]
             [(and (not (hash-empty? leaves)) (hash-has-key? scalar-prefixes name))
              (specialize-flonum-reduction body leaves)]
             [else body])])))]))
