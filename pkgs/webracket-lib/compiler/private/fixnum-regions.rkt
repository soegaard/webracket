#lang racket/base

(require racket/match "wasm-utils.rkt"
         (only-in "arithmetic-intermediates.rkt" head-store)
         (only-in "immediates.rkt" most-negative-fixnum most-positive-fixnum))
(provide fuse-fixnum-regions)

;; Match only fully applied, folded instructions. A stack operand cannot
;; be replayed on the slow path.
;; arithmetic? : datum? -> boolean?
;;   Recognize checked operations with a single boxed result.
(define (arithmetic? w)
  (match w
    [(list (or 'call 'return_call) (or '$loop-fx-add '$loop-fx-sub '$loop-fx-mul) _ _) #t]
    [(list (or 'call 'return_call) (or '$loop-fx-inc '$loop-fx-dec) _) #t]
    [_ #f]))

;; capture? : datum? -> boolean?
;;   Admit only the compiler's own closure reads. These slots are valid
;;   on worker entry and cannot change during pure fixnum arithmetic.
(define (capture? w)
  (match w
    [`(array.get $Free (local.get $free) (i32.const ,(? exact-nonnegative-integer?))) #t]
    [`(struct.get ,type ,field (ref.cast (ref ,type) (local.get $clos)))
     (case field
       [($free0) (and (memq type '($Closure1 $Closure2 $Closure3)) #t)]
       [($free1) (and (memq type '($Closure2 $Closure3)) #t)]
       [($free2) (eq? type '$Closure3)]
       [else #f])]
    [_ #f]))

;; fuse-fixnum-regions : list? hash? -> list?
;;   Keep tagged intermediates in locals until the first failed guard.
;;   Only successful, effect-free operations can precede a failure, so
;;   the original checked calls can restart in their original order.
(define (fuse-fixnum-regions f fallbacks)
  (define reads    (make-hasheq))
  (define writes   (make-hasheq))
  (define declared (make-hasheq))
  (define locals   (make-hasheq))
  (define region-limit 4)
  (define remaining region-limit)
  ;; Count even uses in protected subtrees and stack-consuming writes.
  (let scan ([w f])
    (when (pair? w)
      (case (car w)
        [(local param) (hash-set! declared (cadr w) #t)]
        [(local.get) (hash-update! reads (cadr w) add1 0)]
        [(local.set local.tee)
         (unless (match w [`(local.set ,_ ,(== (Undefined))) #t] [_ #f])
           (hash-update! writes (cadr w) add1 0))])
      (for-each scan (cdr w))))
  ;; private? : symbol? -> boolean?
  ;;   Only discard a store when its sole read is inside this region.
  (define (private? x)
    (and (= 1 (hash-ref reads x 0)) (= 1 (hash-ref writes x 0))))
  ;; attempt : datum? -> (or/c #f datum?)
  ;;   Follow a bounded number of stores and nested operations. Commit
  ;;   the scratch declarations only after all stored results are used.
  (define (attempt start)
    (let/ec miss
      (define steps   0)
      (define pending (make-hasheq))
      (define checked (make-hash))
      (define temps   null)
      (define code    null)
      (define saved   null)
      ;; guard! : datum? -> void?
      ;;   Leave the region if the condition holds.
      (define (guard! condition)
        (set! code (cons `(br_if $fx.slow ,condition) code)))
      ;; save! : symbol? datum? -> datum?
      ;;   Reuse scratch slots across disjoint regions of this worker.
      (define (save! type value)
        (define id (string->symbol (format "$fx.~a.~a" type (length temps))))
        (when (hash-has-key? declared id) (miss #f))
        (set! temps (cons `(local ,id ,type) temps))
        (set! code (cons `(local.set ,id ,value) code))
        `(local.get ,id))
      ;; leaf : datum? -> datum?
      ;;   Validate each distinct input once, including its immediate tag.
      (define (leaf v)
        (hash-ref! checked v
          (lambda ()
            (guard! `(i32.eqz (ref.test (ref i31) ,v)))
            (define tag (save! 'i32 `(i31.get_s (ref.cast (ref i31) ,v))))
            (guard! `(i32.and ,tag (i32.const 1)))
            tag)))
      ;; combine : symbol? datum? datum? -> datum?
      ;;   Check each intermediate before narrowing, even when a later
      ;;   operation would bring an overflowing result back into range.
      (define (combine op a b)
        (cond
          [(eq? op '$loop-fx-mul)
           (define bias (- (imm most-negative-fixnum)))
           (define product
             (save! 'i64 `(i64.mul (i64.extend_i32_s ,a)
                                   (i64.extend_i32_s (i32.shr_s ,b (i32.const 1))))))
           (guard! `(i64.ge_u (i64.add ,product (i64.const ,bias)) (i64.const ,(* 2 bias))))
           `(i32.wrap_i64 ,product)]
          [(and (eq? op '$loop-fx-add) (equal? a '(i32.const 0))) b]
          [else
           ;; Two signed i31 operands always fit an i32 sum or difference.
           (define instr (if (memq op '($loop-fx-add $loop-fx-inc)) 'i32.add 'i32.sub))
           (define tag (save! 'i32 `(,instr ,a ,b)))
           (guard! `(i32.ne ,tag (i31.get_s (ref.i31 ,tag))))
           tag]))
      ;; operand : datum? -> datum?
      ;;   Compute a signed tagged i32 or abandon the candidate.
      (define (operand v)
        (when (hash-ref fallbacks v #f) (miss #f))
        (match v
          [`(ref.i31 (i32.const ,(? exact-integer? n)))
           (unless (and (even? n) (<= (imm most-negative-fixnum) n (imm most-positive-fixnum)))
             (miss #f))
           `(i32.const ,n)]
          [`(local.get ,x)
           (cond
             [(hash-ref pending x #f) => (lambda (tag) (hash-remove! pending x) tag)]
             [else (leaf v)])]
          [(? capture?) (leaf v)]
          [(? arithmetic?)
           (set! steps (add1 steps))
           (when (> steps 10) (miss #f))
           (define a (operand (caddr v)))
           (define b (if (pair? (cdddr v)) (operand (cadddr v)) `(i32.const ,(imm 1))))
           (combine (cadr v) a b)]
          [_ (miss #f)]))
      (let loop ([w start])
        (when (hash-ref fallbacks w #f) (miss #f))
        (define store (head-store w))
        (define rhs   (if store (cadr store) w))
        (unless (arithmetic? rhs) (miss #f))
        (define raw (operand rhs))
        (cond
          [(and (>= steps 2) (hash-empty? pending))
           (define exit
             (if (eq? (car rhs) 'return_call)
                 `(return (ref.i31 ,raw))
                 `(br $fx.done (ref.i31 ,raw))))
           (define result
             `(block $fx.done (result (ref eq))
                (block $fx.slow ,@(reverse code) ,exit)
                ,@(reverse saved) ,rhs))
           (for ([t (in-list temps)]) (hash-set! locals (cadr t) t))
           (set! remaining (sub1 remaining))
           (cond
             [store
              (match-define (list id _ rest result?) store)
              `(block ,@(if result? '((result (ref eq))) null)
                 (block (local.set ,id ,result)) ,(walk rest))]
             [else result])]
          [(and store (private? (car store)))
           (hash-set! pending (car store) raw)
           (set! saved (cons `(local.set ,(car store) ,rhs) saved))
           (loop (caddr store))]
          [else #f]))))
  ;; walk : datum? -> datum?
  ;;   Never descend into the fallback of an accepted region.
  (define (walk w)
    (cond
      [(or (zero? remaining) (not (pair? w)) (hash-ref fallbacks w #f)) w]
      [(and (or (and (eq? (car w) 'block) (head-store w))
                (and (arithmetic? w) (ormap arithmetic? (cddr w))))
            (attempt w)) => values]
      [else (map walk w)]))
  (define out (walk f))
  (cond
    [(= remaining region-limit) f]
    [else
     (match out
       [`(func ,name ,head ... (result (ref eq)) ,body ...)
        `(func ,name ,@head (result (ref eq))
           ,@(for/list ([id (in-list (sort (hash-keys locals) symbol<?))]) (hash-ref locals id))
           ,@body)]
       [_ f])]))
