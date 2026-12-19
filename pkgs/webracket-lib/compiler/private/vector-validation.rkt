#lang racket/base

;; Facts for direct, local vector accesses in folded Wasm. A token names a
;; value, never the contents of the array. Even a call that mutates a vector
;; cannot rebind the caller's locals or change an array's length.
(require racket/list racket/match "indirect-vector-access.rkt" (only-in "immediates.rkt" fixnum-shift))
(provide make-vector-validation-pass)

;; A separate record per occurrence matters when instruction trees share
;; subexpressions. Sources point to the first dominating check on this path.
(struct access (expr number loop vector index array-source index-source
                     in-bounds? mutable? write? [used? #:mutable] [save-index? #:mutable]
                     [save-array? #:mutable]))

;; Capture loads are eligible for independent checks only. Keep them out of
;; the alias table because callbacks can replace a capture.
(struct captured-access (expr))

;; selected? : access? -> boolean?
;;   A loop qualifies when one operation reuses both an array and a dynamic index.
(define (selected? a)
  (and (unbox (access-loop a)) (access-used? a)))

;; analyze-vector-accesses : procedure? [any/c] -> (values list? (listof access?) boolean?)
;;   Mark candidate calls in evaluation order. Limit both the alias set and
;;   the number of sites per function, including unsuccessful candidates.
(define (analyze-vector-accesses rewrite [plan #f])
  (define aliases null)
  (define facts null)
  (define sites null)
  (define captured? #f)
  (define region #f)
  (define exits 0)

  ;; clear! : -> void?
  ;;   Discard all path-dependent information at an uncertain boundary.
  (define (clear!)
    (set! aliases null)
    (set! facts null))

  ;; assign! : symbol? (or/c #f box?) -> void?
  ;;   Preserve a token only for a simple copy. Eviction just loses a proof.
  (define (assign! x token)
    (define old (assq x aliases))
    (when old (set! aliases (remq old aliases)))
    (when token
      (when (= (length aliases) 32) (set! aliases (take aliases 31)))
      (set! aliases (cons (cons x token) aliases))))

  ;; identity-of : symbol? -> box?
  ;;   Lazily assign a fresh identity to a local's current value.
  (define (identity-of x)
    (cond
      [(assq x aliases) => cdr]
      [else
       (define token (box x))
       (assign! x token)
       token]))

  ;; record! : datum? symbol? datum? boolean? -> access?
  ;;   Keep separate proofs for the vector, index, pair and write permission.
  (define (record! call v i write?)
    (define vec (identity-of v))
    (define idx (if (eq? (car i) 'local.get) (identity-of (cadr i)) (cadr i)))
    (define array-source
      (for/first ([a facts] #:when (and (eq? vec (access-vector a)) (not (access-array-source a)))) a))
    (define index-source
      (and (box? idx)
           (for/first ([a facts] #:when (and (eq? idx (access-index a)) (not (access-index-source a)))) a)))
    (define in-bounds?
      (and array-source
           (for/or ([a facts]) (and (eq? vec (access-vector a)) (eqv? idx (access-index a))))))
    (define mutable?
      (and write? array-source
           (for/or ([a facts]) (and (eq? vec (access-vector a)) (access-write? a)))))
    (define site
      (access call (length sites) region vec idx array-source index-source
              in-bounds? mutable? write? (and (or array-source index-source) #t) #f #f))
    (when (and array-source index-source) (set-box! region #t))
    (when array-source
      (set-access-used?! array-source #t)
      (set-access-save-array?! array-source #t))
    (when index-source
      (set-access-used?! index-source #t)
      (set-access-save-index?! index-source #t))
    (set! sites (cons site sites))
    (set! facts (cons site facts))
    site)

  ;; candidate : datum? -> datum?
  ;;   Share the operand check. Mark captures only for the guarded emitter.
  (define (candidate e)
    (define eligible? (guarded-vector-call? e))
    (when plan (note-index-call! plan e eligible?))
    (cond
      [(not eligible?) e]
      [(eq? (car (caddr e)) 'local.get)
       (if (< (length sites) 32)
           (record! e (cadr (caddr e)) (cadddr e) (pair? (cddddr e)))
           e)]
      [plan (set! captured? #t) (captured-access e)]
      [else e]))

  ;; observe : datum? (boolean? -> datum?) -> datum?
  ;;   Follow the existing vector traversal. Descend even on rejected paths
  ;;   so literal specialization and wrapper liveness still see every call.
  (define (observe e descend)
    (cond
      [(eq? (car e) 'loop)
       (define outer region)
       (set! region (box #f))
       (clear!)
       (begin0 (descend #t) (clear!) (set! region outer))]
      [(not region) (descend #t)]
      [(and (eq? (car e) 'call) (memq (cadr e) '($loop-vector-ref $loop-vector-set!
                                                 $loop-vector-ref/i32 $loop-vector-set!/i32)))
       (candidate (descend #t))]
      [(memq (car e) '(local.set local.tee))
       (define out (descend #t))
       (when plan (note-index-assignment! plan e))
       (define src (match e [`(,_ ,_ (local.get ,(? symbol? y))) (identity-of y)] [_ #f]))
       (if (symbol? (cadr e)) (assign! (cadr e) src) (clear!))
       out]
      [(memq (car e) '(then else))
       ;; Only unchanged incoming bindings survive an optional arm.
       (define incoming aliases)
       (define saved facts)
       (define out (descend #t))
       (set! aliases (filter (lambda (binding) (memq binding aliases)) incoming))
       (set! facts saved)
       out]
      [(and (eq? (car e) 'block) (pair? (cdr e)) (memq (cadr e) '($of.done $of.written)))
       (clear!) (descend #f)]
      [(memq (car e) '(br br_if br_table br_on_cast br_on_cast_fail br_on_null br_on_non_null
                       return return_call return_call_ref return_call_indirect try try_table))
       (set! exits (add1 exits))
       (clear!)
       (define out (descend #f))
       (when (and plan (eq? (car e) 'return_call))
         (note-index-call! plan out #f))
       out]
      [(eq? (car e) 'block)
       (define before exits)
       (define out (descend #t))
       (when (or (not (= exits before))
                 (and (pair? (cdr e)) (memq (cadr e) '($vr.exit $range.slow $stride.slow))))
         (clear!))
       out]
      [else (descend #t)]))
  (define marked (rewrite observe))
  (values marked sites captured?))

;; validation-locals-available? : list? -> boolean?
;;   Refuse functions that already use the scratch namespace.
(define (validation-locals-available? head)
  (not (for/or ([h head])
         (and (memq (car h) '(param local)) (symbol? (cadr h))
              (regexp-match? #rx"^[$]sv[.]" (symbol->string (cadr h)))))))

;; emit-access : access? procedure? -> datum?
;;   Reuse validation, never element values. Each failure invokes the original
;;   helper at its original execution point with the original operands.
(define (emit-access site slot)
  (match-define `(call ,_ ,v ,i ,args ...) (access-expr site))
  (define array-source (access-array-source site))
  (define index-source (access-index-source site))
  (define array-name (slot 'a (or array-source (and (access-save-array? site) site)) '(ref null $Array)))
  (define array `(ref.as_non_null (local.get ,array-name)))
  (define index-name
    (and (box? (access-index site))
         (slot 'i (or index-source (and (access-save-index? site) site)) 'i32)))
  (define index (if index-name `(local.get ,index-name) i))
  (define vec `(ref.cast (ref $Vector) ,v))
  `(block $sv.done (result (ref eq))
     (block $sv.fail
       ;; The backing field, array length and immutability flag cannot change.
       ;; Save the array before an index guard can take a returning slow path.
       ,@(if array-source null
             `((br_if $sv.fail (i32.eqz (ref.test (ref $Vector) ,v)))
               (local.set ,array-name (struct.get $Vector $arr ,vec))))
       ,@(if (or index-source (not index-name)) null
             `((br_if $sv.fail (i32.eqz (ref.test (ref i31) ,i)))
               (br_if $sv.fail (i32.and (local.tee ,index-name (i31.get_s (ref.cast (ref i31) ,i)))
                                        (i32.const 1)))
               (local.set ,index-name (i32.shr_s ,index (i32.const ,fixnum-shift)))))
       ,@(if (and (access-write? site) (not (access-mutable? site)))
             `((br_if $sv.fail (struct.get $Vector $immutable ,vec))) null)
       ,@(cond
           [(not (access-in-bounds? site))
            `((br_if $sv.fail (i32.ge_u ,index (array.len ,array))))]
           [index-name `((br_if $sv.fail (i32.lt_s ,index (i32.const 0))))]
           [else null])
       ,@(if (access-write? site)
             `((array.set $Array ,array ,index ,@args)
               (br $sv.done (global.get $void)))
             `((br $sv.done (array.get $Array ,array ,index)))))
     ;; A bignum index can succeed in the helper. Invalidate the cached
     ;; conversion even when the subsequent bounds check would be redundant.
     ,@(if (access-save-index? site) `((local.set ,index-name (i32.const -1))) null)
     ,(access-expr site)))

;; lower-validation : list? boolean? -> (values list? list?)
;;   Allocate scratch locals only at selected sites and retain other calls.
(define (lower-validation marked independent?)
  (define scratch null)
  ;; reserve : symbol? datum? -> symbol?
  ;;   Declare each scratch slot once per worker.
  (define (reserve name type)
    (unless (assq name scratch) (set! scratch (cons (list name type) scratch)))
    name)
  ;; independent : datum? -> datum?
  ;;   Keep the original call when the worker fails the profitability test.
  (define (independent e)
    (if independent? (emit-guarded-vector-call e reserve) e))
  ;; slot : symbol? (or/c #f access?) datum? -> symbol?
  ;;   Retain shared values until their last use. Sites with no dependent
  ;;   uses can all use the same temporary since the operands are atomic.
  (define (slot prefix source type)
    (define name (string->symbol (format "$sv.~a~a" prefix (if source (access-number source) "tmp"))))
    (reserve name type))
  ;; lower : datum? -> datum?
  ;;   Replace markers without revisiting emitted code.
  (define (lower e)
    (cond
      [(access? e) (if (selected? e) (emit-access e slot) (independent (access-expr e)))]
      [(captured-access? e) (independent (captured-access-expr e))]
      [(pair? e)
       (define a (lower (car e)))
       (define d (lower (cdr e)))
       (if (and (eq? a (car e)) (eq? d (cdr e))) e (cons a d))]
      [else e]))
  (define out (lower marked))
  (values (for/list ([h scratch]) (cons 'local h)) out))

;; make-vector-validation-pass : -> procedure?
;;   Budget 24 shared and 12 independent accesses per module. The caller rewrites the body once,
;;   optionally reporting instructions to the observer in evaluation order.
(define (make-vector-validation-pass)
  (define remaining 24)
  (define independent-left index-site-limit)
  ;; specialize : list? procedure? -> (values list? list?)
  ;;   Prefer shared checks. Never split a worker to fit either budget.
  (define (specialize head rewrite)
    (cond
      [(or (and (< remaining 2) (zero? independent-left))
           (not (validation-locals-available? head)))
       (values null (rewrite #f))]
      [else
       (define plan (and (positive? independent-left) (make-index-plan)))
       (define-values (marked sites captured?) (analyze-vector-accesses rewrite plan))
       (define size (count selected? sites))
       (define independent-size (if plan (index-plan-size plan) 0))
       (cond
         [(and (null? sites) (not captured?)) (values null marked)]
         [(and (zero? size) (<= 1 independent-size independent-left)
               (not (for/or ([h head])
                      (and (memq (car h) '(param local)) (memq (cadr h) '($ix.v $ix.vec $ix.a $ix.i))))))
          (set! independent-left (- independent-left independent-size))
          (lower-validation marked #t)]
         [(> size remaining)
          (for ([a sites]) (set-access-used?! a #f))
          (lower-validation marked #f)]
         [else
          (set! remaining (- remaining size))
          (lower-validation marked #f)])]))
  specialize)

(module+ test
  (require rackunit)
  ;; visit : list? -> procedure?
  ;;   Exercise the observer without the other numeric optimizations.
  (define (visit body)
    (lambda (observe)
      ;; walk : datum? -> datum?
      ;;   Supply the unmodified instruction to the observer.
      (define (walk e)
        (if (pair? e)
            (observe e (lambda (track?) (if track? (map walk e) e)))
            e))
      (if observe (map walk body) body)))

  ;; specialize-worker : datum? -> list?
  ;;   Lower one worker body with a fresh module budget.
  (define (specialize-worker worker)
    (define-values (scratch body) ((make-vector-validation-pass) null (visit (cddr worker))))
    (append scratch body))

  (define read-v '(call $loop-vector-ref (local.get $v) (local.get $i)))
  (define read-w '(call $loop-vector-ref (local.get $w) (local.get $j)))
  (define write-v '(call $loop-vector-set! (local.get $v) (local.get $i) (local.get $val)))

  ;; analyze : datum? ... -> (listof access?)
  ;;   Observe sites in one test loop in their original order.
  (define (analyze . body)
    (define-values (_ sites captures?) (analyze-vector-accesses (visit `((loop $again ,@body)))))
    (reverse sites))

  (test-case "copies preserve the vector and index independently"
    (define sites (analyze read-v '(local.set $w (local.get $v))
                           '(local.set $j (local.get $i)) read-w write-v write-v))
    (check-true (andmap selected? sites))
    (check-eq? (access-array-source (second sites)) (first sites))
    (check-eq? (access-index-source (second sites)) (first sites))
    (check-true (access-in-bounds? (second sites)))
    (check-false (access-mutable? (third sites)))
    (check-true (access-mutable? (fourth sites)))
    (define split (analyze read-v '(call $loop-vector-ref (local.get $w) (local.get $i)) read-w))
    (check-false (ormap selected? split))
    (check-false (access-in-bounds? (second split)))
    (check-false (access-in-bounds? (third split))))

  (test-case "only dominating accesses establish facts"
    (for ([barrier (list '(local.set $v (local.get $other))
                         '(drop (local.tee $i (local.get $other)))
                         '(if (local.get $flag) (then (local.set $i (local.get $k))))
                         '(if (local.get $flag) (then (nop)) (else (local.set $v (local.get $w))))
                         '(loop $inner (nop))
                         '(block $end (br_if $end (local.get $flag)))
                         '(block (br_if 0 (local.get $flag))))])
      (check-false (access-in-bounds? (last (analyze read-v barrier read-v)))))
    (check-false (ormap selected? (analyze `(if (local.get $p) (then ,read-v)) read-v)))
    (check-true (andmap selected? (analyze read-v '(call $callback) read-v)))
    (check-false (ormap selected? (analyze read-v '(local.set $i) read-v))))

  (test-case "an unsupported access is never a producer"
    (check-equal?
     (analyze '(call $loop-vector-ref (local.get $v))
              '(call $loop-vector-ref (array.get $Free (local.get $free) (i32.const 0)) (local.get $i))
              '(call $loop-vector-set! (local.get $v) (local.get $i) (call $effect))
              '(return_call $loop-vector-ref (local.get $v) (local.get $i))) null)
    (check-equal? (length (apply analyze (make-list 64 read-v))) 32)))

(module+ test
  ;; occurrences : datum? symbol? -> exact-nonnegative-integer?
  ;;   Count checks, element operations and fallbacks in the folded Wasm.
  (define (occurrences body op)
    (count (lambda (x) (eq? x op)) (flatten body)))
  (test-case "bounds and write permission have independent lifetimes"
    (define worker
      `(func $worker (loop $again (drop ,read-v) (drop ,write-v)
                           (call $callback) (drop ,read-v) (drop ,write-v))))
    (define lowered (specialize-worker worker))
    (check-equal? (occurrences lowered 'array.len) 1)
    (check-equal? (occurrences lowered 'i31.get_s) 1)
    (check-equal? (occurrences lowered 'i32.lt_s) 3)
    (check-equal? (occurrences lowered '$immutable) 1)
    (check-equal? (occurrences lowered 'array.get) 2)
    (check-equal? (occurrences lowered 'array.set) 2)
    (check-equal? (occurrences lowered '$callback) 1)
    (check-equal? (occurrences lowered '$loop-vector-ref) 2)
    (check-equal? (occurrences lowered '$loop-vector-set!) 2))
  (test-case "a different vector or index still needs a bounds check"
    (define worker
      `(func $worker (loop $again (drop ,read-v)
                           (drop (call $loop-vector-ref (local.get $w) (local.get $i)))
                           (drop ,read-w)
                           (drop (call $loop-vector-ref (local.get $v) (local.get $j))))))
    (define lowered (specialize-worker worker))
    (check-equal? (occurrences lowered 'array.len) 4)
    (check-equal? (occurrences lowered '$arr) 2)
    (check-equal? (occurrences lowered 'i31.get_s) 2)))

(module+ test
  (test-case "indirect indices need one read and at most one arithmetic step"
    (define load `(local.set $x ,read-v))
    (define capture '(array.get $Free (local.get $free) (i32.const 0)))
    (define store `(drop (call $loop-vector-set! ,capture (local.get $j) (local.get $val))))
    (for ([op '($loop-fx-add $loop-fx-sub)])
      (define step `(local.set $j (call ,op (local.get $start) (local.get $x))))
      (define worker `(func $worker (loop $again ,load ,step ,store)))
      (check-equal? (occurrences (specialize-worker worker) 'br_on_cast_fail) 4)
      (for ([barrier '((local.set $x (local.get $other))
                       (local.set $x (call $loop-fx-add (local.get $x) (local.get $x))))])
        (define bad `(func $worker (loop $again ,load ,barrier ,step ,store)))
        (check-equal? (specialize-worker bad) (cddr bad)))))

  (test-case "indirect workers reject mixed indices and avoid splitting a group"
    (define lookup `(local.set $j ,read-v))
    (define body `((loop $again ,lookup (drop ,read-w))))
    (define mixed `((loop $again ,lookup (drop ,read-w)
                          (return_call $loop-vector-ref/i32 (local.get $w) (i32.const 0)))))
    (define pass (make-vector-validation-pass))
    (check-equal? (call-with-values (lambda () (pass null (visit mixed))) list) (list null mixed))
    (check-equal? (call-with-values (lambda () (pass '((param $ix.i i32)) (visit body))) list)
                  (list null body))
    (for ([i (in-range 7)])
      (define-values (locals out) (pass null (visit body)))
      (check-equal? (occurrences out 'br_on_cast_fail) (if (< i 6) 4 0)))))

(module+ test
  (test-case "fixed fields require a repeated vector local and uniform indices"
    (define a '(drop (call $loop-vector-ref/i32 (local.get $v) (i32.const 0))))
    (define b '(drop (call $loop-vector-set!/i32 (local.get $v) (i32.const 1) (local.get $x))))
    (define other '(drop (call $loop-vector-ref/i32 (local.get $w) (i32.const 1))))
    (define tail '(return_call $loop-vector-ref (local.get $w) (local.get $i)))
    (define worker `(func $worker (loop $again ,a ,b)))
    (define out (specialize-worker worker))
    (check-equal? (occurrences out 'br_on_cast_fail) 2)
    (check-equal? (occurrences out 'i31.get_s) 0)
    (check-equal? (occurrences out '$immutable) 1)
    (for ([body (list (list a other) (list a b tail) (list read-w a b)
                      (make-list (add1 index-site-limit) a))])
      (define f `(func $worker (loop $again ,@body)))
      (check-equal? (specialize-worker f) (cddr f)))))
