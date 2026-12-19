#lang racket/base

;; Facts for direct, local vector accesses in folded Wasm. A token names a
;; value, never the contents of the array. Even a call that mutates a vector
;; cannot rebind the caller's locals or change an array's length.
(require racket/list racket/match (only-in "immediates.rkt" fixnum-shift))
(provide share-vector-validation)

;; A separate record per occurrence matters when instruction trees share
;; subexpressions. Sources point to the first dominating check on this path.
(struct access (expr number loop vector index array-source index-source
                     in-bounds? mutable? write? [used? #:mutable] [save-index? #:mutable]))

;; selected? : access? -> boolean?
;;   A loop qualifies when one operation reuses both an array and a dynamic index.
(define (selected? a)
  (and (unbox (access-loop a)) (access-used? a)))

;; analyze-vector-accesses : list? -> (values list? (listof access?))
;;   Mark candidate calls in evaluation order. Limit both the alias set and
;;   the number of sites per function, including unsuccessful candidates.
(define (analyze-vector-accesses body)
  (define aliases null)
  (define facts null)
  (define sites null)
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
              in-bounds? mutable? write? (and (or array-source index-source) #t) #f))
    (when (and array-source index-source) (set-box! region #t))
    (when array-source (set-access-used?! array-source #t))
    (when index-source
      (set-access-used?! index-source #t)
      (set-access-save-index?! index-source #t))
    (set! sites (cons site sites))
    (set! facts (cons site facts))
    site)

  ;; candidate : datum? -> (or/c #f access?)
  ;;   Match complete calls with atomic operands. Leave stack arguments,
  ;;   captured vectors, effectful values and tail calls untouched.
  (define (candidate e)
    (match e
      [`(call ,op (local.get ,(? symbol? v)) ,i ,args ...)
       #:when (and (case op
                     [($loop-vector-ref $loop-vector-set!)
                      (match i [`(local.get ,(? symbol?)) #t] [_ #f])]
                     [($loop-vector-ref/i32 $loop-vector-set!/i32)
                      (match i [`(i32.const ,(? exact-nonnegative-integer?)) #t] [_ #f])]
                     [else #f])
                   (case op
                     [($loop-vector-ref $loop-vector-ref/i32) (null? args)]
                     [else (match args
                             [(list (or `(local.get ,_) `(global.get ,_) `(ref.i31 (i32.const ,_)))) #t]
                             [_ #f])]))
       (record! e v i (pair? args))]
      [_ #f]))

  ;; walk : datum? -> datum?
  ;;   Analyze nested loops independently and never speculate across exits.
  (define (walk e)
    (cond
      [(or (not (pair? e)) (= (length sites) 32)) e]
      [(eq? (car e) 'loop)
       (define outer region)
       (set! region (box #f))
       (clear!)
       (begin0 (sequence e) (clear!) (set! region outer))]
      [(not region) (sequence e)]
      [(and (eq? (car e) 'call) (candidate e)) => values]
      [(memq (car e) '(local.set local.tee))
       (define out (sequence e))
       (define src (match e [`(,_ ,_ (local.get ,(? symbol? y))) (identity-of y)] [_ #f]))
       (if (symbol? (cadr e)) (assign! (cadr e) src) (clear!))
       out]
      [(memq (car e) '(then else))
       ;; Keep only unchanged incoming bindings. No new proof escapes an
       ;; optional arm. Forgetting a modified binding in both arms is safe.
       (define incoming aliases)
       (define saved facts)
       (define out (sequence e))
       (set! aliases (filter (lambda (binding) (memq binding aliases)) incoming))
       (set! facts saved)
       out]
      [(and (eq? (car e) 'block) (pair? (cdr e)) (memq (cadr e) '($of.done $of.written)))
       (clear!) e]
      [(memq (car e) '(br br_if br_table br_on_cast br_on_cast_fail br_on_null br_on_non_null
                       return return_call return_call_ref return_call_indirect try try_table))
       (set! exits (add1 exits))
       (clear!) e]
      [(eq? (car e) 'block)
       (define before exits)
       (begin0 (sequence e) (unless (= exits before) (clear!)))]
      [else (sequence e)]))

  ;; sequence : list? -> list?
  ;;   Skip the original slow loop after a range guard.
  (define (sequence xs)
    (cond
      [(null? xs) xs]
      [else
       (define e (car xs))
       (define a (walk e))
       (define b
         (cond
           [(and (pair? e) (eq? (car e) 'block) (pair? (cdr e))
                 (memq (cadr e) '($vr.exit $range.slow $stride.slow)))
            (clear!) (cdr xs)]
           [else (sequence (cdr xs))]))
       (if (and (eq? a e) (eq? b (cdr xs))) xs (cons a b))]))
  (define marked (sequence body))
  (values marked (reverse sites)))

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
  (define array-name (slot 'a (or array-source site) '(ref null $Array)))
  (define array `(ref.as_non_null (local.get ,array-name)))
  (define index-name (and (box? (access-index site)) (slot 'i (or index-source site) 'i32)))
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

;; lower-validation : list? -> (values list? list?)
;;   Allocate scratch locals only at selected sites and retain other calls.
(define (lower-validation marked)
  (define scratch null)
  ;; slot : symbol? access? datum? -> symbol?
  ;;   Share a slot between a proof and all its dominated uses.
  (define (slot prefix source type)
    (define name (string->symbol (format "$sv.~a~a" prefix (access-number source))))
    (unless (assq name scratch) (set! scratch (cons (list name type) scratch)))
    name)
  ;; lower : datum? -> datum?
  ;;   Replace markers without revisiting emitted code.
  (define (lower e)
    (cond
      [(access? e) (if (selected? e) (emit-access e slot) (access-expr e))]
      [(pair? e) (map lower e)]
      [else e]))
  (define out (map lower marked))
  (values (for/list ([h scratch]) (cons 'local h)) out))

;; share-vector-validation : list? -> list?
;;   Process workers after literal-index lowering. Keep helpers for fallbacks.
(define (share-vector-validation functions)
  (define remaining 24)
  (for/list ([f functions])
    (cond
      [(or (< remaining 2) (not (eq? (car f) 'func))) f]
      [else
       (define-values (head body)
         (splitf-at (cddr f) (lambda (h) (and (pair? h) (memq (car h) '(param type local export result))))))
       (define-values (marked sites) (analyze-vector-accesses body))
       (define size (count selected? sites))
       (cond
         [(or (zero? size) (> size remaining) (not (validation-locals-available? head))) f]
         [else
          (define-values (scratch out) (lower-validation marked))
          (set! remaining (- remaining size))
          `(func ,(cadr f) ,@head ,@scratch ,@out)])])))

(module+ test
  (require rackunit)
  (define read-v '(call $loop-vector-ref (local.get $v) (local.get $i)))
  (define read-w '(call $loop-vector-ref (local.get $w) (local.get $j)))
  (define write-v '(call $loop-vector-set! (local.get $v) (local.get $i) (local.get $val)))

  ;; analyze : datum? ... -> (listof access?)
  ;;   Observe sites in one test loop in their original order.
  (define (analyze . body)
    (define-values (_ sites) (analyze-vector-accesses `((loop $again ,@body))))
    sites)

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
    (define lowered (car (share-vector-validation (list worker))))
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
    (define lowered (car (share-vector-validation (list worker))))
    (check-equal? (occurrences lowered 'array.len) 4)
    (check-equal? (occurrences lowered '$arr) 2)
    (check-equal? (occurrences lowered 'i31.get_s) 2)))
