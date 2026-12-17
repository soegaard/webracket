#lang racket/base

(require racket/list racket/match (only-in "../private/wasm-utils.rkt" Undefined))
(provide specialize-private-vectors)

;; Private workers use (ref eq) for the original calling convention, but
;; their tree arguments are backing arrays. Never publish a private worker
;; through a closure, export or table. Keep the original entry for all
;; unproved calls. Revisit these proofs before enabling continuation capture.
(struct body (name params calls returns branches reads writes sources parents paths positions))

;; index-body : list? -> (or/c #f body?)
;;   Record local definitions and control regions in evaluation order. Only
;;   straight-line definitions in the same or an enclosing region dominate a use.
(define (index-body f)
  (let/ec stop
    (define name (cadr f))
    (define params (for/list ([d (in-list (cddr f))] #:when (eq? (car d) 'param)) (cadr d)))
    (define calls '())
    (define returns '())
    (define branches '())
    (define reads (make-hasheq))
    (define writes (make-hasheq))
    (define sources (make-hasheq))
    (define parents (make-hasheq))
    (define paths (make-hasheq))
    (define positions (make-hasheq))
    (define count 0)
    ;; visit : datum? list? list? -> void?
    ;;   A branch may only restart a loop, never skip a defining assignment.
    (define (visit x parent path)
      (when (pair? x)
        (define op (car x))
        (case op
          [(br br_if)
           (unless (for/or ([scope (in-list path)])
                     (and (eq? (car scope) 'loop) (eq? (cadr scope) (cadr x))))
             (stop #f))]
          [(br_table br_on_cast br_on_cast_fail br_on_null br_on_non_null try try_table catch local.tee) (stop #f)])
        (define inner (if (memq op '(then else loop)) (cons x path) path))
        (for ([a (in-list (cdr x))]) (visit a x inner))
        (set! count (add1 count))
        (when (> count 1600) (stop #f))
        (when (memq op '(local.get local.set call return_call return if ref.eq struct.new))
          ;; Shared operands (e.g. the closure parameter) have no unique
          ;; consumer. They cannot participate in a proof of single use.
          (cond
            [(not (hash-has-key? parents x)) (hash-set! parents x parent)]
            [(eq? op 'local.get) (hash-set! parents x '(shared))]
            [else (stop #f)])
          (hash-set! paths x path)
          (hash-set! positions x count))
        (case op
          [(local.get) (hash-update! reads (cadr x) (lambda (xs) (cons x xs)) '())]
          [(local.set)
           (unless (and (not (memq (cadr x) params)) (equal? (caddr x) (Undefined))
                        (not (hash-has-key? writes (cadr x))))
             (hash-update! writes (cadr x) add1 0)
             (hash-set! sources (cadr x) x))]
          [(if) (set! branches (cons x branches))]
          [(call return_call) (set! calls (cons x calls))])
        (when (memq op '(return return_call return_call_ref))
          (set! returns (cons x returns)))))
    (for ([d (in-list (cddr f))]) (visit d f '()))
    (body name params calls returns branches reads writes sources parents paths positions)))

;; dominates? : body? list? list? -> boolean?
;;   Require the earlier instruction to execute on every path to the later one.
(define (dominates? b def use)
  (define path (hash-ref (body-paths b) def))
  (and (< (hash-ref (body-positions b) def) (hash-ref (body-positions b) use))
       (or (null? path) (memq (car path) (hash-ref (body-paths b) use)))))

;; reads : body? symbol? -> list?
;;   Return every read, including uses in nested expressions.
(define (reads b x) (hash-ref (body-reads b) x '()))

;; parent : body? list? -> list?
;;   Find the expression consuming this operand.
(define (parent b x) (hash-ref (body-parents b) x))

;; source : body? datum? -> (or/c #f list?)
;;   Follow one ANF binding with a single definition and a single read.
(define (source b x)
  (match x
    [`(local.get ,id)
     (define def (hash-ref (body-sources b) id #f))
     (and def (not (memq id (body-params b)))
          (= 1 (hash-ref (body-writes b) id))
          (null? (cdr (reads b id)))
          (dominates? b def x)
          (caddr def))]
    [_ #f]))

;; fresh-source : body? datum? -> (or/c #f list?)
;;   A mutable seed must be allocated anew for every consuming iteration.
(define (fresh-source b x)
  (define v (source b x))
  (and (fields v)
       (for/and ([scope (in-list (hash-ref (body-paths b) x))] #:when (eq? (car scope) 'loop))
         (memq scope (hash-ref (body-paths b) v)))
       v))

;; result-expression : datum? -> datum?
;;   Peel a value-producing sequence without changing any preceding effects.
(define (result-expression x)
  (if (and (pair? x) (eq? (car x) 'block) (pair? (cdr x)))
      (result-expression (last x))
      x))

;; terminal? : datum? -> boolean?
;;   Require all normal exits to be explicit returns.
(define (terminal? x)
  (match x
    [(list* (or 'return 'return_call 'br) _) #t]
    [(list* (or 'block 'loop 'then 'else) _ (? pair?)) (terminal? (last x))]
    [`(if ,_ ... (then ,a ...) (else ,b ...))
     (and (pair? a) (pair? b) (terminal? (last a)) (terminal? (last b)))]
    [_ #f]))

;; fields : datum? -> (or/c #f list?)
;;   Accept only fresh mutable fixed-width vectors with the ordinary header.
(define (fields x)
  (match x
    [`(struct.new $Vector (i32.const 0) (i32.const 0) (array.new_fixed $Array ,n ,xs ...))
     (and (<= 1 n 8) (= n (length xs)) xs)]
    [_ #f]))

;; redirect : list? symbol? -> list?
;;   Change a direct call target while preserving its operands and tail position.
(define (redirect x label) (list* (car x) label (cddr x)))

;; apply-edits : datum? hash? -> datum?
;;   Rewrite exactly the instructions whose complete uses were checked.
(define (apply-edits x edits)
  (cond
    [(not (pair? x)) x]
    [else (map (lambda (p) (apply-edits p edits)) (hash-ref edits x x))]))

;; worker : list? symbol? hash? -> list?
;;   Keep the same signature without exporting the new entry.
(define (worker f label edits)
  (list* 'func label
         (for/list ([d (in-list (cddr f))] #:unless (eq? (car d) 'export))
           (apply-edits d edits))))

;; recursive? : body? list? -> boolean?
;;   Recognize a direct recursive call.
(define (recursive? b x)
  (and (pair? x) (memq (car x) '(call return_call)) (eq? (cadr x) (body-name b))))

;; A layout describes each slot as data, a child, or the end of a child chain.
;; A builder may alternatively fill a fresh node supplied by its caller.
(struct builder (function layouts input seed))

;; immutable-param? : body? symbol? -> boolean?
;;   Require the incoming value throughout this worker.
(define (immutable-param? b x)
  (and (memq x (body-params b)) (not (hash-has-key? (body-writes b) x))))

;; read-index : list? -> (or/c #f exact-nonnegative-integer?)
;;   Decode a constant vector projection or update after index specialization.
(define (read-index call)
  (match call
    [(list* _ (or '$loop-vector-set!/i32 '$loop-vector-ref/i32) _ `(i32.const ,n) _)
     (and (exact-nonnegative-integer? n) n)]
    [(list* _ (or '$vector-ref '$loop-vector-ref '$loop-vector-set! '$vector-set!) _ `(ref.i31 (i32.const ,n)) _)
     (and (exact-nonnegative-integer? n) (even? n) (quotient n 2))]
    [_ #f]))

;; array-get : list? list? -> list?
;;   Read a proven in-bounds field without exposing the backing store.
(define (array-get node index)
  `(array.get $Array (ref.cast (ref $Array) ,node) ,index))

;; returning-builder : list? body? symbol? (or/c #f integer?) -> (or/c #f builder?)
;;   Each recursive result must go directly into one field of a returned vector.
(define (returning-builder f b label width)
  (let/ec fail
    (define edits (make-hasheq))
    (define layouts
      (for/list ([ret (in-list (body-returns b))])
        (unless (eq? (car ret) 'return) (fail #f))
        (define v (cadr ret))
        (define xs (or (fields v) (fail #f)))
        (cond
          ;; A Racket value cannot be a raw backing array. Use the payload
          ;; itself, even when it is #f or an ordinary Racket vector.
          [(and (equal? width 1) (null? (cdr xs)))
           (hash-set! edits v (car xs))
           '(data)]
          ;; Only discard constants. The reader must prove that every
          ;; observed field of the non-false sentinel would have been #f.
          [(and (not width)
                (for/and ([x (in-list xs)])
                  (match x
                    [(or '(global.get $false) `(ref.i31 (i32.const ,_))) #t]
                    [_ #f])))
           (hash-set! edits v '(ref.i31 (i32.const 0)))
           (for/list ([x (in-list xs)])
             (if (equal? x '(global.get $false)) 'end 'omitted))]
          [else
           (hash-set! edits v (last v))
           (for/list ([x (in-list xs)])
             (define def (or (source b x) x))
             (cond
               [(recursive? b def)
                (hash-set! edits def (redirect def label))
                'child]
               [(equal? x '(global.get $false)) 'end]
               [else 'data]))])))
    (for ([call (in-list (body-calls b))] #:when (recursive? b call))
      (unless (hash-has-key? edits call) (fail #f)))
    (and (pair? layouts) (builder (worker f label edits) layouts #f #f))))

;; filling-builder : list? body? symbol? -> (or/c #f builder?)
;;   Check that every write installs a distinct fresh node, and every recursive
;;   descent reads a slot that was filled on this path. No node escapes.
(define (filling-builder f b label)
  (let/ec fail
    (define edits (make-hasheq))
    (define seed #f)
    (define stores (make-hasheqv))
    (define node
      (match (body-returns b)
        [(list `(return (local.get ,id))) id]
        [_ (fail #f)]))
    (unless (immutable-param? b node) (fail #f))
    (define pos (index-of (body-params b) node))
    (for ([get (in-list (reads b node))])
      (define x (parent b get))
      (match x
        [`(return ,_) (void)]
        [`(call ,(or '$loop-vector-set!/i32 '$loop-vector-set! '$vector-set!) ,base ,_ ,arg)
         (unless (and (eq? get base) (eq? (car (parent b x)) 'drop)) (fail #f))
         (define v (fresh-source b arg))
         (define xs (or (fields v) (fail #f)))
         (define i (or (read-index x) (fail #f)))
         (unless (and (< i (length xs)) (equal? (list-ref xs i) '(global.get $false))
                      (or (not seed) (equal? seed v))) (fail #f))
         (set! seed v)
         (hash-set! stores i x)
         (hash-set! edits v (last v))
         (hash-set! edits (parent b x) `(array.set $Array (ref.cast (ref $Array) ,base) (i32.const ,i) ,arg))]
        [`(call ,(or '$loop-vector-ref/i32 '$loop-vector-ref '$vector-ref) ,base ,_) (unless (eq? get base) (fail #f))]
        [_ (fail #f)]))
    (unless seed (fail #f))
    (for ([call (in-list (body-calls b))] #:when (recursive? b call))
      (unless (eq? (car (parent b call)) 'drop) (fail #f))
      (define load (source b (list-ref (cddr call) pos)))
      (match load
        [`(call ,(or '$loop-vector-ref/i32 '$loop-vector-ref '$vector-ref) (local.get ,(== node)) ,_)
         (define store (hash-ref stores (read-index load) #f))
         (unless (and store (dominates? b store load)) (fail #f))
         (hash-set! edits load (array-get (caddr load) `(i32.const ,(read-index load))))
         (hash-set! edits call (redirect call label))]
        [_ (fail #f)]))
    (for ([get (in-list (reads b node))])
      (define x (parent b get))
      (when (and (eq? (car x) 'call) (memq (cadr x) '($loop-vector-ref/i32 $loop-vector-ref $vector-ref))
                 (not (hash-has-key? edits x)))
        (fail #f)))
    (define layout
      (for/list ([x (in-list (fields seed))] [i (in-naturals)])
        (cond [(hash-has-key? stores i) 'child]
              [(equal? x '(global.get $false)) 'end]
              [else 'data])))
    (builder (worker f label edits) (list layout) pos seed)))

;; split-test : body? symbol? -> (or/c #f list?)
;;   Find the length equality or false test that separates leaf and node reads.
(define (split-test b node)
  (for/or ([x (in-list (body-branches b))])
    (match x
      [`(if ,_ ... (ref.eq ,flag (global.get $false)) (then ,_ ...) (else ,_ ...))
       (cond
         [(equal? flag `(local.get ,node)) (list x #f #f)]
         [else
          (match (source b flag)
            [`(call $=/2 ,len (ref.i31 (i32.const ,n)))
             (define op (source b len))
             (and (equal? op `(call $vector-length (local.get ,node)))
                  (even? n) (list x (quotient n 2) op))]
            [_ #f])])]
      [_ #f])))

;; reader : list? body? symbol? integer? list? builder? list? -> (or/c #f list?)
;;   Prove the slot kind on each arm. Data may be used normally, but child
;;   slots may flow only to the same argument of a direct recursive read.
(define (reader f b label pos args tree split)
  (let/ec fail
    (define node (list-ref (body-params b) pos))
    (unless (immutable-param? b node) (fail #f))
    (match-define (list branch width length-call) split)
    (when (and width (builder-input tree)) (fail #f))
    (define layouts (builder-layouts tree))
    (define yes (list-ref branch (- (length branch) 2)))
    (define no (last branch))
    (define edits (make-hasheq))
    (define selectors '())
    (define singleton? (equal? width 1))
    (cond
      [singleton?
       ;; Both ANF results have just one use, the branch test. Replace
       ;; their RHSs with inert values and discriminate by representation.
       (define pred (list-ref branch (- (length branch) 3)))
       (hash-set! edits length-call '(global.get $false))
       (hash-set! edits (source b (cadr pred)) '(global.get $false))
       (hash-set! edits pred `(ref.test (ref $Array) (local.get ,node)))]
      [width
       (hash-set! edits length-call
                  `(ref.i31 (i32.shl (array.len (ref.cast (ref $Array) (local.get ,node)))
                                     (i32.const 1))))])
    (for ([get (in-list (reads b node))])
      (define x (parent b get))
      (cond
        [(or (eq? x length-call) (and (not width) (eq? x (list-ref branch (- (length branch) 3)))))
         (void)]
        [else
         (unless (and (memq (car x) '(call return_call))
                      (memq (cadr x) '($vector-ref $loop-vector-ref $loop-vector-ref/i32))
                      (eq? get (caddr x))) (fail #f))
         (define path (hash-ref (body-paths b) x))
         (define leaf? (if width (memq no path) (memq yes path)))
         (unless (or (memq no path) (memq yes path)) (fail #f))
         (when (and (not width) leaf?) (fail #f))
         (define i (read-index x))
         (define indices
           (cond
             [i (list i)]
             [else
              (match-define `(local.get ,idx)
                (match (cadddr x) [`(local.get ,_) (cadddr x)] [_ (fail #f)]))
              (unless (and (not width) (not (eq? (cadr x) '$loop-vector-ref/i32))
                           (immutable-param? b idx)) (fail #f))
              (define j (index-of (body-params b) idx))
              (match (list-ref args j)
                [`(ref.i31 (i32.const ,tag))
                 (unless (and (even? tag) (>= tag 0)) (fail #f))
                 (set! selectors (cons j selectors))
                 (list (quotient tag 2))]
                [_ (fail #f)])]))
         (define kinds
           (for*/list ([layout (in-list layouts)]
                       #:when (or (not width) (if leaf? (= width (length layout))
                                                 (not (= width (length layout)))))
                       [k (in-list indices)])
             (unless (< k (length layout)) (fail #f))
             (list-ref layout k)))
         (unless (pair? kinds) (fail #f))
         (define payload? (andmap (lambda (k) (eq? k 'data)) kinds))
         (unless payload?
           (unless (andmap (lambda (k) (or (eq? k 'child) (and (not width) (eq? k 'end)))) kinds)
             (fail #f))
           (define def (parent b x))
           (unless (eq? (car def) 'local.set) (fail #f))
           (match (reads b (cadr def))
             [(list use)
              (define recur (parent b use))
              (unless (and (eq? (source b use) x) (recursive? b recur)
                           (eq? use (list-ref (cddr recur) pos))) (fail #f))
              (hash-set! edits recur (redirect recur label))]
             [_ (fail #f)]))
         (define load
           (array-get get (if i `(i32.const ,i)
                              `(i32.shr_u (i31.get_u (ref.cast (ref i31) ,(cadddr x)))
                                          (i32.const 1)))))
         (define access
           (cond
             [(and singleton? leaf?) get]
             [(or width payload?) load]
             [else
              `(if (result (ref eq)) (ref.test (ref $Array) ,get)
                   (then ,load)
                   (else (global.get $false)))]))
         (hash-set! edits x (if (eq? (car x) 'return_call) `(return ,access) access))]))
    (for ([x (in-list (body-calls b))] #:when (recursive? b x))
      (unless (hash-has-key? edits x) (fail #f))
      (for ([j (in-list selectors)])
        (unless (equal? (list-ref (cddr x) j) `(local.get ,(list-ref (body-params b) j)))
          (fail #f))))
    (worker f label edits)))

;; Count workers share the original body. Closure entries and ordinary calls
;; still request lists. Only a proven length consumer may set the hidden flag.
(define count-flag '(local.get $count-only))
(define empty-accumulator
  `(if (result (ref eq)) ,count-flag
       (then (ref.i31 (i32.const 0)))
       (else (global.get $null))))

;; count-name : symbol? -> symbol?
;;   Name the internal worker with an extra i32 argument.
(define (count-name name) (string->symbol (format "~a.count" name)))

;; count-call : list? list? -> list?
;;   Preserve the source arguments, including the closure and any captures.
(define (count-call call mode)
  `(,(car call) ,(count-name (cadr call)) ,@(cddr call) ,mode))

;; count-worker : list? body? hash? -> list?
;;   Keep the original typed entry as a small adapter to the common body.
(define (count-worker f b edits)
  (define name (body-name b))
  (define-values (header body)
    (splitf-at (cddr f) (lambda (d) (memq (car d) '(type export param result)))))
  (define params (filter (lambda (d) (eq? (car d) 'param)) header))
  (define args (for/list ([id (in-list (body-params b))]) `(local.get ,id)))
  (list `(func ,name ,@header (return_call ,(count-name name) ,@args (i32.const 0)))
        `(func ,(count-name name) ,@params (param $count-only i32) (result (ref eq))
               ,@(for/list ([x (in-list body)]) (apply-edits x edits)))))

;; count-family : body? list? hash? procedure? hash? -> (or/c #f hash?)
;;   Prove every path from empty-list seeds through an acyclic chain of
;;   recursive accumulators to a vector consumed exclusively by length.
(define (count-family owner length-call by-name info unavailable)
  (let/ec skip
    (define changes (make-hasheq))
    (define edits (make-hasheq))
    ;; reject : -> none/c
    ;;   Abandon this family without changing any callers.
    (define (reject) (skip #f))
    ;; convert : symbol? procedure? -> void?
    ;;   Reserve a bounded, disjoint family. Publish edits only on full success.
    (define (convert name plan)
      (when (or (eq? name (body-name owner)) (hash-has-key? unavailable name)
                (hash-has-key? changes name) (>= (hash-count changes) 16))
        (reject))
      (define f (or (hash-ref by-name name #f) (reject)))
      (unless (and (terminal? (last f)) (member '(result (ref eq)) f)) (reject))
      (define b (or (info name) (reject)))
      (define instructions (make-hasheq))
      (hash-set! changes name #f)
      (plan b instructions)
      (hash-set! changes name (count-worker f b instructions)))
    ;; accumulator : body? hash? -> void?
    ;;   The incoming list can only be returned or forwarded to self. Its
    ;;   recursive result must feed one cons or the next accumulator.
    (define (accumulator b edits)
      (unless (pair? (body-params b)) (reject))
      (define acc (last (body-params b)))
      (unless (and (immutable-param? b acc) (= (length (reads b acc)) 2)) (reject))
      (define-values (bases steps)
        (partition (lambda (ret) (equal? ret `(return (local.get ,acc)))) (body-returns b)))
      (unless (and (= 1 (length bases)) (= 1 (length steps))) (reject))
      (define step (car steps))
      (unless (and (eq? (car step) 'return_call) (pair? (cddr step))) (reject))
      (define tail (last step))
      (define self (source b tail))
      (unless (and (recursive? b self) (equal? (last self) `(local.get ,acc))) (reject))
      (hash-set! edits self (count-call self count-flag))
      (match step
        [`(return_call $cons ,head ,_)
         (define v (result-expression (source b head)))
         (define xs (or (fields v) (reject)))
         ;; Keep all operand computations, exceptions and effects in order.
         ;; Only local/global reads and immediate constants may disappear.
         (for ([x (in-list xs)])
           (match x
             [(or `(local.get ,_) `(global.get ,_) `(ref.i31 (i32.const ,_))) (void)]
             [_ (reject)]))
         ;; Rewrite only the constructor at the end of the RHS. Its
         ;; ordinary arm uses a fresh root so the edit cannot match itself.
         (hash-set! edits v
                    `(if (result (ref eq)) ,count-flag
                         (then (global.get $false))
                         (else (struct.new ,@(cdr v)))))
         ;; $length shifts an i32 count into an i31. Incrementing the
         ;; tagged count modulo 2^31 has the same result, including wrap.
         (hash-set! edits step
                    `(if (result (ref eq)) ,count-flag
                         (then (return (ref.i31 (i32.add (i31.get_s (ref.cast (ref i31) ,tail))
                                                         (i32.const 2)))))
                         (else (return_call $cons ,head ,tail))))]
        [_
         (convert (cadr step) accumulator)
         (hash-set! edits step (count-call step count-flag))]))
    ;; generator : body? hash? -> void?
    ;;   Demand a proper list on every exit and preserve ordinary list seeds.
    (define (generator b edits)
      (define started? #f)
      (for ([ret (in-list (body-returns b))])
        (match ret
          ['(return (global.get $null)) (hash-set! edits ret `(return ,empty-accumulator))]
          [`(return_call ,name ,args ... (global.get $null))
           (convert name accumulator)
           (set! started? #t)
           (hash-set! edits ret
                      `(return_call ,(count-name name) ,@args ,empty-accumulator ,count-flag))]
          [_ (reject)]))
      (unless started? (reject)))
    (define load (source owner (caddr length-call)))
    (match-define `(local.get ,id)
      (match load
        [`(call ,(or '$vector-ref '$loop-vector-ref '$loop-vector-ref/i32) ,(and v `(local.get ,_)) ,_) v]
        [_ (reject)]))
    (define def (hash-ref (body-sources owner) id #f))
    (unless (and def (= 1 (hash-ref (body-writes owner) id))
                 (not (memq id (body-params owner)))) (reject))
    (define make (result-expression (caddr def)))
    (unless (and (pair? make) (eq? (car make) 'call)) (reject))
    ;; product : body? hash? -> void?
    ;;   Change all result fields together, leaving the vector itself intact.
    (define (product b instructions)
      (define xs
        (match (body-returns b)
          [(list `(return ,v)) (or (fields v) (reject))]
          [_ (reject)]))
      (for ([use (in-list (reads owner id))])
        (define ref (parent owner use))
        (unless (and (dominates? owner def use) (eq? (car ref) 'call)
                     (memq (cadr ref) '($vector-ref $loop-vector-ref $loop-vector-ref/i32))
                     (eq? (caddr ref) use) (< (or (read-index ref) (reject)) (length xs)))
          (reject))
        (match (parent owner ref)
          [`(local.set ,tmp ,_)
           (match (reads owner tmp)
             [(list arg)
              (define len (parent owner arg))
              (unless (and (eq? (source owner arg) ref)
                           (memq (car len) '(call return_call)) (eq? (cadr len) '$length))
                (reject))
              (hash-set! edits len (if (eq? (car len) 'call) arg `(return ,arg)))]
             [_ (reject)])]
          [_ (reject)]))
      (for ([x (in-list xs)])
        (define call (source b x))
        (unless (and call (eq? (car call) 'call)) (reject))
        (convert (cadr call) generator)
        (hash-set! instructions call (count-call call count-flag))))
    (convert (cadr make) product)
    (hash-set! edits make (count-call make '(i32.const 1)))
    (define name (body-name owner))
    (hash-set! changes name (list (apply-edits (hash-ref by-name name) edits)))
    changes))


;; specialize-private-vectors : list? hash? -> list?
;;   Consider direct, single-use producer/reader edges in bounded scalar bodies.
;;   Each accepted worker has one private copy, independent of caller count.
(define (specialize-private-vectors functions scalar-prefixes)
  (define by-name (make-hasheq))
  (define producers (make-hasheq))
  (define recursive (make-hasheq))
  (define bodies (make-hasheq))
  (define copies (make-hasheq))
  (define length-users (make-hasheq))
  (define remaining 32)
  (for ([f (in-list functions)] #:when (hash-has-key? scalar-prefixes (cadr f)))
    (define name (cadr f))
    (define vectors? #f)
    ;; scan : datum? -> void?
    ;;   Restrict detailed use indexing to directly recursive candidates and their callers.
    (define (scan x)
      (when (pair? x)
        (case (car x)
          [(call return_call)
           (when (eq? (cadr x) '$length) (hash-set! length-users name #t))
           (when (eq? (cadr x) name) (hash-set! recursive name #t))]
          [(struct.new) (when (eq? (cadr x) '$Vector) (set! vectors? #t))])
        (for-each scan (cdr x))))
    (hash-set! by-name name f)
    (scan f)
    (when (and vectors? (hash-has-key? recursive name) (terminal? (last f)))
      (hash-set! producers name #t)))
  ;; info : symbol? -> (or/c #f body?)
  ;;   Share the use indexes across candidate edges.
  (define (info name)
    (hash-ref! bodies name (lambda () (index-body (hash-ref by-name name)))))
  ;; private-name : symbol? -> symbol?
  ;;   Use a deterministic name in the compiler's internal namespace.
  (define (private-name name) (string->symbol (format "~a.private" name)))
  ;; attempt : body? list? integer? list? hash? -> void?
  ;;   Commit both workers and the caller edits together, or change nothing.
  (define (attempt owner call pos make edits)
    (let/ec skip
      (when (or (hash-has-key? edits make) (hash-has-key? edits call)) (skip))
      (define p (cadr make))
      (define r (cadr call))
      (define pb (or (info p) (skip)))
      (define rb (or (info r) (skip)))
      (define pf (hash-ref by-name p))
      (define split (or (split-test rb (list-ref (body-params rb) pos)) (skip)))
      (define tree (or (returning-builder pf pb (private-name p) (cadr split))
                       (filling-builder pf pb (private-name p)) (skip)))
      (define seed
        (and (builder-input tree)
             (let ([v (fresh-source owner (list-ref (cddr make) (builder-input tree)))])
               (unless (equal? v (builder-seed tree)) (skip))
               v)))
      (define read
        (or (reader (hash-ref by-name r) rb (private-name r) pos (cddr call) tree split)
            (skip)))
      (define build (builder-function tree))
      (unless (and (not (eq? p r))
                   (equal? build (hash-ref copies p build))
                   (equal? read (hash-ref copies r read))) (skip))
      (hash-set! copies p build)
      (hash-set! copies r read)
      (when seed (hash-set! edits seed (last seed)))
      (hash-set! edits make (redirect make (private-name p)))
      (hash-set! edits call (redirect call (private-name r)))))
  ;; specialize : list? -> list?
  ;;   Only an isolated ANF result may change representation.
  (define (specialize f)
    (define name (cadr f))
    (define b (and (not (hash-empty? producers)) (positive? remaining) (hash-has-key? by-name name) (info name)))
    (define edits (make-hasheq))
    (when b
      (for* ([call (in-list (body-calls b))]
             #:when (hash-has-key? recursive (cadr call))
             [(arg pos) (in-indexed (in-list (cddr call)))]
             #:break (zero? remaining))
        (define make (result-expression (source b arg)))
        (when (and (pair? make) (eq? (car make) 'call) (hash-has-key? producers (cadr make)))
          (set! remaining (sub1 remaining))
          (attempt b call pos make edits))))
    (if (hash-empty? edits) f (apply-edits f edits)))
  (define revised (if (hash-empty? producers) functions (map specialize functions)))
  (define changes (make-hasheq))
  (define attempts 8)
  (unless (hash-empty? length-users)
    (for ([f (in-list revised)] [old (in-list functions)])
      (unless (eq? f old) (hash-set! changes (cadr f) (list f))))
    (for ([f (in-list revised)] #:break (zero? attempts))
      (define name (cadr f))
      (when (and (hash-has-key? length-users name) (not (hash-has-key? changes name)))
        (define b (info name))
        (when b
          (for ([call (in-list (body-calls b))]
                #:break (or (zero? attempts) (hash-has-key? changes name))
                #:when (eq? (cadr call) '$length))
            (set! attempts (sub1 attempts))
            (define family (count-family b call by-name info changes))
            (when family
              (for ([(key fs) (in-hash family)]) (hash-set! changes key fs))))))))
  (define main
    (if (hash-empty? changes) revised
        (append-map (lambda (f) (hash-ref changes (cadr f) (lambda () (list f)))) revised)))
  (if (hash-empty? copies) main
      (append main
              (for/list ([f (in-list functions)] #:when (hash-has-key? copies (cadr f)))
                (hash-ref copies (cadr f))))))
