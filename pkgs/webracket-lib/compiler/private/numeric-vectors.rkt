#lang racket/base

(require racket/list racket/match "wasm-utils.rkt")
(provide specialize-numeric-vectors)

;; Bound both the multi-value load signature and the amount of straight-line
;; arithmetic duplicated in any worker. Only arithmetic-chain candidates enter.
(define max-width 16)
(struct kernel (inputs widths steps constructor results) #:transparent)

;; value-param? : datum? -> boolean?
;;   Recognize a scalar Racket argument without a closure environment.
(define (value-param? v)
  (match v [`(param ,_ (ref eq)) #t] [_ #f]))

;; accessor-index : list? -> (or/c #f exact-nonnegative-integer?)
;;   Require an exact forwarding accessor with a small constant fixnum index.
(define (accessor-index f)
  (match f
    [`(func ,_ (param ,x (ref eq)) (result (ref eq))
            (return_call $vector-ref (local.get ,x) (ref.i31 (i32.const ,n))))
     (and (exact-nonnegative-integer? n) (even? n) (< n (* 2 max-width))
          (quotient n 2))]
    [_ #f]))

;; constructor? : list? integer? -> boolean?
;;   Prove that the result is a fresh ordinary vector of the arguments in order.
(define (constructor? f n)
  (and f
       (let-values ([(params body) (splitf-at (cddr f) value-param?)])
         (and (= (length params) n)
              (equal? body
                      `((result (ref eq))
                        (return (struct.new $Vector (i32.const 0) (i32.const 0)
                                 (array.new_fixed $Array ,n
                                   ,@(for/list ([p params]) `(local.get ,(cadr p))))))))))))

;; field-name : symbol? integer? -> symbol?
;;   Share repeated reads of the same field on the guarded path.
(define (field-name x i) (string->symbol (format "$numeric.~a.~a" i x)))

;; analyze : list? hash? hash? -> (or/c kernel? #f)
;;   Interpret only read-only projections and chain operations. A guard may
;;   fail before any arithmetic, so replay must never repeat an effect.
(define (analyze f definitions accessors)
  (let/ec reject
    (define-values (params body) (splitf-at (cddr f) value-param?))
    (unless (and (<= 1 (length params) 4) (pair? body) (equal? (car body) '(result (ref eq))))
      (reject #f))
    (define inputs (map cadr params))
    (define widths (make-hasheq))
    (define fields (make-hasheq))
    (define raw (make-hasheq))
    (define outputs (make-hasheq))
    (define steps '())
    (define budget 384)
    (define ctor #f)
    (define results #f)
    ;; record! : hash? symbol? any/c -> void?
    ;;   Each temporary must have a unique definition.
    (define (record! table x value)
      (when (or (memq x inputs) (hash-has-key? fields x)
                (hash-has-key? raw x) (hash-has-key? outputs x))
        (reject #f))
      (hash-set! table x value))
    ;; arithmetic : list? -> list?
    ;;   Decode both forms of the (nullable reference, f64) chain convention.
    (define (arithmetic w)
      (set! budget (sub1 budget))
      (when (negative? budget) (reject #f))
      (define op
        (match w
          [`(call $chain-add . ,_) 'f64.add]
          [`(call $chain-sub . ,_) 'f64.sub]
          [`(call $chain-mul . ,_) 'f64.mul]
          [_ (reject #f)]))
      (define rest (cddr w))
      ;; next : -> datum?
      ;;   Read one complete operand, including nested multi-result calls.
      (define (next)
        (match rest
          [(cons (and sub (list* 'call _ _)) more)
           (set! rest more) (arithmetic sub)]
          [(list* (list 'local.get x) '(f64.const 0) more)
           (set! rest more) `(local.get ,(or (hash-ref fields x #f) (reject #f)))]
          [(list* (list 'local.get x) (list 'local.get d) more)
           ;; Consume the expression once, avoiding duplicated subtrees.
           (define binding (hash-ref raw x #f))
           (unless (and binding (eq? d (car binding))) (reject #f))
           (hash-set! raw x #f)
           (set! rest more)
           (cdr binding)]
          [_ (reject #f)]))
      (match rest
        ;; Only the raw right operand of (+ 0 x) bypasses the generic
        ;; arithmetic helper. Preserve -0.0 by omitting the seed entirely.
        [`((ref.i31 (i32.const 0)) (f64.const 0) . ,more)
         (unless (and (eq? op 'f64.add)
                      (match more
                        [(list (list* 'call _ _)) #t]
                        [`((local.get ,_) (local.get ,_)) #t]
                        [_ #f]))
           (reject #f))
         (set! rest more)
         (next)]
        [_
         (define a (next))
         (define b (next))
         (unless (null? rest) (reject #f))
         `(,op ,a ,b)]))
    ;; visit : datum? -> void?
    ;;   Reject all control transfers except the final constructor call.
    (define (visit w)
      (when ctor (reject #f))
      (match w
        [`(local ,_ ,_) (void)]
        [`(local.set ,x ,v) #:when (equal? v (Undefined))
         (when (or (memq x inputs) (hash-has-key? fields x)
                   (hash-has-key? raw x) (hash-has-key? outputs x)) (reject #f))]
        [`(block (local.set ,d ,e) (local.set ,x))
         (record! raw x (cons d (arithmetic e)))]
        [`(block (result (ref eq)) . ,ws) (for-each visit ws)]
        [`(block . ,ws) (for-each visit ws)]
        [`(local.set ,x (block $anf-rhs-region (result (ref eq)) ,e))
         (visit `(local.set ,x ,e))]
        [`(local.set ,x (call $chain-box ,e))
         (record! outputs x #t)
         (set! steps (cons (list x (arithmetic e)) steps))]
        [`(local.set ,x (call ,getter (local.get ,p)))
         (define i (hash-ref accessors getter #f))
         (unless (and i (memq p inputs)) (reject #f))
         (hash-set! widths p (max (add1 i) (hash-ref widths p 0)))
         (record! fields x (field-name p i))]
        [`(return_call ,target (local.get ,xs) ...)
         (define n (length xs))
         (unless (and (<= 2 n max-width) (= n (hash-count outputs))
                      (not (check-duplicates xs eq?))
                      (andmap (lambda (x) (hash-has-key? outputs x)) xs)
                      (constructor? (hash-ref definitions target #f) n))
           (reject #f))
         (set! ctor target)
         (set! results xs)]
        [_ (reject #f)]))
    (for-each visit (cdr body))
    (and ctor (= (hash-count widths) (length inputs))
         (kernel inputs (map (lambda (x) (hash-ref widths x)) inputs)
                 (reverse steps) ctor results))))

;; Raw arrays are private to the proven paths. An ordinary call never
;; returns one, including when a producer receives a packed argument.
(define materialize-input
  '(func $numeric.vector (param $v (ref eq)) (result (ref eq))
     (local $raw (ref $F64Array)) (local $a (ref $Array)) (local $n i32)
     (if (i32.eqz (ref.test (ref $F64Array) (local.get $v))) (then (return (local.get $v))))
     (local.set $raw (ref.cast (ref $F64Array) (local.get $v)))
     (local.set $n (array.len (local.get $raw)))
     (local.set $a (array.new $Array (ref.i31 (i32.const 0)) (local.get $n)))
     (block $done
       (loop $again
         (br_if $done (i32.eqz (local.get $n)))
         (local.set $n (i32.sub (local.get $n) (i32.const 1)))
         (array.set $Array (local.get $a) (local.get $n)
           (struct.new $Flonum (i32.const 0)
             (array.get $F64Array (local.get $raw) (local.get $n))))
         (br $again)))
     (struct.new $Vector (i32.const 0) (i32.const 0) (local.get $a))))

;; packed-name : symbol? -> symbol?
;;   Name a private entry with a final result-representation argument.
(define (packed-name name) (string->symbol (format "~a.packed" name)))

(struct use (parent index next destination))
(struct flow (stores reads locals))

;; index-flow : list? -> flow?
;;   Record every use and single definition. Track the destination only
;;   through the final expression of a sequencing block.
(define (index-flow f)
  (define stores (make-hasheq))
  (define locals (make-hasheq))
  (define reads (make-hasheq))
  ;; walk : datum? symbol? -> void?
  ;;   Reject stack writes, repeated assignments and local.tee as bindings.
  (define (walk w dest)
    (when (pair? w)
      (define op (car w))
      (when (and (eq? op 'local) (equal? (caddr w) '(ref eq)))
        (hash-set! locals (cadr w) #t))
      (when (and dest (not (eq? op 'block)))
        (hash-set! stores dest (and (not (hash-has-key? stores dest)) w)))
      (define target
        (case op
          [(local.set local.tee)
           (cond
             [(or (eq? op 'local.tee) (null? (cddr w)))
              (hash-set! stores (cadr w) #f) #f]
             [(equal? (caddr w) (Undefined)) #f]
             [else (cadr w)])]
          [(block) dest]
          [else #f]))
      (let loop ([args (cdr w)] [i -1])
        (when (pair? args)
          (define child (car args))
          (when (and (pair? child) (eq? (car child) 'local.get))
            (define x (cadr child))
            (hash-set! reads x
                       (cons (use w i (and (pair? (cdr args)) (cadr args)) dest)
                             (hash-ref reads x '()))))
          (walk child (and (null? (cdr args)) target))
          (loop (cdr args) (add1 i))))))
  (walk f #f)
  (flow stores reads locals))

;; chain-use? : use? -> boolean?
;;   A boxed numeric operand always has an adjacent dummy payload.
(define (chain-use? u)
  (define w (use-parent u))
  (and (eq? (car w) 'call) (memq (cadr w) '($chain-add $chain-mul $chain-sub))
       (equal? (use-next u) '(f64.const 0))))

;; Arithmetic calls receiving an unboxed field can stay unboxed through
;; one more single-assignment temporary if every use is a chain operand.
(define binary-ops (hasheq '$+/2 '$chain-add '$-/2 '$chain-sub '$*/2 '$chain-mul))

;; binary-use? : datum? -> boolean?
;;   Require two evaluated operands. Never move a call across another effect.
(define (binary-use? w)
  (match w
    [`(call ,op (local.get ,_) (local.get ,_)) (hash-has-key? binary-ops op)]
    [_ #f]))

(struct summary (name fields children))

;; private-reads : symbol? flow? symbol? integer? hash? hash? procedure? -> (or/c #f summary?)
;;   Check every use before authorizing any rewrite, including calls inside
;;   untaken branches. Summaries are shared between callers.
(define (private-reads name info x width getters kernels follow)
  (let/ec reject
    (define uses (hash-ref (flow-reads info) x '()))
    (define fields (make-hasheq))
    (define children '())
    ;; destination : use? -> (or/c #f symbol?)
    ;;   Require the sole definition of an ordinary local.
    (define (destination u)
      (define v (use-destination u))
      (and v (hash-ref (flow-locals info) v #f)
           (eq? (use-parent u) (hash-ref (flow-stores info) v #f)) v))
    (for ([u uses])
      (define w (use-parent u))
      (define target (and (memq (car w) '(call return_call)) (cadr w)))
      (cond
        [(hash-ref kernels target #f) (void)]
        [(hash-ref getters target #f)
         => (lambda (i)
              (define field (destination u))
              (unless (and (< i width) field (eq? (car w) 'call)) (reject #f))
              (hash-set! fields field i)
              (for ([operand (in-list (hash-ref (flow-reads info) field '()))])
                (unless (chain-use? operand)
                  (unless (binary-use? (use-parent operand)) (reject #f))
                  (define result (destination operand))
                  (when (and result (andmap chain-use? (hash-ref (flow-reads info) result '())))
                    (hash-set! fields result 'arithmetic)))))]
        [(and target (follow target (use-index u)))
         => (lambda (child) (set! children (cons child children)))]
        [else (reject #f)]))
    (and (pair? uses) (summary name fields children))))

;; tail-call : datum? -> datum?
;;   Follow the final result through sequencing blocks only.
(define (tail-call w)
  (if (and (pair? w) (eq? (car w) 'block) (pair? (cdr w))) (tail-call (last w)) w))

;; forward-header : list? -> (values list? list? list?)
;;   Keep a scalar closure's declared type on its public entry. The private
;;   worker receives the same environment but adds an i32 result selector.
(define (forward-header f)
  (match (cddr f)
    [(list* (and type (list 'type (or '$NullaryClosureCode '$UnaryClosureCode
                                     '$BinaryClosureCode '$TernaryClosureCode)))
            (and env '(param $clos (ref $Closure))) rest)
     (define-values (args body) (splitf-at rest value-param?))
     (values (list type) (cons env args) body)]
    [rest
     (define-values (params body) (splitf-at rest value-param?))
     (values '() params body)]))

;; forward-target : list? hash? -> (or/c #f symbol?)
;;   A direct scalar wrapper may pass the requested representation on to
;;   its tail callee. The prefix still runs exactly once in the same frame.
(define (forward-target f kernels)
  (define-values (types params body) (forward-header f))
  (and (<= 1 (length params) 4) (pair? body) (equal? (car body) '(result (ref eq)))
       (match (tail-call (last body))
         [`(return_call ,name . ,_) (and (hash-ref kernels name #f) name)]
         [_ #f])))

;; forward : list? -> list?
;;   Preserve the ordinary entry and specialize only the final tail call.
(define (forward f)
  (define name (cadr f))
  (define-values (types params body) (forward-header f))
  ;; finish : list? -> list?
  ;;   Select the packed worker at the already proven tail call.
  (define (finish w)
    (match w
      [`(return_call ,target . ,args)
       `(return_call ,(packed-name target) ,@args (local.get $pack))]
      [_ (append (drop-right w 1) (list (finish (last w))))]))
  `((func ,name ,@types ,@params (result (ref eq))
      (return_call ,(packed-name name) ,@(for/list ([p params]) `(local.get ,(cadr p))) (i32.const 0)))
    (func ,(packed-name name) ,@params (param $pack i32)
      ,@(drop-right body 1) ,(finish (last body)))))

;; plan-packing : hash? hash? hash? (or/c #f procedure?) -> (values hash? hash? hash? hash?)
;;   Index functions once. Bound the depth, argument position and width of
;;   memoized summaries, then mark the reachable summaries only once.
(define (plan-packing definitions kernels getters approve-record?)
  (define forwards (make-hasheq))
  (define requested (make-hasheq))
  (define packed (make-hasheq))
  (define fields (make-hasheq))
  (define flows (make-hasheq))
  (define summaries (make-hash))
  (define selected (make-hasheq))
  ;; lookup : symbol? -> flow?
  ;;   Index a function lazily and share its uses across all requests.
  (define (lookup name)
    (hash-ref! flows name (lambda () (index-flow (hash-ref definitions name)))))
  ;; argument : symbol? integer? -> (or/c #f symbol?)
  ;;   Count the optional closure argument, but only follow Racket values.
  (define (argument target i)
    (define body (cddr (hash-ref definitions target)))
    (let loop ([ps (dropf body (lambda (w) (memq (car w) '(type export))))] [j i])
      (cond
        [(or (null? ps) (not (eq? (caar ps) 'param))) #f]
        [(positive? j) (loop (cdr ps) (sub1 j))]
        [else (and (value-param? (car ps)) (cadar ps))])))
  ;; prove : symbol? symbol? integer? integer? -> (or/c #f summary?)
  ;;   Follow direct parameter uses. Stop at unknown callees or the depth bound.
  (define (prove name x width depth)
    ;; follow : symbol? integer? -> (or/c #f summary?)
    ;;   Each call consumes one unit of depth, including recursive calls.
    (define (follow target i)
      (and (positive? depth) (<= 0 i 3) (hash-has-key? definitions target)
           (hash-ref! summaries (list target i width depth)
                      (lambda ()
                        (define p (argument target i))
                        (and p (not (hash-has-key? (flow-stores (lookup target)) p))
                             (prove target p width (sub1 depth)))))))
    (private-reads name (lookup name) x width getters kernels follow))
  ;; select! : summary? -> void?
  ;;   Commit consumer changes only after the entire result path succeeds.
  (define (select! s)
    (unless (hash-has-key? selected s)
      (hash-set! selected s #t)
      (define dest (hash-ref! fields (summary-name s) make-hasheq))
      (for ([(k v) (in-hash (summary-fields s))]) (hash-set! dest k v))
      (for-each select! (summary-children s))))
  (for ([(name f) (in-hash definitions)] #:unless (hash-has-key? kernels name))
    (define target (forward-target f kernels))
    (when target (hash-set! forwards name target)))
  ;; candidate? : datum? -> boolean?
  ;;   Avoid building local-use maps in functions without a suitable call.
  (define (candidate? v)
    (and (pair? v)
         (or (and (eq? (car v) 'call)
                  (or (hash-has-key? kernels (cadr v)) (hash-has-key? forwards (cadr v))))
             (ormap candidate? (cdr v)))))
  (define records (make-hash))
  (define max-groups 4)
  ;; record-slot : flow? symbol? -> (or/c #f pair?)
  ;;   Require one use in a fresh constructor with fields in parameter order.
  (define (record-slot info x)
    (and (hash-has-key? (flow-locals info) x)
         (match (hash-ref (flow-reads info) x '())
           [(list (use (list* (or 'call 'return_call) name args) i _ _))
            #:when (< -1 i max-width)
            (define width (length args))
            (and (<= 1 width max-width) (< i width)
                 (constructor? (hash-ref definitions name #f) width)
                 (cons name i))]
           [_ #f])))
  ;; request! : symbol? symbol? symbol? symbol? -> void?
  ;;   Rewrite the producer and retain the ordinary result ABI elsewhere.
  (define (request! name x producer target)
    (hash-set! requested producer #t)
    (hash-set! requested target #t)
    (hash-ref! fields name make-hasheq)
    (hash-set! (hash-ref! packed name make-hasheq) x #t))
  (for ([(name f) (in-hash definitions)] #:when (candidate? f))
    (for ([(x rhs) (in-hash (flow-stores (lookup name)))]
          #:when (and rhs (eq? (car rhs) 'call)))
      (define target (cadr rhs))
      (define producer (hash-ref forwards target target))
      (define k (hash-ref kernels producer #f))
      (when k
        (define s (prove name x (length (kernel-results k)) 2))
        (cond
          [s (select! s) (request! name x producer target)]
          [(and approve-record? (<= (hash-count records) max-groups) (record-slot (lookup name) x))
           => (lambda (key)
                (hash-update! records key
                              (lambda (sites) (cons (list name x producer target) sites)) '()))]))))
  ;; Group by constructor and slot, never by allocation site. If there are
  ;; too many groups, skip all of them independently of hash iteration order.
  (when (<= (hash-count records) max-groups)
    (for ([(key sites) (in-hash records)])
      (when (approve-record? (car key) (cdr key) kernels)
        (for ([site (in-list sites)]) (apply request! site)))))
  (values forwards requested packed fields))

;; payload : symbol? -> symbol?
;;   Keep a parallel unboxed payload for each projection that feeds a chain.
(define (payload x) (prefixed-symbol "$numeric.raw." x))

;; rewrite-consumer : list? hash? hash? hash? -> list?
;;   Preserve evaluation order, including all effects in an ANF prefix.
(define (rewrite-consumer f packed fields used)
  ;; operand : symbol? -> list?
  ;;   Supply a chain operand with its guarded payload where available.
  (define (operand x)
    `((local.get ,x) ,(if (hash-has-key? fields x) `(local.get ,(payload x)) '(f64.const 0))))
  ;; rewrite : datum? [symbol?] -> datum?
  ;;   Carry the destination through result blocks without moving their operands.
  (define (rewrite w [dest #f])
    (define i (hash-ref fields dest #f))
    (match w
      [`(local ,x (ref eq)) #:when (hash-has-key? fields x)
       `(local ,x (ref null eq))]
      [`(local.set ,x ,rhs)
       `(local.set ,x ,(rewrite rhs (and (not (equal? rhs (Undefined))) x)))]
      [`(block . ,body) #:when dest
       (define prefix (drop-right body 1))
       `(block ,@(for/list ([v prefix])
                   (if (and i (equal? v '(result (ref eq)))) '(result (ref null eq)) (rewrite v)))
               ,(rewrite (last body) dest))]
      [`(call ,op (local.get ,x) (local.get ,y))
       #:when (and (hash-has-key? binary-ops op)
                   (or (hash-has-key? fields x) (hash-has-key? fields y)))
       (define helper (hash-ref binary-ops op))
       (hash-set! used helper #t)
       (define expr `(call ,helper ,@(operand x) ,@(operand y)))
       (if (eq? i 'arithmetic)
           `(block (result (ref null eq)) (local.set ,(payload dest) ,expr))
           `(call $chain-box ,expr))]
      [`(call ,_ (local.get ,v)) #:when (exact-nonnegative-integer? i)
       `(if (result (ref null eq)) (ref.test (ref $F64Array) (local.get ,v))
            (then (local.set ,(payload dest)
                    (array.get $F64Array (ref.cast (ref $F64Array) (local.get ,v)) (i32.const ,i)))
                  (ref.null eq))
            (else ,w))]
      [`(call ,name . ,args) #:when (hash-has-key? packed dest)
       `(call ,(packed-name name) ,@(map rewrite args) (i32.const 1))]
      [`(call ,(and op (or '$chain-add '$chain-mul '$chain-sub)) . ,args)
       `(call ,op
          ,@(for/list ([a args] [previous (cons #f args)])
              (match previous
                [`(local.get ,x) #:when (hash-has-key? fields x) `(local.get ,(payload x))]
                [_ (rewrite a)])))]
      [(? pair?) (map rewrite w)]
      [_ w]))
  (define-values (head body)
    (splitf-at (cddr f) (lambda (w) (memq (car w) '(export type param result)))))
  `(func ,(cadr f) ,@head
     ,@(for/list ([v body] #:when (and (eq? (car v) 'local) (hash-has-key? fields (cadr v))))
         `(local ,(payload (cadr v)) f64))
     ,@(map rewrite body)))

;; loader-name : integer? -> symbol?
;;   Deduplicate the checked projection for each bounded input width.
(define (loader-name n) (prefixed-symbol "$numeric.load." n))

;; loader : integer? boolean? -> list?
;;   Leave a miss flag under the fields. No casts or accesses precede their
;;   guards. A miss returns dummy values discarded by the caller.
(define (loader n packed?)
  `(func ,(loader-name n) (param $v (ref eq)) (result i32 ,@(make-list n 'f64))
     (local $a (ref $Array)) (local $x (ref eq))
     ,@(if packed?
           `((local $raw (ref $F64Array)))
           '())
     (block $miss
       ,@(if packed?
             `((if (ref.test (ref $F64Array) (local.get $v))
                   (then
                    (local.set $raw (ref.cast (ref $F64Array) (local.get $v)))
                    (br_if $miss (i32.lt_u (array.len (local.get $raw)) (i32.const ,n)))
                    (return (i32.const 0)
                       ,@(for/list ([i (in-range n)])
                           `(array.get $F64Array (local.get $raw) (i32.const ,i)))))))
             '())
       (br_if $miss (i32.eqz (ref.test (ref $Vector) (local.get $v))))
       (local.set $a (struct.get $Vector $arr (ref.cast (ref $Vector) (local.get $v))))
       (br_if $miss (i32.lt_u (array.len (local.get $a)) (i32.const ,n)))
       (i32.const 0)
       ,@(append*
          (for/list ([i (in-range n)])
            `((br_if $miss
                (i32.eqz (ref.test (ref $Flonum)
                            (local.tee $x (array.get $Array (local.get $a) (i32.const ,i))))))
              ,(flonum-payload '(local.get $x)))))
       (return))
     (i32.const 1) ,@(make-list n '(f64.const 0))))

;; emit : list? kernel? boolean? boolean? -> list?
;;   Keep the original signature and use the unchanged body on any miss.
(define (emit f k packed? accepts-packed?)
  (match-define (kernel inputs widths steps ctor results) k)
  (define original (prefixed-symbol "$numeric.original." (cadr f)))
  (define params (for/list ([x inputs]) `(param ,x (ref eq))))
  (define reads
    (for/list ([x inputs] [n widths])
      (for/list ([i (in-range n)]) (field-name x i))))
  (define name (cadr f))
  (define args (for/list ([x inputs]) `(local.get ,x)))
  (append
   (if packed?
       `((func ,name ,@params (result (ref eq))
           (return_call ,(packed-name name) ,@args (i32.const 0))))
       '())
   (list
    `(func ,(if packed? (packed-name name) name) ,@params
      ,@(if packed? '((param $pack i32)) '()) (result (ref eq))
      ,@(for/list ([x (append (append* reads) (map car steps))]) `(local ,x f64))
      (block $miss
        ,@(append*
           (for/list ([x inputs] [n widths] [slots reads])
             `((call ,(loader-name n) (local.get ,x))
               ,@(for/list ([slot (in-list (reverse slots))]) `(local.set ,slot))
               (br_if $miss))))
        ,@(for/list ([step steps]) `(local.set ,@step))
        ,@(if packed?
              `((if (local.get $pack)
                    (then (return (array.new_fixed $F64Array ,(length results)
                                    ,@(for/list ([x results]) `(local.get ,x)))))))
              '())
        (return_call ,ctor
          ,@(for/list ([x results]) `(struct.new $Flonum (i32.const 0) (local.get ,x)))))
      (return_call ,original
        ,@(if accepts-packed? (for/list ([x args]) `(call $numeric.vector ,x)) args)))
    `(func ,original ,@(cddr f)))))

;; specialize-numeric-vectors : list? list? [hash?] [procedure?] -> list?
;;   Limit analysis to arithmetic candidates and emit helpers only on success.
(define (specialize-numeric-vectors forms candidates [used (make-hasheq)] [approve-record? #f])
  (define definitions (make-hasheq))
  (define getters (make-hasheq))
  (for ([f forms] #:when (eq? (car f) 'func))
    (hash-set! definitions (cadr f) f)
    (define i (accessor-index f))
    (when i (hash-set! getters (cadr f) i)))
  (define kernels (make-hasheq))
  (define widths (make-hasheq))
  (for ([name candidates])
    (define k (analyze (hash-ref definitions name) definitions getters))
    (when k
      (hash-set! kernels name k)
      (for ([n (kernel-widths k)]) (hash-set! widths n #t))))
  (cond
    [(hash-empty? kernels) forms]
    [else
     (define-values (forwards requested packed fields) (plan-packing definitions kernels getters approve-record?))
     (define packed? (not (hash-empty? requested)))
     (append (if packed? (list materialize-input) '())
             (for/list ([n (sort (hash-keys widths) <)]) (loader n packed?))
             (append*
              (for/list ([f forms])
                (define name (and (eq? (car f) 'func) (cadr f)))
                (define k (hash-ref kernels name #f))
                (define pack? (hash-has-key? requested name))
                (cond
                  [k (emit f k pack? packed?)]
                  [else
                   (define body
                     (if (hash-has-key? fields name)
                         (rewrite-consumer f (hash-ref packed name #hasheq()) (hash-ref fields name) used)
                         f))
                   (if (and pack? (hash-has-key? forwards name)) (forward body) (list body))]))))]))
