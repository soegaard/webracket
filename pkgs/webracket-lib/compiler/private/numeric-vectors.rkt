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
(struct flow (stores reads))

;; index-flow : list? -> flow?
;;   Record every use and single definition. Track the destination only
;;   through the final expression of a sequencing block.
(define (index-flow f)
  (define stores (make-hasheq))
  (define reads (make-hasheq))
  ;; walk : datum? symbol? -> void?
  ;;   Reject stack writes, repeated assignments and local.tee as bindings.
  (define (walk w dest)
    (when (pair? w)
      (define op (car w))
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
  (flow stores reads))

;; chain-use? : use? -> boolean?
;;   A boxed numeric operand always has an adjacent dummy payload.
(define (chain-use? u)
  (define w (use-parent u))
  (and (eq? (car w) 'call) (memq (cadr w) '($chain-add $chain-mul $chain-sub))
       (equal? (use-next u) '(f64.const 0))))

;; private-reads : flow? symbol? integer? hash? hash? -> (or/c #f list?)
;;   Never pack a result with an unaccounted read, even in an untaken branch.
(define (private-reads info x width getters kernels)
  (let/ec reject
    (define uses (hash-ref (flow-reads info) x '()))
    (define fields '())
    (for ([u uses])
      (define w (use-parent u))
      (define name (and (memq (car w) '(call return_call)) (cadr w)))
      (define field (use-destination u))
      (cond
        [(hash-ref kernels name #f) (void)]
        [(hash-ref getters name #f)
         => (lambda (i)
              (unless (and (< i width) field (eq? (car w) 'call)
                           (eq? w (hash-ref (flow-stores info) field #f))
                           (andmap chain-use? (hash-ref (flow-reads info) field '())))
                (reject #f))
              (set! fields (cons (cons field i) fields)))]
        [else (reject #f)]))
    (and (pair? uses) fields)))

;; payload : symbol? -> symbol?
;;   Keep a parallel unboxed payload for each projection that feeds a chain.
(define (payload x) (prefixed-symbol "$numeric.raw." x))

;; rewrite-consumer : list? hash? hash? -> list?
;;   Preserve evaluation order, including all effects in an ANF prefix.
(define (rewrite-consumer f packed fields)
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
      [`(call ,_ (local.get ,v)) #:when i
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

;; pack-results : list? hash? hash? hash? -> list?
;;   Change only calls with a proven private result. Share the numeric body
;;   between the ordinary and packed entries.
(define (pack-results f kernels getters requested)
  (define info (index-flow f))
  (define packed (make-hasheq))
  (define fields (make-hasheq))
  (for ([(x rhs) (in-hash (flow-stores info))]
        #:when (and rhs (eq? (car rhs) 'call)))
    (define k (hash-ref kernels (cadr rhs) #f))
    (when k
      (define verified (private-reads info x (length (kernel-results k)) getters kernels))
      (when verified
        (hash-set! requested (cadr rhs) #t)
        (hash-set! packed x #t)
        (for ([entry verified]) (hash-set! fields (car entry) (cdr entry))))))
  (if (hash-empty? packed) f (rewrite-consumer f packed fields)))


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

;; specialize-numeric-vectors : list? list? -> list?
;;   Limit analysis to arithmetic candidates and emit helpers only on success.
(define (specialize-numeric-vectors forms candidates)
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
     (define requested (make-hasheq))
     (define rewritten
       (for/list ([f forms])
         (if (and (eq? (car f) 'func) (not (hash-has-key? kernels (cadr f))))
             (pack-results f kernels getters requested)
             f)))
     (define packed? (not (hash-empty? requested)))
     (append (if packed? (list materialize-input) '())
             (for/list ([n (sort (hash-keys widths) <)]) (loader n packed?))
             (append*
              (for/list ([f rewritten])
                (define k (and (eq? 'func (car f)) (hash-ref kernels (cadr f) #f)))
                (if k (emit f k (hash-has-key? requested (cadr f)) packed?) (list f)))))]))
