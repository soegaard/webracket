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

;; loader-name : integer? -> symbol?
;;   Deduplicate the checked projection for each bounded input width.
(define (loader-name n) (prefixed-symbol "$numeric.load." n))

;; loader : integer? -> list?
;;   Leave a miss flag under the fields. No casts or accesses precede their
;;   guards. A miss returns dummy values discarded by the caller.
(define (loader n)
  `(func ,(loader-name n) (param $v (ref eq)) (result i32 ,@(make-list n 'f64))
     (local $a (ref $Array)) (local $x (ref eq))
     (block $miss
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

;; emit : list? kernel? -> list?
;;   Keep the original signature and use the unchanged body on any miss.
(define (emit f k)
  (match-define (kernel inputs widths steps ctor results) k)
  (define original (prefixed-symbol "$numeric.original." (cadr f)))
  (define params (for/list ([x inputs]) `(param ,x (ref eq))))
  (define reads
    (for/list ([x inputs] [n widths])
      (for/list ([i (in-range n)]) (field-name x i))))
  (list
   `(func ,(cadr f) ,@params (result (ref eq))
      ,@(for/list ([x (append (append* reads) (map car steps))]) `(local ,x f64))
      (block $miss
        ,@(append*
           (for/list ([x inputs] [n widths] [slots reads])
             `((call ,(loader-name n) (local.get ,x))
               ,@(for/list ([slot (in-list (reverse slots))]) `(local.set ,slot))
               (br_if $miss))))
        ,@(for/list ([step steps]) `(local.set ,@step))
        (return_call ,ctor
          ,@(for/list ([x results]) `(struct.new $Flonum (i32.const 0) (local.get ,x)))))
      (return_call ,original ,@(for/list ([x inputs]) `(local.get ,x))))
   `(func ,original ,@(cddr f))))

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
     (append (map loader (sort (hash-keys widths) <))
             (append*
              (for/list ([f forms])
                (define k (and (eq? 'func (car f)) (hash-ref kernels (cadr f) #f)))
                (if k (emit f k) (list f)))))]))
