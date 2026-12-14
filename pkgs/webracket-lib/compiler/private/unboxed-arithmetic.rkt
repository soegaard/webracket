#lang racket/base

(require racket/match "wasm-utils.rkt")
(provide specialize-arithmetic-calls specialize-literal-division literal-division-helper)

;; specialize-literal-division : datum? (-> void?) -> datum?
;;   Pass a fresh literal numerator unboxed. Leave a known exact zero or
;;   nonnumeric immediate to the original call for its error behavior.
(define (specialize-literal-division call request-helper!)
  (match call
    [`(call $/2 (struct.new $Flonum (i32.const 0) ,(and x (list 'f64.const _))) ,y)
     (match y
       [`(ref.i31 (i32.const ,tag))
        (if (and (even? tag) (not (zero? tag)))
            `(struct.new $Flonum (i32.const 0)
                         (f64.div ,x (f64.const ,(exact->inexact (arithmetic-shift tag -1)))))
            call)]
       [else
        (request-helper!)
        `(call $literal-flonum-div ,x ,y)])]
    [_ call]))

;; literal-division-helper : -> datum?
;;   Evaluate the denominator once. Only exact zero raises a division error,
;;   so inexact signed zeros may go directly through Wasm division.
(define (literal-division-helper)
  `(func $literal-flonum-div (param $x f64) (param $y (ref eq)) (result (ref eq))
     (local $y/tag i32)
     (if (ref.test (ref i31) (local.get $y))
         (then
          (local.set $y/tag (i31.get_s (ref.cast (ref i31) (local.get $y))))
          (if (i32.and (i32.eqz (i32.and (local.get $y/tag) (i32.const 1)))
                       (i32.ne (local.get $y/tag) (i32.const 0)))
              (then
               (return
                (struct.new $Flonum (i32.const 0)
                            (f64.div (local.get $x)
                                     (f64.convert_i32_s (i32.shr_s (local.get $y/tag) (i32.const 1)))))))))
         (else
          (if (ref.test (ref $Flonum) (local.get $y))
              (then
               (return
                (struct.new $Flonum (i32.const 0)
                            (f64.div (local.get $x) ,(flonum-payload '(local.get $y)))))))))
     (return_call $/2 (struct.new $Flonum (i32.const 0) (local.get $x)) (local.get $y))))

;; Track individual definitions so the FFT swap and twiddle updates can
;; reuse the same mutable variable independently of its butterfly value.
(struct candidate (store copies calls escaped?) #:mutable)

;; raw-name : symbol? -> symbol?
;;   Use a reserved suffix for the new helper and payload local names.
(define (raw-name x)
  (string->symbol (format "~a.raw" x)))

;; arithmetic-helper : symbol? -> datum?
;;   The right operand is already a flonum. Restore it for mixed arithmetic
;;   and contract errors, leaving operand order and the result ABI intact.
(define (arithmetic-helper op)
  (define instr (if (eq? op '$loop-fl-add) 'f64.add 'f64.sub))
  `(func ,(raw-name op) (param $x (ref eq)) (param $y f64) (result (ref eq))
     (if (result (ref eq)) (ref.test (ref $Flonum) (local.get $x))
         (then (struct.new $Flonum (i32.const 0)
                           (,instr ,(flonum-payload '(local.get $x)) (local.get $y))))
         (else (call ,op (local.get $x) (struct.new $Flonum (i32.const 0) (local.get $y)))))))

;; rewrite-body : list? list? hash? -> list?
;;   Require every read of a delayed definition to be a copy or a supported
;;   right operand. Check the entire function, including reads outside loops.
(define (rewrite-body header forms producers)
  (define versions (make-hasheq))
  (define unsafe (make-hasheq))
  (define names (make-hasheq))
  (define candidates '())

  ;; lookup : symbol? -> (or/c candidate? #f)
  ;;   A read without a dominating store in this region may see any earlier
  ;;   definition, including a previous iteration. Disqualify the whole name.
  (define (lookup x)
    (hash-ref versions x (lambda () (hash-set! unsafe x #t) #f)))

  ;; observe! : datum? -> void?
  ;;   Inspect opaque operands without exporting assignments from inside them.
  (define (observe! w)
    (match w
      [`(local.get ,x)
       (define c (lookup x))
       (when c (set-candidate-escaped?! c #t))]
      [`(,(or 'local.set 'local.tee) ,x ,v)
       (hash-set! unsafe x #t)
       (observe! v)]
      [(? pair?) (for-each observe! w)]
      [_ (void)]))

  ;; assign! : datum? symbol? datum? -> void?
  ;;   Follow copies by version. A write replaces only its own destination.
  (define (assign! store dst rhs)
    (define next
      (cond
        [(hash-has-key? producers rhs)
         (observe! rhs)
         (define c (candidate store (list dst) '() #f))
         (set! candidates (cons c candidates))
         c]
        [else
         (match rhs
           [`(local.get ,src)
            (define c (lookup src))
            (when c (set-candidate-copies! c (cons dst (candidate-copies c))))
            c]
           [`(call ,(or '$loop-fl-add '$loop-fl-sub) ,(and x (list 'local.get _)) (local.get ,y))
            (observe! x)
            (define c (lookup y))
            (when c (set-candidate-calls! c (cons rhs (candidate-calls c))))
            #f]
           [_ (observe! rhs) #f])]))
    (hash-set! versions dst next))

  ;; region! : list? -> void?
  ;;   Never propagate definitions into or out of a branch, join or loop.
  (define (region! body)
    (hash-clear! versions)
    (for-each walk body)
    (hash-clear! versions))

  ;; walk : datum? -> void?
  ;;   Only anonymous blocks sequence statements transparently. Vector stores
  ;;   consume their operands here. No vector read is moved or reused.
  (define (walk w)
    (match w
      [`(local.set ,dst ,rhs) (assign! w dst rhs)]
      [(list* 'block (? pair?) _) (for-each walk (cdr w))]
      [(list* (or 'block 'loop 'then 'else) body) (region! body)]
      [(list 'drop (list* 'call '$loop-vector-set! _)) (observe! w)]
      [`(if ,tests ... (then ,a ...) (else ,b ...))
       (hash-clear! versions)
       (for-each observe! tests)
       (region! a)
       (region! b)]
      [(list* (or 'local 'param) x _) (hash-set! names x #t)]
      [(list 'result _) (void)]
      [(? pair?) (observe! w) (hash-clear! versions)]
      [_ (void)]))

  (for-each walk header)
  (for-each walk forms)
  (define edits (make-hasheq))
  (define extra '())
  ;; At most two payload locals and four call sites per function. Addition
  ;; with exact zero can return its right operand unchanged. Only one addition
  ;; may observe a delayed box. Subtraction always computes a separate result.
  (for ([c (in-list candidates)] #:break (= (length extra) 2)
        #:unless (or (candidate-escaped? c)
                     (for/or ([x (in-list (candidate-copies c))]) (hash-has-key? unsafe x))))
    (match (candidate-calls c)
      [(list a b) #:when (not (eq? (cadr a) (cadr b)))
       (define store (candidate-store c))
       (define raw (raw-name (cadr store)))
       (unless (hash-has-key? names raw)
         (hash-set! names raw #t)
         (set! extra (cons `(local ,raw f64) extra))
         (match-define `(local.set ,x (if ,result ,guard
                                        (then (struct.new $Flonum (i32.const 0) ,value)) ,fallback))
           store)
         ;; A successful numeric fallback can never return void.
         (hash-set! edits store
                    `(local.set ,x (if ,result ,guard
                                       (then (local.set ,raw ,value) (global.get $void))
                                       ,fallback)))
         (for ([call (in-list (candidate-calls c))])
           (match-define `(call ,op ,lhs ,rhs) call)
           (hash-set! edits call
                      `(if (result (ref eq)) (ref.eq ,rhs (global.get $void))
                           (then (call ,(raw-name op) ,lhs (local.get ,raw)))
                           (else ,call)))))]
      [_ (void)]))

  (cond
    [(null? extra) forms]
    [else
     (let/ec decline
       ;; replace : datum? -> datum?
       ;;   Reject shared instruction trees. The same call in a second
       ;;   position could read a different definition of its operand.
       (define (replace w)
         (cond
           [(hash-ref edits w #f)
            => (lambda (replacement)
                 (when (eq? replacement 'seen) (decline forms))
                 (hash-set! edits w 'seen)
                 replacement)]
           [(pair? w) (map replace w)]
           [else w]))
       (append extra (map replace forms)))]))

;; specialize-arithmetic-calls : list? hash? -> list?
;;   Share the two private helpers across functions with eligible products.
(define (specialize-arithmetic-calls functions producers)
  (cond
    [(hash-empty? producers) functions]
    [else
     (define used? #f)
     (define rewritten
       (for/list ([f (in-list functions)])
         (match f
           [`(func ,name ,header ... (result (ref eq)) ,body ...)
            (define result (rewrite-body header body producers))
            (cond
              [(eq? result body) f]
              [else
               (set! used? #t)
               `(func ,name ,@header (result (ref eq)) ,@result)])]
           [_ f])))
     (if used?
         (list* (arithmetic-helper '$loop-fl-add) (arithmetic-helper '$loop-fl-sub) rewritten)
         functions)]))
