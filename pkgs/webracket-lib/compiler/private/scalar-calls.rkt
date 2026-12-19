#lang racket/base

(require racket/match "wasm-utils.rkt" (only-in "immediates.rkt" fixnum-mask))
(provide specialize-scalar-calls projection-index)

;; A typed wrapper projects one capture and forwards the remaining arguments
;; unchanged. Keep both its checked entry and its addressable scalar entry.
(struct transfer (target layout field arity))

;; scalar-transfer : list? -> (or/c transfer? #f)
;;   Accept only a single tail transfer, optionally after a dead local prefill.
(define (scalar-transfer f)
  (match f
    [`(func ,name (type ,_) (param $clos (ref $Closure))
            (param ,xs (ref eq)) ... (result (ref eq)) ,body ...)
     (define tail
       (match body
         [(list t) t]
         [`((local ,x (ref eq)) (local.set ,x ,(== (Undefined))) ,t) t]
         [_ #f]))
     (match tail
       [`(return_call ,to
                      (struct.get ,layout ,field (ref.cast (ref ,layout) (local.get $clos)))
                      (local.get ,ys) ...)
        (and (not (eq? name to))
             (memq layout '($Closure1 $Closure2 $Closure3))
             (memq field '($free0 $free1 $free2))
             (equal? xs ys)
             (transfer to layout field (length xs)))]
       [_ #f])]
    [_ #f]))

;; forward-call : transfer? list? -> (or/c list? #f)
;;   Preserve the first operand exactly once. Only move the projection past
;;   non-trapping leaves. The narrower layout cast implies the closure cast.
(define (forward-call t call)
  (match call
    [`(,op ,_ ,clos ,args ...)
     #:when (and (= (length args) (transfer-arity t))
                 (for/and ([arg (in-list args)])
                   (match arg
                     [`(local.get ,_) #t]
                     [`(ref.i31 (i32.const ,_)) #t]
                     [_ #f])))
     (define src
       (match clos
         [`(ref.cast (ref $Closure) ,v) v]
         [`(local.get ,_) clos]
         [_ #f]))
     (define layout (transfer-layout t))
     (and src
          `(,op ,(transfer-target t)
                (struct.get ,layout ,(transfer-field t) (ref.cast (ref ,layout) ,src))
                ,@args))]
    [_ #f]))

;; projection-index : datum? -> (or/c #f natural?)
;;   Recognize only a direct, effect-free projection at a small literal index.
(define (projection-index f)
  (match f
    [`(func ,_ (param ,v (ref eq)) (result (ref eq))
            (return_call $vector-ref (local.get ,v) ,index))
     (for/first ([i (in-range 4)] #:when (equal? index (Imm i))) i)]
    [_ #f]))

;; guarded-projection : natural? list? -> (or/c #f list?)
;;   Read a stable local at the original call site. A bad type or short
;;   vector still calls the accessor for its original check and diagnostic.
(define (guarded-projection idx call)
  (match call
    [`(call ,_ (local.get ,v))
     (define arr `(struct.get $Vector $arr (ref.cast (ref $Vector) (local.get ,v))))
     `(block $projection.read (result (ref eq))
        (if (ref.test (ref $Vector) (local.get ,v))
            (then
             (if (i32.gt_u (array.len ,arr) (i32.const ,idx))
                 (then (br $projection.read (array.get $Array ,arr (i32.const ,idx)))))))
        ,call)]
    [_ #f]))

;; local-predicate : symbol? list? -> (or/c #f list?)
;;   Mirror the runtime tests on a stable local. Keep effectful operands,
;;   stack calls and tail transfers intact.
(define (local-predicate op form)
  (match form
    [`(call ,_ ,(and arg (list 'local.get _)))
     (define test
       (case op
         [($symbol?) `(ref.test (ref $Symbol) ,arg)]
         [($number?)
          `(if (result i32) (ref.test i31ref ,arg)
               (then (i32.eqz (i32.and (i31.get_s (ref.cast i31ref ,arg))
                                       (i32.const ,fixnum-mask))))
               (else (ref.test (ref $Number) ,arg)))]))
     `(select (result (ref eq)) (global.get $true) (global.get $false) ,test)]
    [_ #f]))

;; Derive the right-to-left field paths once for Racket's 28 selectors.
(define selector-names
  '(caar cadr cdar cddr caaar caadr cadar caddr cdaar cdadr cddar cdddr
    caaaar caaadr caadar caaddr cadaar cadadr caddar cadddr
    cdaaar cdaadr cdadar cdaddr cddaar cddadr cdddar cddddr))
(define selector-paths
  (for/hasheq ([name (in-list selector-names)])
    (define s (symbol->string name))
    (values ($ name)
            (for/list ([i (in-range (- (string-length s) 2) 0 -1)])
              (if (char=? (string-ref s i) #\a) '$a '$d)))))

;; profitable-selectors? : list? -> boolean?
;;   Skip modules where only loop-free leaves use selectors in non-tail
;;   position. Stop at the first qualifying function. Never follow a call.
(define (profitable-selectors? fs)
  (define local-functions
    (for/hasheq ([f (in-list fs)] #:when (and (pair? f) (eq? (car f) 'func)))
      (values (cadr f) #t)))
  (for/or ([f (in-list fs)])
    (define selector? #f)
    (define hot? #f)
    ;; visit : datum? -> boolean?
    ;;   Accumulate evidence within this function in either source order.
    (define (visit d)
      (and (pair? d)
           (begin
             (case (car d)
               [(loop) (set! hot? #t)]
               [(call return_call)
                (define op (cadr d))
                (when (hash-has-key? local-functions op) (set! hot? #t))
                (when (hash-has-key? selector-paths op)
                  (set! selector? #t)
                  (when (eq? (car d) 'return_call) (set! hot? #t)))])
             (or (and selector? hot?) (ormap visit (cdr d))))))
    (visit f)))

;; checked-accessor : symbol? symbol? -> list?
;;   On a failed cast retry the original primitive on the original input.
;;   Only the helper parameter is reread, never the caller's expression.
(define (checked-accessor op label)
  (define src '(local.get $arg))
  (define load
    (cond
      [(eq? op '$unboxed)
       ;; Read the live compiler cell, including an unsafe-undefined sentinel.
       ;; The separate initialization check stays at its original site.
       `(struct.get $Boxed $v (br_on_cast_fail $miss (ref eq) (ref $Boxed) ,src))]
      [else
       (for/fold ([x src]) ([field (in-list (hash-ref selector-paths op))])
         `(struct.get $Pair ,field (br_on_cast_fail $miss (ref eq) (ref $Pair) ,x)))]))
  `(func ,label (param $arg (ref eq)) (result (ref eq))
         (drop (block $miss (result (ref eq)) (return ,load)))
         (return_call ,op ,src)))

;; One private helper per module with a fused lookup. Both the list spine
;; and each entry must be pairs. On failure replay the original primitives
;; on the saved arguments to preserve the distinction between an assq error
;; and a cdr error on a miss. No user expressions are evaluated twice.
(define assq-value-helper
  '(func $fast.assq.value (param $key (ref eq)) (param $xs (ref eq)) (result (ref eq))
         (local $original (ref eq))
         (local $cell (ref $Pair))
         (local $entry (ref $Pair))
         (local.set $original (local.get $xs))
         (drop
          (block $miss (result (ref eq))
            (loop $search
              (local.set $cell
                         (br_on_cast_fail $miss (ref eq) (ref $Pair) (local.get $xs)))
              (local.set $entry
                         (br_on_cast_fail $miss (ref eq) (ref $Pair)
                                          (struct.get $Pair $a (local.get $cell))))
              (if (ref.eq (local.get $key) (struct.get $Pair $a (local.get $entry)))
                  (then (return (struct.get $Pair $d (local.get $entry)))))
              (local.set $xs (struct.get $Pair $d (local.get $cell)))
              (br $search))
            (unreachable)))
         (return_call $cdr (call $assq (local.get $key) (local.get $original)))))

;; local-read-counts : list? -> hash?
;;   Count original local reads once, including uses in nested branches.
(define (local-read-counts f)
  (define reads (make-hasheq))
  (let visit ([x f])
    (when (pair? x)
      (when (eq? (car x) 'local.get)
        (define name (cadr x))
        (hash-set! reads name (add1 (hash-ref reads name 0))))
      (for-each visit (cdr x))))
  reads)

;; specialize-scalar-calls : list? [(or/c #f hash?)] -> list?
;;   Index once and fold at most one layer per original call. Neither chase
;;   forwarding chains nor revisit new expressions. Share unchanged subtrees.
(define (specialize-scalar-calls fs [used #f])
  (define transfers
    (for/hasheq ([f (in-list fs)] #:do [(define t (scalar-transfer f))] #:when t)
      (values (cadr f) t)))
  ;; Reuse the vector analysis's exact accessor shape. A module budget
  ;; bounds growth even when a getter has many callers.
  (define projections
    (for/hasheq ([f (in-list fs)] #:do [(define i (projection-index f))] #:when i)
      (values (cadr f) i)))
  (define simple-primitives?
    (or (not used) (hash-has-key? used 'unboxed) (hash-has-key? used 'assq)
        (hash-has-key? used 'cons)
        (hash-has-key? used 'number?) (hash-has-key? used 'symbol?)))
  (define selectors?
    (and (or (not used) (for/or ([name (in-list selector-names)]) (hash-has-key? used name)))
         (profitable-selectors? fs)))
  (define accessors (make-hasheq))
  ;; local-access : list? -> (or/c #f list?)
  ;;   Share one checked entry per operation, preserving tail calls.
  (define (local-access form)
    (define op (cadr form))
    (and (or (eq? op '$unboxed) (and selectors? (hash-has-key? selector-paths op)))
         (pair? (cddr form)) (null? (cdddr form))
         (let ([label (hash-ref! accessors op (lambda () (prefixed-symbol "$fast." op)))])
           (list (car form) label (caddr form)))))
  ;; Each top-level function owns a lazy use index. Most functions never
  ;; need it. Never propagate local facts between functions.
  (define current-function #f)
  (define reads #f)
  ;; single-read? : symbol? -> boolean?
  ;;   Require the adjacent consumer to be the only read in this function.
  (define (single-read? name)
    (and current-function
         (begin
           (unless reads (set! reads (local-read-counts current-function)))
           (= 1 (hash-ref reads name 0)))))
  (define needs-assq-value? #f)
  ;; simplify-block : list? -> (or/c #f list?)
  ;;   Fuse adjacent producers and consumers, preserving branch polarity
  ;;   and the left-to-right evaluation of lookup operands.
  (define (simplify-block form)
    (match form
      [`(block (result (ref eq))
               (block (local.set ,x (select (result (ref eq)) (global.get $true)
                                            (global.get $false) ,test)))
               (if (result (ref eq)) (ref.eq (local.get ,x) (global.get $false)) ,yes ,no))
       (and (single-read? x) `(if (result (ref eq)) (i32.eqz ,test) ,yes ,no))]
      [`(block (result (ref eq))
               (block (local.set ,x (call $assq ,key ,xs)))
               (return_call $cdr (local.get ,x)))
       (set! needs-assq-value? #t)
       `(return_call $fast.assq.value ,key ,xs)]
      [_ #f]))
  (define remaining 6)
  ;; walk : datum? -> datum?
  ;;   Visit actuals before rewriting their enclosing call.
  (define (walk d)
    (cond
      [(not (pair? d)) d]
      [(eq? (car d) 'func)
       (set! current-function d)
       (set! reads #f)
       (begin0 (walk-list d) (set! current-function #f))]
      [else
       (define form (walk-list d))
       (or (and (eq? (car d) 'block) (simplify-block form))
           (and (eq? (car d) 'call)
                (case (cadr d)
                  [($number? $symbol?) (local-predicate (cadr d) form)]
                  [($cons)
                   ;; Both operands have already been evaluated. Allocate a
                   ;; fresh pair with the same initial hash as the runtime.
                   (match form
                     [`(call $cons (local.get ,a) (local.get ,d))
                      `(struct.new $Pair (i32.const 0) (local.get ,a) (local.get ,d))]
                     [_ #f])]
                  [else #f]))
           (and (memq (car d) '(call return_call))
                (local-access form))
           (and (memq (car d) '(call return_call))
                (let ([t (hash-ref transfers (cadr d) #f)])
                  (and t (not (hash-has-key? transfers (transfer-target t)))
                       (forward-call t form))))
           (and (positive? remaining) (eq? (car d) 'call)
                (let* ([idx (hash-ref projections (cadr d) #f)]
                       [fast (and idx (guarded-projection idx form))])
                  (when fast (set! remaining (sub1 remaining)))
                  fast))
           form)]))
  ;; walk-list : list? -> list?
  ;;   Rebuild only paths to changed operands.
  (define (walk-list xs)
    (cond
      [(null? xs) xs]
      [else
       (define a (walk (car xs)))
       (define d (walk-list (cdr xs)))
       (if (and (eq? a (car xs)) (eq? d (cdr xs))) xs (cons a d))]))
  (cond
    [(and (not simple-primitives?) (not selectors?) (hash-empty? transfers) (hash-empty? projections)) fs]
    [else
     (define result (walk-list fs))
     ;; Deterministic order over a fixed set of primitive names.
     (append (for/list ([op (in-list (sort (hash-keys accessors) symbol<?))])
               (checked-accessor op (hash-ref accessors op)))
             (if needs-assq-value? (cons assq-value-helper result) result))]))

(module+ test
  (require rackunit racket/list)
  (define wrapper
    `(func $outer (type $BinaryClosureCode) (param $clos (ref $Closure))
           (param $a (ref eq)) (param $b (ref eq)) (result (ref eq))
           (local $tmp (ref eq)) (local.set $tmp ,(Undefined))
           (return_call $worker (struct.get $Closure1 $free0 (ref.cast (ref $Closure1) (local.get $clos)))
                        (local.get $a) (local.get $b))))
  (test-case "typed scalar forwarding preserves call kind, arguments and addressable entry"
    (for ([op '(call return_call)])
      (define site `(,op $outer (ref.cast (ref $Closure) (call $once)) (local.get $b) (local.get $a)))
      (check-equal?
       (specialize-scalar-calls (list site wrapper '(ref.func $outer)))
       (list `(,op $worker (struct.get $Closure1 $free0 (ref.cast (ref $Closure1) (call $once)))
                   (local.get $b) (local.get $a))
             wrapper '(ref.func $outer)))))
  (test-case "keep effects, stack arguments and non-forwarding bodies"
    (define forms
      (list wrapper '(call $outer (local.get $c) (call $effect) (local.get $a))
            '(return_call $outer (local.get $c)) '(call_ref $BinaryClosureCode (local.get $c))))
    (check-eq? (specialize-scalar-calls forms) forms)
    (check-false
     (scalar-transfer
      '(func $f (type $UnaryClosureCode) (param $clos (ref $Closure))
             (param $a (ref eq)) (result (ref eq))
             (call $probe)
             (return_call $worker (struct.get $Closure1 $free0 (ref.cast (ref $Closure1) (local.get $clos)))
                          (local.get $a)))))))

(module+ test
  (test-case "guarded projection uses one fallback and bounds code growth"
    (define getter
      `(func $get (param $v (ref eq)) (result (ref eq))
             (return_call $vector-ref (local.get $v) ,(Imm 0))))
    (define read '(call $get (local.get $v)))
    (define calls (for/list ([_ (in-range 100)]) read))
    (define result (specialize-scalar-calls (cons getter calls)))
    (check-equal? (car result) getter)
    (check-equal? (length (filter (lambda (x) (eq? (car x) 'block)) result)) 6)
    (check-equal? (car (reverse (cadr result))) read)
    (define unchanged
      (list '(call $get (call $effect)) '(return_call $get (local.get $v))
            '(call $get) '(ref.func $get) getter))
    (check-eq? (specialize-scalar-calls unchanged) unchanged))
  (test-case "accessor recognition rejects nonliteral, out-of-range and effectful reads"
    (for ([i (list (Imm -1) (Imm 4) '(local.get $v))])
      (check-false
       (projection-index
        `(func $get (param $v (ref eq)) (result (ref eq))
               (return_call $vector-ref (local.get $v) ,i)))))
    (check-false
     (projection-index
      `(func $get (param $v (ref eq)) (result (ref eq))
             (call $probe) (return_call $vector-ref (local.get $v) ,(Imm 0)))))))

(module+ test
  (test-case "local predicates preserve canonical booleans and leave nonlocals alone"
    (define untouched
      '((call $number? (call $effect)) (return_call $symbol? (local.get $x))
        (call $number?) (ref.func $symbol?) (call $shadow (local.get $x))))
    (check-eq? (specialize-scalar-calls untouched) untouched)
    (for ([op '($number? $symbol?)] [type '($Number $Symbol)])
      (define input `((call ,op (local.get $x))))
      (define result (car (specialize-scalar-calls input)))
      (check-equal? (take result 4)
                    '(select (result (ref eq)) (global.get $true) (global.get $false)))
      (check-not-false (memq type (flatten result))))))

(module+ test
  (test-case "selector profitability is local to each function and independent of order"
    (define read '(call $cadr (local.get $x)))
    (define leaves `((func $leaf ,read) (func $other (loop $again (call $leaf)))))
    (check-eq? (specialize-scalar-calls leaves) leaves)
    (for ([body (list `(,read (call $worker)) `((call $worker) ,read)
                      `((loop $again ,read)) '((return_call $cadr (local.get $x))))])
      (check-true (profitable-selectors? `((func $worker ,@body))))))
  (test-case "share one helper, preserve the original argument and tail fallbacks"
    (define site '(return_call $caadr (call $effect)))
    (define calls (make-list 100 site))
    (define result (specialize-scalar-calls calls))
    (check-equal? (length result) 101)
    (check-equal? (cdr result) (make-list 100 '(return_call $fast.$caadr (call $effect))))
    (check-equal? (last (car result)) '(return_call $caadr (local.get $arg)))
    (check-equal? (hash-ref selector-paths '$caadr) '($d $a $a))
    (check-equal? (hash-count selector-paths) 28)
    (check-equal? (specialize-scalar-calls '((return_call $cadr) (ref.func $cadr)))
                  '((return_call $cadr) (ref.func $cadr)))))

(module+ test
  (test-case "only internal box reads use the checked cell helper"
    (define unchanged '((call $unbox (local.get $b)) (call $unboxed) (ref.func $unboxed)))
    (define sites '((call $unboxed (call $cell)) (return_call $unboxed (local.get $b))))
    (define result (specialize-scalar-calls (append sites unchanged) (hasheq 'unboxed #t)))
    (check-equal? (last (car result)) '(return_call $unboxed (local.get $arg)))
    (check-not-false (memq '$Boxed (flatten (car result))))
    (check-equal? (cdr result)
                  (append '((call $fast.$unboxed (call $cell))
                            (return_call $fast.$unboxed (local.get $b)))
                          unchanged))))

(module+ test
  (test-case "only remove adjacent canonical booleans with one read per function"
    (define branch
      '(block (result (ref eq))
              (block (local.set $b (select (result (ref eq)) (global.get $true)
                                           (global.get $false) (call $once))))
              (if (result (ref eq)) (ref.eq (local.get $b) (global.get $false))
                  (then (call $no)) (else (call $yes)))))
    (define shared `(func $shared ,branch (drop (local.get $b))))
    (define single `(func $single ,branch))
    (define expected
      '(func $single (if (result (ref eq)) (i32.eqz (call $once))
                         (then (call $no)) (else (call $yes)))))
    (check-equal? (specialize-scalar-calls (list shared single shared single))
                  (list shared expected shared expected))
    (define different
      `((func $other (block (result (ref eq)) ,(caddr branch)
                            (if (result (ref eq)) (ref.eq (local.get $b) (global.get $true))
                                (then (call $yes)) (else (call $no)))))))
    (check-eq? (specialize-scalar-calls different) different)))

(module+ test
  (test-case "fused lookup requires a tail cdr of the exact assq result"
    (define producer '(block (local.set $p (call $assq (call $key) (call $list)))))
    (define site `(block (result (ref eq)) ,producer (return_call $cdr (local.get $p))))
    (define fused '(return_call $fast.assq.value (call $key) (call $list)))
    (define unchanged
      `((block (result (ref eq)) ,producer (return_call $cdr (local.get $other)))
        (block (result (ref eq)) ,producer (call $cdr (local.get $p)))
        (block (result (ref eq)) ,producer (call $effect) (return_call $cdr (local.get $p)))
        (block (result (ref eq)) ,producer (return_call $car (local.get $p)))))
    (check-eq? (specialize-scalar-calls unchanged) unchanged)
    (check-equal? (specialize-scalar-calls (list site site) (hasheq 'assq #t))
                  (list assq-value-helper fused fused))))

(module+ test
  (test-case "construct fresh pairs only for plain local operands of direct non-tail cons"
    (define unchanged
      '((return_call $cons (local.get $x) (local.get $y))
        (call $cons (call $effect) (local.get $y))
        (call $cons (local.get $x) (call $effect))
        (call $cons (local.get $x)) (ref.func $cons)
        (call $other (local.get $x) (local.get $y))))
    (check-eq? (specialize-scalar-calls unchanged) unchanged)
    (define site '(call $cons (local.get $x) (local.get $y)))
    (define pair '(struct.new $Pair (i32.const 0) (local.get $x) (local.get $y)))
    (check-equal? (specialize-scalar-calls `((call $use ,site ,site)) (hasheq 'cons #t))
                  `((call $use ,pair ,pair)))))
