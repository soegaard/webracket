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
  (define predicates?
    (or (not used) (hash-has-key? used 'number?) (hash-has-key? used 'symbol?)))
  (define remaining 6)
  ;; walk : datum? -> datum?
  ;;   Visit actuals before rewriting their enclosing call.
  (define (walk d)
    (cond
      [(not (pair? d)) d]
      [else
       (define form (walk-list d))
       (or (and (eq? (car d) 'call) (memq (cadr d) '($number? $symbol?))
                (local-predicate (cadr d) form))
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
  (if (and (not predicates?) (hash-empty? transfers) (hash-empty? projections))
      fs
      (walk-list fs)))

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
