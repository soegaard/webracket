#lang racket/base

(require racket/match "wasm-utils.rkt")
(provide specialize-scalar-calls)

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

;; specialize-scalar-calls : list? -> list?
;;   Index once and fold at most one layer per original call. Neither chase
;;   forwarding chains nor revisit new expressions. Share unchanged subtrees.
(define (specialize-scalar-calls fs)
  (define transfers
    (for/hasheq ([f (in-list fs)] #:do [(define t (scalar-transfer f))] #:when t)
      (values (cadr f) t)))
  ;; walk : datum? -> datum?
  ;;   Visit actuals before rewriting their enclosing call.
  (define (walk d)
    (cond
      [(not (pair? d)) d]
      [else
       (define form (walk-list d))
       (or (and (memq (car d) '(call return_call))
                (let ([t (hash-ref transfers (cadr d) #f)])
                  (and t (not (hash-has-key? transfers (transfer-target t)))
                       (forward-call t form))))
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
  (if (hash-empty? transfers) fs (walk-list fs)))

(module+ test
  (require rackunit)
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
