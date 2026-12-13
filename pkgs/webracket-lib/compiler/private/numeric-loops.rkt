#lang racket/base

;; Specialize direct runtime calls in the folded Wasm of local loops.
;; Nested loops are visited as part of their outermost loop only.
(require racket/match "wasm-utils.rkt")
(provide optimize-numeric-loop numeric-loop-helpers)

(define helpers
  '(($+/2        $loop-fl-add     f64.add)
     ($-/2        $loop-fl-sub     f64.sub)
     ($*/2        $loop-fl-mul     f64.mul)
     ($vector-ref $loop-vector-ref #f)
     ($vector-set! $loop-vector-set! #f)))

;; numeric-loop-helpers : hash? -> (listof datum?)
;;   Emit each requested helper once, in stable order. Failed guards retain
;;   the runtime primitive's full numerical and contract behavior.
(define (numeric-loop-helpers used)
  (for/list ([spec (in-list helpers)] #:when (hash-ref used (car spec) #f))
    (match-define (list target name op) spec)
    (define write? (eq? target '$vector-set!))
    (define args (cond [op '($x $y)] [write? '($v $i $val)] [else '($v $i)]))
    `(func ,name ,@(for/list ([arg (in-list args)]) `(param ,arg (ref eq)))
           (result (ref eq))
           ,@(if op (list (flonum-binary-fast-path op)) (vector-access-fast-path write?))
           (return_call ,target ,@(for/list ([arg (in-list args)]) `(local.get ,arg))))))

;; optimize-numeric-loop : datum? hash? -> datum?
;;   Keep fixnum-first arithmetic in loops without flonum evidence. This
;;   profitability heuristic never substitutes for the runtime type guards.
(define (optimize-numeric-loop body used)
  (define floats? #f)
  (define vectors? #f)
  (define (scan w)
    (when (pair? w)
      (match w
        [(list* 'struct.new '$Flonum _) (set! floats? #t)]
        [(list* (or 'call 'return_call) (or '$vector-ref '$vector-set!) _) (set! vectors? #t)]
        [_ (void)])
      (for-each scan w)))
  (define (rewrite w)
    (match w
      [(list* (and kind (or 'call 'return_call)) target args)
       (define spec (assq target helpers))
       (define callee
         (cond
           [(and spec (or floats? (not (caddr spec))))
            (hash-set! used target #t)
            (cadr spec)]
           [else target]))
       (list* kind callee (map rewrite args))]
      [(? pair?) (map rewrite w)]
      [_ w]))
  (scan body)
  (if (or floats? vectors?) (rewrite body) body))
