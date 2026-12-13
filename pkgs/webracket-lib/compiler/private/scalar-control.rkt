#lang racket/base

(require racket/match "wasm-utils.rkt")
(provide simplify-scalar-control)

;; simplify-scalar-control : list? boolean? -> list?
;;   Forward branch-only identity tests and optionally inline the eq? primitive.
(define (simplify-scalar-control f inline-eq?)
  (define reads (make-hasheq))
  (define writes (make-hasheq))
  (define undefined (Undefined))
  ;; Count across the entire function, including both sides of branch joins.
  ;; The initial undefined value is not a producer of the tested boolean.
  (let scan ([w f])
    (when (pair? w)
      (case (car w)
        [(local.get) (hash-update! reads (cadr w) add1 0)]
        [(local.set local.tee)
         (unless (and (eq? (car w) 'local.set) (equal? (caddr w) undefined))
           (hash-update! writes (cadr w) add1 0))])
      (for-each scan (cdr w))))
  ;; simple? : datum? -> boolean?
  ;;   Keep the forwarded comparison free of calls and nested control flow.
  (define (simple? x)
    (match x
      [(list (or 'local.get 'global.get) _) #t]
      [`(ref.i31 (i32.const ,_)) #t]
      [_ #f]))
  ;; branch : symbol? datum? datum? -> (or/c datum? #f)
  ;;   Preserve the test against false and both branch directions. The second
  ;;   shape is a short-circuit test followed by another expression.
  (define (branch v condition next)
    (match next
      [`(if (result (ref eq)) (ref.eq (local.get ,(== v)) (global.get $false)) ,yes ,no)
       `(if (result (ref eq)) (i32.eqz ,condition) ,(rewrite yes) ,(rewrite no))]
      [`(block (result (ref eq))
          (block (if (ref.eq (local.get ,(== v)) (global.get $false)) ,yes ,no)) ,more)
       `(block (result (ref eq))
          (block (if (i32.eqz ,condition) ,(rewrite yes) ,(rewrite no))) ,(rewrite more))]
      [_ #f]))
  ;; rewrite : datum? -> datum?
  ;;   Only subsume an immediately preceding store, never a conditional producer.
  (define (rewrite w)
    (match w
      [(list (and op (or 'call 'return_call)) '$eq? a b)
       #:when inline-eq?
       ;; The two constants are immutable. Both arguments still run once, in order.
       (define value
         `(select (result (ref eq)) (global.get $true) (global.get $false)
                  (ref.eq ,(rewrite a) ,(rewrite b))))
       (if (eq? op 'return_call) `(return ,value) value)]
      [`(block (result (ref eq))
          (block (local.set ,v (select (result (ref eq)) (global.get $true) (global.get $false)
                                      (ref.eq ,a ,b))))
          ,next)
       #:when (and (= (hash-ref reads v 0) 1) (= (hash-ref writes v 0) 1)
                   (simple? a) (simple? b))
       (or (branch v `(ref.eq ,a ,b) next) (map rewrite w))]
      [(? pair?) (map rewrite w)]
      [_ w]))
  (rewrite f))
