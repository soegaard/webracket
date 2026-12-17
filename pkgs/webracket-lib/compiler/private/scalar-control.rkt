#lang racket/base

(require racket/list racket/match "wasm-utils.rkt")
(provide simplify-scalar-control)

;; loop-parameters : list? exact-nonnegative-integer? -> (or/c #f list?)
;;   Only reuse a frame when Wasm requires assignment before every local read.
;;   Defaultable locals could otherwise retain a value across iterations.
(define (loop-parameters f prefix)
  (define header (cddr f))
  (define params (filter (lambda (x) (eq? (car x) 'param)) header))
  (and (<= 1 (length params) 8) (<= prefix (length params))
       (equal? (filter (lambda (x) (eq? (car x) 'result)) header) '((result (ref eq))))
       (for/and ([x (in-list header)] #:when (memq (car x) '(param local)))
         (match x
           [(list _ (? symbol?) (list 'ref (? symbol?))) #t]
           [_ #f]))
       (map cadr params)))

;; simplify-scalar-control : list? (or/c #f exact-nonnegative-integer?) -> list?
;;   Forward identity tests. A registered binary callback worker also supplies
;;   its environment width for inlining eq? and looping over direct self calls.
(define (simplify-scalar-control f prefix)
  (define name (cadr f))
  (define params (and prefix (loop-parameters f prefix)))
  (define again? #f)
  (define reads (make-hasheq))
  (define writes (make-hasheq))
  (define undefined (Undefined))
  ;; Count across the entire function, including both sides of branch joins.
  ;; The initial undefined value is not a producer of the tested boolean.
  (let scan ([w f])
    (when (pair? w)
      (case (car w)
        [(loop block if try try_table)
         (when (and params (pair? (cdr w)) (eq? (cadr w) '$scalar-again))
           (set! params #f))]
        [(br br_if br_on_null br_on_non_null br_on_cast br_on_cast_fail)
         (when (number? (cadr w)) (set! params #f))]
        [(br_table) (set! params #f)]
        [(local.get) (hash-update! reads (cadr w) add1 0)]
        [(local.set local.tee)
         ;; A stack-form store has no folded operand and still counts as a write.
         (unless (and (eq? (car w) 'local.set)
                      (pair? (cddr w))
                      (equal? (caddr w) undefined))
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
  ;; reusable? : list? -> boolean?
  ;;   Preserve the environment and reject parameter moves such as swaps.
  ;;   Sources outside the parameter list survive every sequential assignment.
  (define (reusable? args)
    (and params (= (length args) (length params))
         (for/and ([p (in-list params)] [a (in-list args)] [i (in-naturals)])
           (match a
             [`(local.get ,(? symbol? v))
              (or (eq? v p) (and (>= i prefix) (not (memq v params))))]
             [_ #f]))))
  ;; rewrite : datum? -> datum?
  ;;   Only subsume an immediately preceding store, never a conditional producer.
  (define (rewrite w)
    (match w
      [(list (and op (or 'call 'return_call)) '$eq? a b)
       #:when prefix
       ;; The two constants are immutable. Both arguments still run once, in order.
       (define value
         `(select (result (ref eq)) (global.get $true) (global.get $false)
                  (ref.eq ,(rewrite a) ,(rewrite b))))
       (if (eq? op 'return_call) `(return ,value) value)]
      [(list* 'return_call (== name) args)
       #:when (reusable? args)
       (set! again? #t)
       `(block (result (ref eq))
          ,@(for/list ([p (in-list params)] [a (in-list args)] #:unless (eq? p (cadr a)))
              `(local.set ,p ,a))
          (br $scalar-again))]
      [`(block (result (ref eq))
          (block (local.set ,v (select (result (ref eq)) (global.get $true) (global.get $false)
                                      (ref.eq ,a ,b))))
          ,next)
       #:when (and (= (hash-ref reads v 0) 1) (= (hash-ref writes v 0) 1)
                   (simple? a) (simple? b))
       (or (branch v `(ref.eq ,a ,b) next) (map rewrite w))]
      [(? pair?) (map rewrite w)]
      [_ w]))
  (define changed (rewrite f))
  (cond
    [again?
     ;; Repeat the entire prologue, including local initializers.
     (define-values (header body)
       (splitf-at (cddr changed) (lambda (x) (memq (car x) '(type export param result local)))))
     `(func ,name ,@header (loop $scalar-again (result (ref eq)) ,@body))]
    [else changed]))

(module+ test
  (require rackunit)

  (define condition '(ref.eq (local.get $x) (global.get $true)))
  (define arms '((then (global.get $false)) (else (global.get $true))))
  (define test-block
    `(block (result (ref eq))
       (block (local.set $flag
                (select (result (ref eq)) (global.get $true) (global.get $false) ,condition)))
       (if (result (ref eq)) (ref.eq (local.get $flag) (global.get $false)) ,@arms)))

  ;; function : list? list? -> list?
  ;;   Place a candidate for forwarding after the given local writes.
  (define (function writes body)
    `(func $test (param $x (ref eq)) (result (ref eq))
       (local $flag (ref eq))
       ,@writes
       ,body))

  (test-case "a folded undefined initializer still allows forwarding"
    (define init `((local.set $flag ,(Undefined))))
    (check-equal? (simplify-scalar-control (function init test-block) #f)
                  (function init `(if (result (ref eq)) (i32.eqz ,condition) ,@arms))))

  (test-case "stack writes count as producers and prevent forwarding"
    (for ([writes '(((global.get $true) (local.set $flag))
                    ((global.get $true) (local.tee $flag) (drop))
                    ((local.set $flag (global.get $true))))])
      (define f (function writes test-block))
      (check-equal? (simplify-scalar-control f #f) f))))
