#lang racket/base

(require racket/list racket/match "wasm-utils.rkt")
(provide specialize-flonum-results)

;; The vector pass proves that its guarded region is pure, that every exit
;; returns a fresh flonum and that failure branches to $sra.slow. Share this
;; region between the ordinary entry and direct comparison sites.
(struct plan (name params region) #:transparent)

;; raw-worker : plan? -> list?
;;   Use a separate success bit so every f64, including NaN, is representable.
(define (raw-worker p)
  ;; unbox : datum? -> datum?
  ;;   Change only proven return sites, retaining the original guard sequence.
  (define (unbox w)
    (match w
      [`(return (struct.new $Flonum (i32.const 0) ,v)) `(return ,v (i32.const 1))]
      [(cons 'return _) (error 'raw-worker "unexpected vector result ~s" w)]
      [(? pair?) (map unbox w)]
      [_ w]))
  `(func ,(plan-name p) ,@(plan-params p) (result f64 i32)
         ,@(map unbox (plan-region p))
         (f64.const 0) (i32.const 0)))

(define comparisons
  (hasheq '$>=/2 'f64.ge '$>/2 'f64.gt '$<=/2 'f64.le '$</2 'f64.lt '$=/2 'f64.eq))

;; stable-argument? : datum? -> boolean?
;;   A guard miss can reread locals and fixed captures without repeating effects.
(define (stable-argument? x)
  (match x
    [(or `(local.get ,_) `(array.get $Free (local.get ,_) (i32.const ,_))) #t]
    [_ #f]))

;; replace-final : datum? procedure? -> (or/c #f datum?)
;;   Leave ANF operand evaluation in place and rewrite just the final call.
(define (replace-final rhs rewrite)
  (let walk ([w rhs] [fuel 8])
    (and (positive? fuel)
         (match w
           [`(call ,_ ,args ...) (and (andmap stable-argument? args) (rewrite w))]
           [(or `(block (result (ref eq)) ,_ ... ,last-form)
                `(block $anf-rhs-region (result (ref eq)) ,_ ... ,last-form))
            (define changed (walk last-form (sub1 fuel)))
            (and changed (append (drop-right w 1) (list changed)))]
           [_ #f]))))

;; specialize-flonum-results : list? hash? procedure? -> list?
;;   Index the bounded vector regions, then share one worker per used producer.
(define (specialize-flonum-results fs regions fresh)
  (define plans
    (for/hasheq ([f (in-list fs)] #:when (and (pair? f) (eq? (car f) 'func)
                                             (hash-has-key? regions (cadr f))))
      (define name (cadr f))
      (values name (plan (string->symbol (format "~a.try-f64" name))
                         (takef (cddr f) (lambda (x) (eq? (car x) 'param)))
                         (hash-ref regions name)))))
  (define used (make-hasheq))

  ;; caller : list? -> list?
  ;;   Only a comparison immediately followed by a simple early return may
  ;;   discard the box. Materialize once on the other path if it has uses.
  (define (caller f)
    (define reads (make-hasheq))
    (define candidate? #f)
    (let scan ([w f])
      (when (pair? w)
        (case (car w)
          [(local.get) (hash-update! reads (cadr w) add1 0)]
          [(call) (when (hash-has-key? plans (cadr w)) (set! candidate? #t))])
        (for-each scan (cdr w))))
    (define raw #f)
    (define ok #f)
    ;; rewrite : datum? -> (or/c #f datum?)
    ;;   Compare in the original direction. Never invert an ordered NaN test.
    (define (rewrite w)
      (match w
        [`(block (result (ref eq)) (block (local.set ,dst ,rhs))
                 (block (result (ref eq))
                        (block (local.set ,flag (call ,cmp (local.get ,dst) (local.get ,peer))))
                        (if (result (ref eq)) (ref.eq (local.get ,flag) (global.get $false))
                            (then ,rest ...) (else (return (local.get ,out))))))
         #:when (and (hash-has-key? comparisons cmp) (not (eq? dst peer))
                     (not (memq out (list dst flag))))
         (define ref `(local.get ,peer))
         (define result
           (replace-final
            rhs
            (lambda (call)
              (define p (hash-ref plans (cadr call) #f))
              (and p
                   (begin
                     (hash-set! used (cadr call) #t)
                     (unless raw (set! raw (fresh)) (set! ok (fresh)))
                     `(block (result (ref eq))
                        (local.set ,ok (ref.test (ref $Flonum) ,ref))
                        (if (local.get ,ok)
                            (then (call ,(plan-name p) ,@(cddr call))
                                  (local.set ,ok) (local.set ,raw)))
                        (if (result (ref eq)) (local.get ,ok)
                            (then
                             (if (,(hash-ref comparisons cmp) (local.get ,raw) ,(flonum-payload ref))
                                 (then (return (local.get ,out))))
                             ,(if (= (hash-ref reads dst) 1)
                                  '(global.get $false)
                                  `(struct.new $Flonum (i32.const 0) (local.get ,raw))))
                            (else ,call))))))))
         (and result
              `(block (result (ref eq))
                 (local.set ,dst ,result)
                 (local.set ,flag
                   (if (result (ref eq)) (local.get ,ok)
                       (then (global.get $false))
                       (else (call ,cmp (local.get ,dst) ,ref))))
                 (if (result (ref eq)) (ref.eq (local.get ,flag) (global.get $false))
                     (then ,@(map walk rest)) (else (return (local.get ,out))))))]
        [_ #f]))
    ;; walk : datum? -> datum?
    ;;   Visit disjoint consumer sites in source order.
    (define (walk w)
      (if (pair? w) (or (rewrite w) (map walk w)) w))
    (define changed (and candidate? (walk f)))
    (cond
      [raw
       (define-values (head body)
         (splitf-at (cddr changed) (lambda (x) (memq (car x) '(type param result local)))))
       `(func ,(cadr f) ,@head (local ,raw f64) (local ,ok i32) ,@body)]
      [else f]))
  (define rewritten
    (for/list ([f (in-list fs)])
      (if (and (eq? (car f) 'func) (not (hash-has-key? plans (cadr f)))) (caller f) f)))
  (append-map
   (lambda (f)
     (cond
       [(and (eq? (car f) 'func) (hash-has-key? used (cadr f)))
        (define p (hash-ref plans (cadr f)))
        (define-values (head body)
          (splitf-at (cddr f) (lambda (x) (memq (car x) '(param result local)))))
        (define raw (fresh))
        (define ok (fresh))
        (list `(func ,(cadr f) ,@(drop-right head (sub1 (length (plan-region p))))
                     (local ,raw f64) (local ,ok i32)
                     (call ,(plan-name p) ,@(for/list ([q (plan-params p)]) `(local.get ,(cadr q))))
                     (local.set ,ok) (local.set ,raw)
                     (if (local.get ,ok)
                         (then (return (struct.new $Flonum (i32.const 0) (local.get ,raw)))))
                     ,@(cdr body))
              (raw-worker p))]
       [else (list f)]))
   rewritten))
