#lang racket/base

(require racket/list racket/match "wasm-utils.rkt" "flonum-loop-state.rkt")
(provide specialize-affine-calls)

;; A private worker owns the validated loop. Both the original guarded
;; entry and selected direct callers use it, with the original tagged result.
(struct worker (name functions))

;; raw-name : symbol? -> symbol?
;;   Use a separate suffix for generated workers and their callers' locals.
(define (raw-name x)
  (string->symbol (format "~a.f64" x)))

;; referenced-locals : datum? -> hash?
;;   Keep declarations for the reads and writes in each half of a split.
(define (referenced-locals code)
  (define used (make-hasheq))
  ;; visit : datum? -> void?
  ;;   Record stores as well as reads, including loop initializers.
  (define (visit w)
    (when (pair? w)
      (when (memq (car w) '(local.get local.set local.tee))
        (hash-set! used (cadr w) #t))
      (for-each visit w)))
  (visit code)
  used)

;; split-worker : datum? hash? -> (or/c worker? #f)
;;   Accept an entire two-argument body, with no probes, captured state or
;;   effects preceding the loop. Changed guard trees invalidate the proof.
(define (split-worker f loops)
  (match f
    [`(func ,name (param ,a (ref eq)) (param ,b (ref eq)) (result (ref eq))
            ,before ...
            (block (result (ref eq)) ,initial ... ,guarded))
     (define entry (hash-ref loops guarded #f))
     (and entry
          (equal? initial (scalar-entry-initial entry))
          (let ([sources (scalar-entry-sources entry)]) (and (memq a sources) (memq b sources)))
          (for/and ([w (in-list before)])
            (match w
              [`(local ,_ ,_) #t]
              ['(nop) #t]
              [`(local.set ,x ,(== (Undefined))) (not (memq x (list a b)))]
              [_ #f]))
          (let/ec decline
            (match-define `(if ,result ,test ,_ ,fallback) guarded)
            (define raw (raw-name name))
            (define private (scalar-entry-private entry))
            (define needed (referenced-locals (scalar-entry-body entry)))
            (define prelude (filter (lambda (w) (eq? (car w) 'local.set)) before))
            (define kept (referenced-locals (list prelude initial test fallback)))
            (define declarations (filter (lambda (w) (eq? (car w) 'local)) before))
            (define moved
              (for/list ([w (in-list declarations)] #:when (hash-has-key? needed (cadr w)))
                (unless (or (memq (caddr w) '(i32 f64)) (hash-has-key? private (cadr w)))
                  (decline #f))
                w))
            (define retained
              (filter (lambda (w) (hash-has-key? kept (cadr w))) declarations))
            (define wrapper
              `(func ,name (param ,a (ref eq)) (param ,b (ref eq)) (result (ref eq))
                     ,@retained ,@prelude
                     (block (result (ref eq)) ,@initial
                            (if ,result ,test
                                (then (return_call ,raw ,(flonum-payload `(local.get ,a))
                                                       ,(flonum-payload `(local.get ,b))))
                                ,fallback))))
            (define body
              `(func ,raw (param ,a f64) (param ,b f64) (result (ref eq))
                     ,@moved ,@(scalar-entry-body entry)))
            (worker raw (list body wrapper))))]
    [_ #f]))

;; delay-box : datum? -> datum?
;;   Evaluate the arithmetic at its original definition. Only a successful
;;   numeric RHS can produce a delayed value, so void is a disjoint marker.
(define (delay-box store)
  (match-define
    `(local.set ,x (if ,result ,guard (then (struct.new $Flonum (i32.const 0) ,value)) ,fallback))
    store)
  `(local.set ,x (if ,result ,guard
                    (then (local.set ,(raw-name x) ,value) (global.get $void))
                    ,fallback)))

;; delayed? : symbol? -> datum?
;;   Check the private marker, never the floating payload (which may be NaN).
(define (delayed? x)
  `(ref.eq (local.get ,x) (global.get $void)))

;; restore : symbol? -> datum?
;;   Cache a materialized value across repeated executions of a mixed call.
(define (restore x)
  `(if ,(delayed? x)
       (then (local.set ,x (struct.new $Flonum (i32.const 0) (local.get ,(raw-name x)))))))

;; rewrite-caller : datum? hash? hash? hash? -> datum?
;;   Track dominating stores through straight-line blocks. Branch arms, loop
;;   bodies and labeled blocks inherit definitions but cannot export them.
(define (rewrite-caller f producers workers selected)
  (define reads (make-hasheq))
  (define writes (make-hasheq))
  (define locals (make-hasheq))
  (define sites '())
  ;; walk : datum? hash? -> hash?
  ;;   Count every use, including those in skipped branches and back edges.
  (define (walk w env)
    (match w
      [`(local.get ,x) (hash-update! reads x add1 0) env]
      [`(,(or 'param 'local) ,x ,_) (hash-set! locals x #t) env]
      [`(local.set ,x ,(== (Undefined)))
       ;; A later prefill could invalidate the value on another iteration.
       (when (hash-has-key? writes x) (hash-update! writes x add1))
       env]
      [`(,op ,x ,rhs) #:when (memq op '(local.set local.tee))
       (walk rhs env)
       (hash-update! writes x add1 0)
       (if (and (eq? op 'local.set) (hash-has-key? producers rhs))
           (hash-set env x w)
           env)]
      [`(call ,target (local.get ,a) (local.get ,b))
       (hash-update! reads a add1 0)
       (hash-update! reads b add1 0)
       (when (and (hash-has-key? workers target) (not (eq? a b))
                  (hash-has-key? env a) (hash-has-key? env b))
         (set! sites (cons (list w (hash-ref env a) (hash-ref env b)) sites)))
       env]
      [(list* 'block (? pair?) _)
       (for/fold ([active env]) ([form (in-list (cdr w))]) (walk form active))]
      [(list* (or 'loop 'then 'else 'block) forms)
       (for/fold ([active env]) ([form (in-list forms)]) (walk form active))
       env]
      [(? pair?) (for ([form (in-list w)]) (walk form env)) env]
      [_ env]))
  (walk f (hasheq))
  (define changes (make-hasheq))
  (define extra '())
  ;; private? : symbol? -> boolean?
  ;;   Exclude all other reads, escapes, mutations and local name collisions.
  (define (private? x)
    (and (= 1 (hash-ref reads x 0) (hash-ref writes x 0))
         (not (hash-has-key? locals (raw-name x)))))
  ;; Bound extra code and locals to two sites per function.
  (for ([site (in-list sites)] #:break (>= (length extra) 4))
    (match-define (list call left right) site)
    (match-define `(call ,target (local.get ,a) (local.get ,b)) call)
    (when (and (private? a) (private? b))
      (define raw (worker-name (hash-ref workers target)))
      (hash-set! selected target #t)
      (set! extra `((local ,(raw-name a) f64) (local ,(raw-name b) f64) ,@extra))
      (hash-set! changes left (delay-box left))
      (hash-set! changes right (delay-box right))
      (hash-set! changes call
                 `(if (result (ref eq)) (i32.and ,(delayed? a) ,(delayed? b))
                      (then (call ,raw (local.get ,(raw-name a)) (local.get ,(raw-name b))))
                      (else ,(restore a) ,(restore b) ,call)))))
  ;; replace : datum? -> datum?
  ;;   Insert the planned updates together, retaining the original fallbacks.
  (define (replace w)
    (cond
      [(hash-ref changes w #f) => values]
      [(pair? w) (map replace w)]
      [else w]))
  (cond
    [(null? extra) f]
    [else
     (match-define `(func ,name ,header ... (result (ref eq)) ,body ...) f)
     `(func ,name ,@header (result (ref eq)) ,@extra ,@(map replace body))]))

;; specialize-affine-calls : list? hash? hash? -> list?
;;   Resolve exact calls after direct specialization. Split each selected
;;   worker once, independently of the number of callers or literal values.
(define (specialize-affine-calls functions producers loops)
  (cond
    [(or (hash-empty? loops) (hash-empty? producers)) functions]
    [else
     (define names (for/hasheq ([f (in-list functions)]) (values (cadr f) #t)))
     (define workers
       (for/hasheq ([f (in-list functions)] #:do [(define w (split-worker f loops))]
                    #:when (and w (not (hash-has-key? names (worker-name w)))))
         (values (cadr f) w)))
     (define selected (make-hasheq))
     (cond
       [(hash-empty? workers) functions]
       [else
        (define rewritten
          (for/list ([f (in-list functions)])
            (if (hash-has-key? workers (cadr f)) f (rewrite-caller f producers workers selected))))
        (append-map (lambda (f)
                      (if (hash-has-key? selected (cadr f))
                          (worker-functions (hash-ref workers (cadr f)))
                          (list f)))
                    rewritten)])]))

(module+ test
  (require rackunit)
  (test-case "both private stores must dominate the exact call"
    (define rhs '(if (result (ref eq)) (i32.const 1)
                     (then (struct.new $Flonum (i32.const 0) (f64.const 2.0)))
                     (else (call $fallback))))
    (define a `(local.set $a ,rhs))
    (define b `(local.set $b ,rhs))
    (define call '(call $target (local.get $a) (local.get $b)))
    ;; selected? : list? -> boolean?
    ;;   Use the same registered producer in different control contexts.
    (define (selected? forms)
      (define seen (make-hasheq))
      (rewrite-caller `(func $test (result (ref eq)) (block (result (ref eq)) ,@forms))
                      (hasheq rhs #t) (hasheq '$target (worker '$raw '())) seen)
      (hash-has-key? seen '$target))
    (check-true (selected? `(,a (loop $again ,b ,call))))
    (for ([forms (in-list
                  (list `(,a (if (local.get $flag) (then ,b)) ,call)
                        `(,a (block $exit ,b) ,call)
                        `(,a (loop $again ,b) ,call)
                        `(,a ,call ,b)
                        `(,a ,b (call $capture (local.get $a)) ,call)
                        `(,a ,b (local.tee $a (global.get $void)) ,call)
                        `(,a ,b ,call (local.set $a ,(Undefined)))
                        `(,a ,b ,call ,call)))])
      (check-false (selected? forms)))))
