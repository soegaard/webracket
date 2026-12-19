#lang racket/base

;; Independent guards for loop accesses that cannot reuse a dominating
;; validation. Only atomic operands may be evaluated again on a slow path.
(require racket/list racket/match (only-in "immediates.rkt" fixnum-shift))
(provide guarded-vector-call? emit-guarded-vector-call
         make-index-plan note-index-assignment! note-index-call! index-plan-size index-site-limit)

;; These are profitability hints, never type or dominance proofs. Missing a
;; flow edge can change which workers get guards, never which checks run.
(define index-site-limit 12)
(struct plan ([sources #:mutable] [fields #:mutable] [kind #:mutable]
              [related? #:mutable] [count #:mutable]))

;; make-index-plan : -> plan?
;;   Track one worker without scanning its loops separately.
(define (make-index-plan) (plan null null #f #f 0))

;; note-index-assignment! : plan? datum? -> void?
;;   Remember a read used directly or through one addition or subtraction.
;;   Limit the table even in a function with many unrelated temporaries.
(define (note-index-assignment! p e)
  (unless (or (plan-related? p) (eq? (plan-kind p) 'fixed) (not (plan-count p)))
    (define sources (plan-sources p))
    ;; read? : datum? -> boolean?
    ;;   Recognize a direct read without following definition chains.
    (define (read? expr)
      (match expr
        [`(local.get ,x)
         (define binding (assq x sources))
         (and binding (eq? (cdr binding) 'read))]
        [_ #f]))
    (define x (cadr e))
    (define origin
      (match e
        [`(local.set ,_ (array.get $Array ,_ ,_)) 'read]
        [`(local.set ,_ (call $loop-vector-ref ,_ ,_)) 'read]
        [`(local.set ,_ (call ,(or '$loop-fx-add '$loop-fx-sub) ,a ,b))
         (and (or (read? a) (read? b)) 'offset)]
        [_ #f]))
    (define old (assq x sources))
    (when (or old origin)
      (define rest (if old (remq old sources) sources))
      (set-plan-sources! p
        (if origin (cons (cons x origin) (if (= (length rest) 32) (take rest 31) rest)) rest)))))

;; note-index-call! : plan? datum? boolean? -> void?
;;   Require one index representation throughout the worker. Include tail
;;   calls in this decision, but never expand them. A false count rejects
;;   the whole worker without charging any of its sites to the module.
(define (note-index-call! p e eligible?)
  (define kind
    (case (cadr e)
      [($loop-vector-ref/i32 $loop-vector-set!/i32) 'fixed]
      [($loop-vector-ref $loop-vector-set!)          'dynamic]
      [else #f]))
  (when (and kind (plan-count p))
    (cond
      [(or (and (plan-kind p) (not (eq? kind (plan-kind p))))
           (and eligible? (= (plan-count p) index-site-limit)))
       (set-plan-count! p #f)]
      [else
       (set-plan-kind! p kind)
       (when eligible?
         (set-plan-count! p (add1 (plan-count p)))
         (define v (caddr e))
         (cond
           [(eq? kind 'dynamic)
            (when (assq (cadr (cadddr e)) (plan-sources p))
              (set-plan-related?! p #t))]
           [(eq? (car v) 'local.get)
            ;; Two fields of the same local, possibly at different indices.
            ;; Each operation still checks the current value of the local.
            (define x (cadr v))
            (if (memq x (plan-fields p))
                (set-plan-related?! p #t)
                (set-plan-fields! p (cons x (plan-fields p))))]))])))

;; index-plan-size : plan? -> exact-nonnegative-integer?
;;   Charge the module only for an accepted worker.
(define (index-plan-size p)
  (or (and (plan-related? p) (plan-count p)) 0))

;; guarded-vector-call? : datum? -> boolean?
;;   Require explicit operands and the index representation of the callee.
;;   A capture load is allowed only as the first argument, evaluated once.
(define (guarded-vector-call? e)
  (match e
    [`(call ,op ,(or `(local.get ,(? symbol?))
                    `(array.get $Free (local.get ,_) (i32.const ,_))
                    `(struct.get ,_ ,_ (ref.cast (ref ,_) (local.get ,_))))
            ,i ,args ...)
     (and (case op
            [($loop-vector-ref $loop-vector-set!)
             (match i [`(local.get ,(? symbol?)) #t] [_ #f])]
            [($loop-vector-ref/i32 $loop-vector-set!/i32)
             (match i [`(i32.const ,(? exact-nonnegative-integer?)) #t] [_ #f])]
            [else #f])
          (case op
            [($loop-vector-ref $loop-vector-ref/i32) (null? args)]
            [else (match args
                    [(list (or `(local.get ,_) `(global.get ,_) `(ref.i31 (i32.const ,_)))) #t]
                    [_ #f])]))]
    [_ #f]))

;; emit-guarded-vector-call : datum? procedure? -> datum?
;;   Emit a checked read or write. On failure let the original helper
;;   decide the result, including error priority and bignum indices.
(define (emit-guarded-vector-call e slot)
  (match-define `(call ,op ,v ,i ,args ...) e)
  (define captured? (not (eq? (car v) 'local.get)))
  (define literal?  (eq? (car i) 'i32.const))
  (define write?    (pair? args))
  (define src     (if captured? `(local.get ,(slot '$ix.v '(ref eq))) v))
  (define checked `(br_on_cast_fail $ix.fail (ref eq) (ref $Vector) ,src))
  (define vec     (if write? `(local.get ,(slot '$ix.vec '(ref $Vector))) checked))
  (define base    `(local.get ,(slot '$ix.a '(ref $Array))))
  (define idx     (if literal? i `(local.get ,(slot '$ix.i 'i32))))
  ;; fail-if : datum? -> datum?
  ;;   Match the branch result of a failed cast and discard it on success.
  (define (fail-if test) `(drop (br_if $ix.fail ,src ,test)))
  `(block $ix.done (result (ref eq))
     ,@(if captured? `((local.set $ix.v ,v)) null)
     (drop
      (block $ix.fail (result (ref eq))
        ,@(if write?
              `((local.set $ix.vec ,checked)
                ,(fail-if `(struct.get $Vector $immutable ,vec))) null)
        (local.set $ix.a (struct.get $Vector $arr ,vec))
        ,@(if literal? null
              `(,(fail-if
                  `(i32.and (local.tee $ix.i (i31.get_s (br_on_cast_fail $ix.fail (ref eq) (ref i31) ,i)))
                            (i32.const 1)))
                (local.set $ix.i (i32.shr_s ,idx (i32.const ,fixnum-shift)))))
        ;; The unsigned comparison also rejects negative fixnums.
        ,(fail-if `(i32.ge_u ,idx (array.len ,base)))
        ,@(if write?
              `((array.set $Array ,base ,idx ,@args)
                (br $ix.done (global.get $void)))
              `((br $ix.done (array.get $Array ,base ,idx))))))
     (call ,op ,src ,i ,@args)))

(module+ test
  (require rackunit)
  (define capture '(array.get $Free (local.get $free) (i32.const 2)))
  ;; emit : datum? -> datum?
  ;;   Inspect one accepted site with its original slot names.
  (define (emit e)
    (check-true (guarded-vector-call? e))
    (emit-guarded-vector-call e (lambda (name type) name)))

  (test-case "guarded calls require complete atomic arguments"
    (for ([e '((call $loop-vector-ref (local.get $v))
               (return_call $loop-vector-ref (local.get $v) (local.get $i))
               (call $loop-vector-ref/i32 (local.get $v) (local.get $i))
               (call $loop-vector-ref (local.get $v) (i32.const 1))
               (call $loop-vector-ref (call $effect) (local.get $i))
               (call $loop-vector-set! (local.get $v) (local.get $i) (call $effect))
               (call $loop-vector-set! (local.get $v) (local.get $i))
               (call $other (local.get $v) (local.get $i)))])
      (check-false (guarded-vector-call? e))))

  (test-case "capture is fetched once even on a failed index guard"
    (define out (emit `(call $loop-vector-ref ,capture (local.get $i))))
    (check-equal? (count (lambda (x) (eq? x '$Free)) (flatten out)) 1)
    (check-equal? (count (lambda (x) (eq? x 'br_on_cast_fail)) (flatten out)) 2)
    (check-equal? (last out) '(call $loop-vector-ref (local.get $ix.v) (local.get $i))))

  (test-case "literal stores retain bounds and mutability checks"
    (define call '(call $loop-vector-set!/i32 (local.get $v) (i32.const 2) (global.get $false)))
    (define out (emit call))
    (for ([op '($immutable array.len i32.ge_u array.set)])
      (check-not-false (memq op (flatten out))))
    (check-false (memq 'i31.get_s (flatten out)))
    (check-equal? (last out) call)))
