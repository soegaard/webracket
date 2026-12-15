#lang racket/base

(require racket/list racket/match "wasm-utils.rkt")
(provide (struct-out product-site) carry-loop)

;; Preserve the arithmetic operands and original checked calls at a guarded
;; product update. The site table is keyed by the exact emitted block.
(struct product-site (acc dest x y p mul rhs op left?))

;; flonum-seed : datum? -> (or/c #f symbol?)
;;   Recognize a freshly allocated seed whose identity cannot be observed yet.
(define (flonum-seed w)
  (match w
    [`(local.set ,id (struct.new $Flonum (i32.const 0) (f64.const ,_))) id]
    [_ #f]))

;; carry-loop : datum? hash? hash? hash? hash? -> (or/c #f list?)
;;   Keep private sums in f64 locals through a single backedge. Prove the
;;   entire sequence of updates and parallel copies before changing any slot.
(define (carry-loop w sites reads writes declared)
  (let/ec miss
    ;; need : any/c -> void?
    ;;   Keep the existing guarded product code on an inconclusive proof.
    (define (need b) (unless b (miss #f)))
    (match-define (list init loop)
      (match w
        [`(block ,init ... ,(and l (list* 'loop (? symbol?) _))) (list init l)]
        [_ (miss #f)]))
    (define label (cadr loop))
    (define budget 450)
    (define branches 0)
    (define cleared (make-hasheq))
    ;; check : datum? -> void?
    ;;   Reject alternate backedges and nested loops. Treat the previously
    ;;   validated product blocks as atomic. They only branch internally.
    (define (check x)
      (when (pair? x)
        (set! budget (sub1 budget))
        (need (positive? budget))
        (case (car x)
          [(local.set)
           (match x
             [`(local.set ,id ,(== (Undefined))) (hash-set! cleared id #t)]
             [_ (void)])]
          [(loop br_table br_if br_on_cast br_on_cast_fail br_on_null br_on_non_null) (miss #f)]
          [(br) (when (eq? (cadr x) label) (set! branches (add1 branches)))])
        (unless (hash-has-key? sites x) (for-each check (cdr x)))))
    (for-each check (cddr loop))
    (need (= branches 1))
    ;; Follow only anonymous ANF blocks ending in a test. Keep all earlier
    ;; instructions in place, including callbacks and potentially failing reads.
    (define conditional
      (let step ([t (last loop)])
        (match t
          [(list* 'block (? pair?) _) (step (last t))]
          [_ t])))
    (match-define (list then-arm exit)
      (match conditional
        [`(if ,_ ... (then ,body) ,(and exit (list* 'else _))) (list body exit)]
        [_ (miss #f)]))
    (define plans null)
    (define edge
      (let step ([x then-arm])
        (match x
          [`(block ,_ ... (br ,(== label))) x]
          [`(block ,pre ... ,tail)
           (for ([inst (in-list pre)])
             (cond
               [(hash-ref sites inst #f)
                => (lambda (plan) (set! plans (cons (cons inst plan) plans)))]
               [(pair? plans) (need (equal? inst '(result (ref eq))))]))
           (step tail)]
          [_ (miss #f)])))
    (need (pair? plans))
    (define copies (make-hasheq))
    (for ([inst (in-list (cdr edge))])
      (match inst
        [`(local.set ,to (local.get ,_))
         (need (not (hash-has-key? copies to)))
         (hash-set! copies to inst)]
        [`(result (ref eq)) (void)]
        [`(br ,(== label)) (void)]
        [_ (miss #f)]))
    (define replace (make-hasheq))
    (define remove-copy (make-hasheq))
    (define vars null)
    (define finish null)
    ;; copy : symbol? -> datum?
    ;;   Find the unique assignment to a backedge slot.
    (define (copy x) (hash-ref copies x (lambda () (miss #f))))
    ;; private? : symbol? natural? -> boolean?
    ;;   Count original reads and non-placeholder writes across the function.
    (define (private? x n)
      (and (= (hash-ref reads x 0) n) (= (hash-ref writes x 0) n)))
    (for ([plan (in-list plans)])
      (match-define (cons block (product-site acc dest x y p mul rhs op left?)) plan)
      ;; The only reads are the update and the exit. In particular no other
      ;; update, closure, test or published copy can observe this variable.
      (need (and (private? acc 2) (private? dest 1)))
      (define back (copy acc))
      (match-define `(local.set ,_ (local.get ,temp)) back)
      (define stage (copy temp))
      (need (and (private? temp 1) (equal? (caddr stage) `(local.get ,dest))
                 (memq back (cdr (memq stage (cdr edge))))))
      (define seed (for/first ([i (in-list init)] #:when (eq? acc (flonum-seed i))) i))
      (need (and seed (not (hash-has-key? cleared acc))))
      (need (andmap flonum-seed (cdr (memq seed init))))
      ;; uses? : datum? -> boolean?
      ;;   Confirm that the remaining read belongs to the exit.
      (define (uses? t)
        (and (pair? t) (or (equal? t `(local.get ,acc)) (ormap uses? (cdr t)))))
      (need (uses? exit))
      (define raw (string->symbol (format "$carry.~a" acc)))
      (need (not (hash-has-key? declared raw)))
      (set! vars (cons `(local ,raw f64) vars))
      ;; The private boxed local is #f exactly while the f64 is current.
      ;; Successful numeric updates always produce numbers. Reinitialize
      ;; both slots on each loop entry, including zero-trip inner loops.
      (define raw? `(ref.eq (local.get ,acc) (global.get $false)))
      (define materialize
        `(if ,raw? (then (local.set ,acc (struct.new $Flonum (i32.const 0) (local.get ,raw))))))
      (set! finish (cons materialize finish))
      (hash-set! replace seed
                 `(block (local.set ,raw ,(cadddr (caddr seed))) (local.set ,acc (global.get $false))))
      (hash-set! remove-copy back #t)
      (hash-set! remove-copy stage #t)
      (define product `(f64.mul ,(flonum-payload x) ,(flonum-payload y)))
      (define value (if left? `(,op ,product (local.get ,raw)) `(,op (local.get ,raw) ,product)))
      (hash-set! replace block
                 `(block $carry.done
                    (block $carry.slow
                      ,@(for/list ([v (if (equal? x y) (list x) (list x y))])
                          `(br_if $carry.slow (i32.eqz (ref.test (ref $Flonum) ,v))))
                      ;; A previous miss may have produced a boxed flonum.
                      ;; Only take its payload when both factors have passed
                      ;; and this update will produce a fresh flonum. Until
                      ;; then, retain the exact boxed value for exit or reuse.
                      (if (i32.eqz ,raw?)
                          (then
                           (br_if $carry.slow (i32.eqz (ref.test (ref $Flonum) (local.get ,acc))))
                           (local.set ,raw ,(flonum-payload `(local.get ,acc)))
                           (local.set ,acc (global.get $false))))
                      (local.set ,raw ,value)
                      (br $carry.done))
                    ,materialize
                    (local.set ,p ,mul)
                    (local.set ,acc ,rhs))))
    (hash-set! replace edge (filter (lambda (i) (not (hash-has-key? remove-copy i))) edge))
    (hash-set! replace exit `(else ,@finish ,@(cdr exit)))
    ;; rewrite : datum? -> datum?
    ;;   Replace the validated nodes once, retaining the original evaluation order.
    (define (rewrite x)
      (cond
        [(not (pair? x)) x]
        [(hash-ref replace x #f) => values]
        [else (map rewrite x)]))
    (list (rewrite w) vars)))
