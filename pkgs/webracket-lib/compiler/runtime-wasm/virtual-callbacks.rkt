#lang racket/base

(require racket/list racket/match "closure-factories.rkt")

(provide specialize-virtual-callbacks)

;; A real operand retains its Wasm expression and optional factory shape.
;; A virtual callback is a closure-shape with operands in its fields. It has
;; no Wasm reference, so any request for its identity aborts the whole family.
(struct operand (shape expr) #:transparent)

(define slots (for/list ([i (in-range 8)]) (string->symbol (format "$slot~a" i))))

;; target-of : (or/c operand? closure-shape?) -> (or/c #f symbol?)
;;   Look through a real or virtual receiver to find its exact scalar entry.
(define (target-of v)
  (define shape (if (operand? v) (operand-shape v) v))
  (and shape (closure-shape-code shape)))

;; read-operand : datum? hash? hash? procedure? -> (or/c operand? closure-shape?)
;;   Accept only pure argument expressions. A proven field access cannot trap.
;;   In particular, never move an arbitrary call or local assignment.
(define (read-operand d env functions reject)
  ;; read-one : datum? natural? -> (or/c operand? closure-shape?)
  ;;   Expand fresh captures up to the same depth as a specialization key.
  (define (read-one e depth)
    (when (> depth 4) (reject))
    (match e
      [`(local.get ,(? symbol? x)) (hash-ref env x (operand #f e))]
      [`(ref.i31 (i32.const ,_)) (operand #f e)]
      [`(ref.cast (ref $Closure) ,v)
       (define r (read-one v (add1 depth)))
       (unless (target-of r) (reject))
       r]
      [`(struct.get ,layout ,field (ref.cast (ref ,layout) (local.get ,x)))
       (define v (hash-ref env x #f))
       (define shape (if (operand? v) (operand-shape v) v))
       (define index (index-of '($free0 $free1 $free2) field eq?))
       (unless (and shape (eq? layout (closure-shape-layout shape))
                    index (< index (length (closure-shape-fields shape))))
         (reject))
       (define captured (list-ref (closure-shape-fields shape) index))
       (if (operand? v)
           (operand captured `(struct.get ,layout ,field (ref.cast (ref ,layout) ,(operand-expr v))))
           captured)]
      [_
       (define shape (inline-constructor e functions))
       (unless shape (reject))
       (struct-copy closure-shape shape
         [fields (for/list ([cap (in-list (closure-shape-fields shape))])
                   (read-one cap (add1 depth)))])]))
  (read-one d 0))

;; flatten-call : list? procedure? -> (values list? list?)
;;   Canonicalize aliases across the receiver, arguments and all captures.
;;   The key retains the nesting and code identities but no caller-local names.
(define (flatten-call args reject)
  (define names (make-hash))
  (define actuals '())
  ;; normalize : (or/c operand? closure-shape?) natural? -> (or/c operand? closure-shape?)
  ;;   Share one parameter for repeated reads of the same pure operand.
  (define (normalize v depth)
    (when (> depth 4) (reject))
    (cond
      [(operand? v)
       (define name
         (hash-ref! names v
                    (lambda ()
                      (define i (hash-count names))
                      (when (>= i (length slots)) (reject))
                      (set! actuals (cons (operand-expr v) actuals))
                      (list-ref slots i))))
       (operand (operand-shape v) `(local.get ,name))]
      [else
       (struct-copy closure-shape v
         [fields (for/list ([cap (in-list (closure-shape-fields v))])
                   (normalize cap (add1 depth)))])]))
  (define key (for/list ([v (in-list args)]) (normalize v 0)))
  (values key (reverse actuals)))

;; specialize-family : list? closure-shape? hash? hash? -> (or/c #f pair?)
;;   Build private workers transactionally. Recursive calls can refer to an
;;   in-progress key, but no partially verified worker survives a failed proof.
(define (specialize-family call receiver functions applications)
  (let/ec fail
    (define memo (make-hash))
    (define workers '())
    (define fuel 1800)
    ;; reject : -> none/c
    ;;   Retain the original call and all its allocations.
    (define (reject) (fail #f))
    ;; invoke : symbol? (or/c symbol? #f) list? -> list?
    ;;   Resolve a direct or checked dispatch and preserve its tail position.
    (define (invoke op target args)
      (define code (target-of (car args)))
      (unless (and code (or (not target) (eq? code target))) (reject))
      (define-values (key actuals) (flatten-call args reject))
      (unless (hash-has-key? memo key)
        (when (>= (hash-count memo) 12) (reject))
        (define name (string->symbol (format "$virtual.~a" (hash-count memo))))
        (when (hash-has-key? functions name) (reject))
        (hash-set! memo key name)
        (define body (rewrite (hash-ref functions code) key))
        (define params
          (for/list ([slot (in-list slots)] [_ (in-list actuals)]) `(param ,slot (ref eq))))
        (set! workers (cons `(func ,name ,@params (result (ref eq)) ,@body) workers)))
      `(,op ,(hash-ref memo key) ,@actuals))
    ;; rewrite : list? list? -> list?
    ;;   Validate each use, retaining control flow, ordinary primitive calls,
    ;;   one-value checks and the original locals of the scalar body.
    (define (rewrite f key)
      (match f
        [`(func ,_ (type ,type) (param $clos (ref $Closure)) (param ,xs (ref eq)) ...
                (result (ref eq)) ,body ...)
         (unless (and (= (length xs) (sub1 (length key)))
                      (eq? type (case (length xs) [(1) '$UnaryClosureCode] [(3) '$TernaryClosureCode]
                                  [else #f])))
           (reject))
         (define env (make-immutable-hasheq (map cons (cons '$clos xs) key)))
         ;; argument : datum? -> (or/c operand? closure-shape?)
         ;;   Resolve operands in the original callee's lexical environment.
         (define (argument e) (read-operand e env functions reject))
         ;; walk : datum? -> datum?
         ;;   Bypass the compiler's registered procedure check only when the
         ;;   substituted receiver proves both the target and its exact arity.
         (define (walk d)
           (set! fuel (sub1 fuel))
           (when (negative? fuel) (reject))
           (match d
             [`(block (result (ref eq)) (local.set ,raw ,p)
                      (if (i32.eqz (ref.test (ref $Procedure) (local.get ,raw)))
                          (then (call $raise-application-not-procedure (local.get ,raw)) (unreachable)))
                      (local.set ,checked (ref.cast (ref $Procedure) (local.get ,raw)))
                      (return_call ,dispatch (local.get ,checked) ,args ...))
              (unless (and (eq? checked (hash-ref applications raw #f))
                           (eq? dispatch (case (length args) [(1) '$dispatch-unary]
                                           [(3) '$dispatch-ternary] [else #f])))
                (reject))
              (invoke 'return_call #f (map argument (cons p args)))]
             [`(,(and op (or 'call 'return_call)) ,target ,args ...)
              #:when (hash-has-key? functions target)
              (unless (memv (length args) '(2 4)) (reject))
              (invoke op target (map argument args))]
             [`(,(or 'local.set 'local.tee) ,id ,_) #:when (hash-has-key? env id) (reject)]
             [`(local ,id ,_) #:when (memq id slots) (reject)]
             [`(struct.set . ,_) (reject)]
             [(or `(local.get ,_) `(struct.get ,_ ,_ (ref.cast (ref ,_) (local.get ,_))))
              (define v (argument d))
              (unless (operand? v) (reject))
              (if (equal? d '(local.get $clos))
                  `(ref.cast (ref $Closure) ,(operand-expr v))
                  (operand-expr v))]
             [(? pair?) (map walk d)]
             [_ d]))
         (map walk body)]
        [_ (reject)]))
    (match-define `(,op ,target (ref.cast (ref $Closure) ,local) ,x ,y ,cb) call)
    (define args
      (for/list ([arg (in-list (list x y cb))]) (read-operand arg #hasheq() functions reject)))
    (define replacement (invoke op target (cons (operand receiver local) args)))
    (cons replacement workers)))

;; movable? : datum? -> boolean?
;;   The family builder has already proved these casts and inline field
;;   reads safe. Restrict substitution to these and effect-free leaf values.
(define (movable? d)
  (match d
    [`(local.get ,_) #t]
    [`(ref.i31 (i32.const ,_)) #t]
    [`(struct.get ,layout ,_ (ref.cast (ref ,layout) ,v)) (movable? v)]
    [_ #f]))

;; forwarder : list? -> (or/c #f procedure?)
;;   Recognize a single tail transfer, possibly preceded by unused compiler
;;   dispatch scratch initialization. All free reads must be parameters.
(define (forwarder f)
  (match f
    [`(func ,_ (param ,xs (ref eq)) ... (result (ref eq)) ,body ...)
     (define transfer
       (match body
         [(list t) t]
         [`((local ,a (ref $Procedure)) (local ,b (ref eq))
            (local.set ,b (global.get $false)) (local.set ,a (global.get $dummy-closure)) ,t) t]
         [_ #f]))
     (match transfer
       [`(return_call ,to ,vs ...)
        #:when (andmap movable? vs)
        (lambda (op args reject)
          (unless (and (= (length xs) (length args)) (andmap movable? args)) (reject))
          (define env (make-immutable-hasheq (map cons xs args)))
          ;; subst : datum? -> datum?
          ;;   Substitute simultaneously, preserving names in the caller's scope.
          (define (subst e)
            (match e
              [`(local.get ,x) (hash-ref env x reject)]
              [(? pair?) (map subst e)]
              [_ e]))
          `(,op ,to ,@(map subst vs)))]
       [_ #f])]
    [_ #f]))

;; compact-family : pair? -> (or/c #f pair?)
;;   Fold one layer of forwarding workers at their callers, keeping the
;;   caller's tail position. Reject chains and cycles instead of expanding
;;   them recursively. Bound emitted code independently of analysis work.
(define (compact-family family)
  (define adapters
    (for/hasheq ([f (in-list (cdr family))] #:do [(define emit (forwarder f))] #:when emit)
      (values (cadr f) emit)))
  (let/ec fail
    ;; reject : -> none/c
    ;;   Fall back to the original unspecialized call.
    (define (reject) (fail #f))
    ;; fold-call : datum? -> datum?
    ;;   Rewrite only private direct calls in the new code.
    (define (fold-call d)
      (match d
        [`(,(and op (or 'return_call 'call)) ,target ,args ...)
         #:when (hash-has-key? adapters target)
         (define result ((hash-ref adapters target) op args reject))
         (when (hash-has-key? adapters (cadr result)) (reject))
         result]
        [(? pair?) (map fold-call d)]
        [_ d]))
    (define result
      (cons (fold-call (car family))
            (for/list ([f (in-list (cdr family))] #:unless (hash-has-key? adapters (cadr f)))
              (fold-call f))))
    ;; Count folded WAT forms, including declarations and duplicated reads.
    (define remaining 512)
    ;; charge : datum? -> void?
    ;;   Stop before committing a large specialized family.
    (define (charge d)
      (when (pair? d)
        (set! remaining (sub1 remaining))
        (when (negative? remaining) (reject))
        (for-each charge d)))
    (for-each charge result)
    result))

;; specialize-virtual-callbacks : list? hash? -> list?
;;   Try a fixed number of proven sites in source order. Keep the generic
;;   entries available to every other caller and specialize at most one family.
(define (specialize-virtual-callbacks functions applications)
  (define by-name (for/hasheq ([f (in-list functions)]) (values (cadr f) f)))
  (define attempts 0)
  (let/ec done
    ;; try : list? list? closure-shape? -> void?
    ;;   Replace only the original call in its enclosing function.
    (define (try parent call receiver)
      (when (= attempts 6) (done functions))
      (set! attempts (add1 attempts))
      (define candidate (specialize-family call receiver by-name applications))
      (define family (and candidate (compact-family candidate)))
      (when family
        ;; replace : datum? -> datum?
        ;;   Match by node identity to avoid changing similar calls in other scopes.
        (define (replace d)
          (cond [(eq? d call) (car family)] [(pair? d) (map replace d)] [else d]))
        (define revised (replace parent))
        (done (append (for/list ([f (in-list functions)]) (if (eq? f parent) revised f))
                      (cdr family)))))
    (for-each-factory-call functions by-name try)
    functions))

(module+ test
  (require rackunit)
  (define receiver (closure-shape '$parse '$Closure1 '(#f)))
  (define call
    '(call $parse (ref.cast (ref $Closure) (local.get $parser)) (local.get $s) (local.get $i)
           (struct.new $Closure1 (i32.const 0) (global.get $false)
                       (struct.new $ProcedureInfo (ref.i31 (i32.const 2))
                                   (global.get $the-racket-realm) (ref.func $invoke-closure))
                       (global.get $false) (ref.func $end) (local.get $s))))
  (define end
    '(func $end (type $UnaryClosureCode) (param $clos (ref $Closure)) (param $i (ref eq))
           (result (ref eq)) (return (struct.get $Closure1 $free0 (ref.cast (ref $Closure1)
                                                                         (local.get $clos))))))
  (define dispatch
    '(block (result (ref eq)) (local.set $raw (local.get $accept))
            (if (i32.eqz (ref.test (ref $Procedure) (local.get $raw)))
                (then (call $raise-application-not-procedure (local.get $raw)) (unreachable)))
            (local.set $p (ref.cast (ref $Procedure) (local.get $raw)))
            (return_call $dispatch-unary (local.get $p) (local.get $i))))
  ;; attempt : datum? [hash?] -> (or/c #f pair?)
  ;;   Exercise both receiver and callback verification without a frontend.
  (define (attempt body [apps (hasheq '$raw '$p)])
    (define parse
      `(func $parse (type $TernaryClosureCode) (param $clos (ref $Closure))
             (param $s (ref eq)) (param $i (ref eq)) (param $accept (ref eq))
             (result (ref eq)) (local $raw (ref eq)) (local $p (ref $Procedure)) ,body))
    (specialize-family call receiver (hasheq '$parse parse '$end end) apps))
  (check-equal? (car (attempt dispatch))
                '(call $virtual.0 (local.get $parser) (local.get $s) (local.get $i)))
  (check-false (attempt dispatch #hasheq()))
  (check-false (attempt '(return (local.get $accept))))
  (check-false (attempt '(return (ref.eq (local.get $accept) (local.get $s)))))
  (check-false (attempt '(return_call $unknown (local.get $accept))))
  (check-false (attempt '(return_call $parse (ref.cast (ref $Closure) (local.get $accept))
                                      (local.get $s) (local.get $i) (local.get $accept))))
  (check-false (attempt `(block (local.set $accept (local.get $s)) ,dispatch)))
  (check-false (attempt `(block (local.tee $clos (local.get $clos)) ,dispatch))))

(module+ test
  (define reorder
    '(func $forward (param $x (ref eq)) (param $y (ref eq)) (result (ref eq))
           (return_call $worker (local.get $y) (local.get $x))))
  (for ([op '(call return_call)])
    (check-equal?
     (compact-family (list `(,op $forward (local.get $y) (local.get $x)) reorder))
     `((,op $worker (local.get $x) (local.get $y)))))
  (check-false (compact-family (list '(call $forward (call $effect) (local.get $x)) reorder)))
  (check-false
   (compact-family
    '((call $again (local.get $x))
      (func $again (param $x (ref eq)) (result (ref eq)) (return_call $again (local.get $x))))))
  (check-false
   (compact-family (list '(call $large) `(func $large ,@(make-list 512 '(nop)))))))
