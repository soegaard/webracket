#lang racket/base

(require racket/list racket/match "owned-reverse.rkt")

(provide specialize-callbacks inline-callback? local-loop-call)

;; Preserve the identity of the original scalar call for the rewrite.
(struct local-loop-call (form position))

;; inline-callback? : datum? -> boolean?
;;   Skip operands without a fresh closure carrying one to three captures.
(define (inline-callback? d)
  (match d
    [(list* 'struct.new (or '$Closure1 '$Closure2 '$Closure3) _) #t]
    [_ #f]))

;; A receiver either forwards to a private worker or contains its own loop.
;; These markers occur only in validated templates, never in the output.
(struct receiver (worker body))
(struct worker (arity body target))
(struct forward (args))
(struct invoke (op args))
(struct callback (name signature formals body reads substitutions))
(struct group (id hidden type vars first [shared? #:mutable]))
(struct site (group adapter entry caps position))

;; private-name : string? natural? natural? -> symbol?
;;   Record the number of hidden parameters for the call profiler.
(define (private-name role id hidden)
  (string->symbol (format "$label.~a~a.env~a.scalar" role id hidden)))

;; reserved? : datum? -> boolean?
;;   Keep inserted parameters disjoint from every original binding and use.
(define (reserved? d)
  (and (memq d '($callback $cb0 $cb1 $cb2)) #t))

;; analyze-receiver : datum? hash? -> (or/c #f receiver?)
;;   Require one tail transfer of the formal itself and reject all other uses.
(define (analyze-receiver f workers)
  (let/ec reject
    (define target #f)
    (match f
      [(or `(func ,label (type ,_) (param $clos (ref $Closure)) (param ,cb (ref eq)) ,body ...)
           `(func ,label (param $clos (ref $Closure)) (param ,cb (ref eq)) ,body ...))
       ;; visit : datum? -> datum?
       ;;   Mark the forwarding call and check its remaining operands.
       (define (visit d)
         (match d
           [`(return_call ,to (local.get ,(== cb)) ,args ...)
            (unless (and (not target) (hash-has-key? workers to)) (reject #f))
            (set! target to)
            (forward (map visit args))]
           [(? pair?) (map visit d)]
           [_ (when (or (eq? d cb) (eq? d label) (reserved? d)) (reject #f)) d]))
       (define template (map visit body))
       (and target (receiver target template))]
      [_ #f])))

;; analyze-worker : datum? hash? [(or/c #f 0 1)] -> (or/c #f worker?)
;;   Accept only unchanged self-forwarding and generated calls of one arity.
;;   In particular, exposing the procedure as a value anywhere disqualifies it.
(define (analyze-worker f applications [position #f])
  (let/ec reject
    ;; An explicit position identifies a callback in a local binary loop.
    ;; The older private tail workers receive it through their environment.
    (define-values (formal body)
      (match f
        [`(func ,_ (param ,x (ref eq)) (param ,y (ref eq)) (result (ref eq)) ,rest ...)
         #:when position
         (define-values (cb other) (if (zero? position) (values x y) (values y x)))
         (values cb `((param ,other (ref eq)) (result (ref eq)) ,@rest))]
        [`(func ,_ (param $env0 (ref eq)) ,rest ...)
         #:when (not position)
         (values '$env0 rest)]
        [_ (reject #f)]))
    (define arity #f)
    (define target #f)
    (define in-loop? #f)
    (define loop-call? #f)
    (define all-dropped? #t)
    ;; invocation : symbol? list? [boolean?] -> invoke?
    ;;   Require an actual callback use in the local loop before cloning it.
    (define (invocation op args [dropped? #f])
      (when in-loop? (set! loop-call? #t))
      (unless dropped? (set! all-dropped? #f))
      (invoke op (map visit args)))
    ;; visit : datum? -> datum?
    ;;   Remove the validation block only for the compiler's own scratch pair.
    (define (visit d)
      (match d
        [(cons 'loop _)
         #:when (and position (not in-loop?))
         (set! in-loop? #t)
         (define result (map visit d))
         (set! in-loop? #f)
         result]
        [`(return_call ,(== (cadr f)) (local.get $env0) ,args ...)
         #:when (not position)
         (forward (map visit args))]
        ;; Flow can already have removed the callback's dispatch block.
        ;; Only a constructor for this same scalar entry can replace it.
        [`(,(and op (or 'call 'return_call)) ,fn
           (ref.cast (ref $Closure) (local.get ,(== formal))) ,args ...)
         (define n (length args))
         (unless (and (memv n '(1 2)) (symbol? fn)
                      (or (not target) (eq? target fn))
                      (or (not arity) (= arity n)))
           (reject #f))
         (set! arity n)
         (set! target fn)
         (invocation op args)]
        [(or `(block ,prefix ...
                     (local.set ,raw (local.get ,(== formal)))
                     (if (i32.eqz (ref.test (ref $Procedure) (local.get ,raw)))
                         (then (call $raise-application-not-procedure (local.get ,raw)) (unreachable)))
                     (local.set ,p (ref.cast (ref $Procedure) (local.get ,raw)))
                     ,result)
             `(block ,prefix ...
                     (local.set ,raw (local.get ,(== formal)))
                     (local.set ,p (ref.cast (ref $Procedure) (local.get ,raw)))
                     ,result))
         (unless (and (eq? (hash-ref applications raw #f) p)
                      (or (null? prefix) (equal? prefix '((result (ref eq))))))
           (reject #f))
         ;; application : datum? [boolean?] -> invoke?
         ;;   Retain tail position and recursively check the actual operands.
         (define (application call [dropped? #f])
           (match call
             [`(,(and op (or 'call_ref 'return_call_ref)) $BinaryClosureCode
                (ref.cast (ref $Closure) (local.get ,(== p))) ,left ,right
                (ref.cast (ref $BinaryClosureCode)
                          (struct.get $Closure $code (ref.cast (ref $Closure) (local.get ,(== p))))))
              (when (and arity (not (= arity 2))) (reject #f))
              (set! arity 2)
              (invocation (if (eq? op 'call_ref) 'call 'return_call) (list left right) dropped?)]
             [`(,(and op (or 'call 'return_call)) ,dispatch (local.get ,(== p)) ,args ...)
              (define n (case dispatch [($dispatch-unary) 1] [($dispatch-binary) 2] [else #f]))
              (unless (and n (= n (length args)) (or (not arity) (= arity n))) (reject #f))
              (set! arity n)
              (invocation op args dropped?)]
             [_ (reject #f)]))
         (match result
           [`(local.set ,x ,call) `(local.set ,(visit x) ,(application call))]
           ;; Discard the result at the same point, without requiring one value.
           [`(drop ,(and call (list* (or 'call 'call_ref) _)))
            `(drop ,(application call #t))]
           [call (application call)])]
        [(? pair?) (map visit d)]
        [_ (when (or (eq? d formal) (eq? d (cadr f)) (reserved? d)) (reject #f)) d]))
    (define template (map visit body))
    (and arity (or (not position) loop-call?)
         ;; Limit second-operand clones to proven targets and effect-only uses.
         (or (not (eqv? position 1)) target all-dropped?)
         (worker arity template target))))

;; analyze-callback : datum? symbol? list? symbol? -> (or/c #f callback?)
;;   Move a scalar body only when all closure accesses read the inline fields.
(define (analyze-callback f layout vars name)
  (let/ec reject
    (match f
      [`(func ,label (type ,(and sig (or '$UnaryClosureCode '$BinaryClosureCode)))
              (param $clos (ref $Closure)) (param ,xs (ref eq)) ... (result (ref eq)) ,body ...)
       (define reads
         (for/list ([x (in-list vars)] [field '($free0 $free1 $free2)])
           `(struct.get ,layout ,field (ref.cast (ref ,layout) (local.get $clos)))))
       (define substitutions (make-hasheq))
       ;; check : datum? -> void?
       ;;   Save the exact nodes so nested eligible calls can still be rewritten.
       (define (check d)
         (cond
           [(not (pair? d))
            (when (or (eq? d '$clos) (eq? d label) (reserved? d)) (reject #f))]
           [(and (eq? (car d) 'struct.get) (index-of reads d))
            => (lambda (i) (hash-set! substitutions d `(local.get ,(list-ref vars i))))]
           [else (for-each check d)]))
       (for-each check xs)
       (for-each check body)
       (callback name sig xs body reads substitutions)]
      [_ #f])))

;; extra : group? -> natural?
;;   Count additional parameters after replacing the original callback operand.
(define (extra g)
  (+ (length (group-vars g)) (if (group-shared? g) 0 -1)))

;; loop-name : group? -> symbol?
;;   Retain the worker's other hidden parameters.
(define (loop-name g)
  (private-name "lp" (group-id g) (+ (group-hidden g) (extra g))))

;; adapter-name : group? natural? -> symbol?
;;   Include the receiver's original closure parameter in the hidden count.
(define (adapter-name g id)
  (private-name "hof" id (add1 (extra g))))

;; parameters : list? -> list?
;;   Pass the original tagged references, including shared boxes.
(define (parameters vars)
  (for/list ([x (in-list vars)]) `(param ,x (ref eq))))

;; instantiate : list? group? [natural?] -> list?
;;   Use a direct call for a singleton, or pass one typed code reference
;;   through every recursive step when multiple labels share this worker.
(define (instantiate body g [position 0])
  (define code (if (group-shared? g) '((local.get $callback)) '()))
  (define gets (for/list ([x (in-list (group-vars g))]) `(local.get ,x)))
  ;; emit : datum? -> datum?
  ;;   Expand markers once, preserving argument order and tail position.
  (define (emit d)
    (match d
      [(forward args) `(return_call ,(loop-name g) ,@code ,@gets ,@(map emit args))]
      [(invoke op args)
       (if (group-shared? g)
           `(,(if (eq? op 'call) 'call_ref 'return_call_ref)
             ,(group-type g) ,@gets ,@(map emit args) ,@code)
           `(,op ,(group-first g) ,@gets ,@(map emit args)))]
      [(? pair?) (map emit d)]
      [_ d]))
  ;; Preserve any parameter before the callback. Its operand must still be
  ;; evaluated before the captures, including when both have side effects.
  (define-values (leading rest) (split-at body position))
  (append leading
          (if (group-shared? g) `((param $callback (ref ,(group-type g)))) '())
          (parameters (group-vars g))
          (map emit rest)))

;; plan-callbacks : list? hash? hash? list? -> (values hash? hash? list?)
;;   Analyze each binding once, including failures. One worker accepts only
;;   one arity and at most three widths, even across many different receivers.
(define (plan-callbacks functions workers applications calls)
  (define original  (for/hasheq ([f (in-list functions)]) (values (cadr f) f)))
  (define receivers (make-hasheq))
  (define loops     (make-hash))
  (define bodies    (make-hash))
  (define groups    (make-hash))
  (define adapters  (make-hash))
  (define selected  (make-hasheq))
  (define sites     (make-hasheq))
  (define clones    '())

  ;; register! : list? symbol? receiver? worker? callback? list? list? (or/c #f 0 1) -> void?
  ;;   Saturate at two distinct labels. Defer emission until the decision
  ;;   is final so even the first site uses the same calling convention.
  (define (register! call to route loop cb vars caps position)
    (define target (receiver-worker route))
    (define width  (length vars))
    (define entry  (callback-name cb))
    (define g
      (hash-ref! groups (list target position width)
        (lambda ()
          (define type (string->symbol (format "$Prim~a" (+ width (worker-arity loop)))))
          ;; A local loop replaces one callback formal with its environment.
          (define hidden (if (receiver-body route) (hash-ref workers target) 1))
          (define g (group (hash-count groups) hidden type vars entry #f))
          ;; build-loop : hash? -> list?
          ;;   Share the loop across all receivers with this shape.
          (define (build-loop private)
            ;; Only adapters and self transfers can enter these clones.
            (when (receiver-body route) (hash-set! private (loop-name g) #t))
            `(func ,(loop-name g) ,@(instantiate (worker-body loop) g (or position 0))))
          (set! clones (cons build-loop clones))
          g)))
    (unless (eq? (group-first g) entry) (set-group-shared?! g #t))
    ;; make-adapter! : -> natural?
    ;;   Keep the receiver's own closure and forward the new operands.
    (define (make-adapter!)
      (define id (hash-count adapters))
      ;; build-receiver : hash? -> list?
      ;;   Delay emission until the group's calling convention is known.
      (define (build-receiver _private)
        `(func ,(adapter-name g id) (param $clos (ref $Closure))
               ,@(instantiate (receiver-body route) g)))
      (set! clones (cons build-receiver clones))
      id)
    (define id (and (receiver-body route) (hash-ref! adapters (list to width) make-adapter!)))
    (hash-set! sites call (site g id entry caps position)))

  (for ([candidate (in-list calls)])
    (define position (and (local-loop-call? candidate) (local-loop-call-position candidate)))
    (define call (if position (local-loop-call-form candidate) candidate))
    (define to (cadr call))
    (match (if (eqv? position 0) (third call) (fourth call))
      [`(struct.new ,(and layout (or '$Closure1 '$Closure2 '$Closure3))
                    (i32.const 0) (global.get ,_)
                    (struct.new $ProcedureInfo (ref.i31 (i32.const ,ar))
                                (global.get ,_) (ref.func $invoke-closure))
                    (global.get $false) (ref.func ,fn) ,caps ...)
       (define width (case layout [($Closure1) 1] [($Closure2) 2] [else 3]))
       (define route
         (hash-ref! receivers to
           (lambda ()
             (if position (receiver to #f) (analyze-receiver (hash-ref original to #f) workers)))))
       (define loop
         (and route
              (let ([target (receiver-worker route)])
                (hash-ref! loops (cons target position)
                  (lambda () (analyze-worker (hash-ref original target #f) applications position))))))
       (when (and loop (not (hash-has-key? sites call))
                  (or (not (worker-target loop)) (eq? fn (worker-target loop)))
                  (= width (length caps)) (equal? ar (* 2 (worker-arity loop))))
         (define vars (take '($cb0 $cb1 $cb2) width))
         (define cb
           (hash-ref! bodies (list fn layout)
             (lambda () (analyze-callback (hash-ref original fn #f) layout vars
                                          (private-name "cb" (hash-count bodies) width)))))
         (when (and cb (= (length (callback-formals cb)) (worker-arity loop))
                    (eq? cb (hash-ref selected fn cb)))
           (hash-set! selected fn cb)
           (register! call to route loop cb vars caps position)))]
      [_ (void)]))
  (values sites selected (reverse clones)))

;; emit-callbacks : list? hash? hash? list? (or/c #f hash?) -> list?
;;   Move each eligible body once and retain the original checked and scalar
;;   entries for callers that still supply a procedure.
(define (emit-callbacks functions sites selected clones scalar-prefixes)
  (define typed
    (for/hasheq ([s (in-hash-values sites)] #:when (group-shared? (site-group s)))
      (values (site-entry s) (group-type (site-group s)))))
  ;; rewrite : datum? hash? -> datum?
  ;;   Substitute at the original evaluation point, including inside callbacks.
  (define (rewrite d reads)
    (cond
      [(not (pair? d)) d]
      [(hash-ref reads d #f) => values]
      [(hash-ref sites d #f)
       => (lambda (s)
            (match-define (site g id entry caps position) s)
            (define code (if (group-shared? g) `((ref.func ,entry)) '()))
            (define captures (rewrite caps reads))
            (cond
              [id
               (match-define (list* op _ env _ args) d)
               `(,op ,(adapter-name g id) ,(rewrite env reads)
                     ,@code ,@captures ,@(rewrite args reads))]
              [(eqv? position 1)
               `(,(car d) ,(loop-name g) ,(rewrite (third d) reads) ,@code ,@captures)]
              [else
               `(,(car d) ,(loop-name g) ,@code ,@captures ,(rewrite (fourth d) reads))]))]
      [else
       (define a (rewrite (car d) reads))
       (define b (rewrite (cdr d) reads))
       (if (and (eq? a (car d)) (eq? b (cdr d))) d (cons a b))]))
  ;; split : symbol? callback? -> list?
  ;;   Both entry points share a body with explicit environment parameters.
  (define (split label cb)
    (match-define (callback name sig xs body reads substitutions) cb)
    (define captures (take '($cb0 $cb1 $cb2) (length reads)))
    (define type (hash-ref typed name #f))
    ;; The body now runs under its own name with explicit captures.
    (when scalar-prefixes (hash-set! scalar-prefixes name (length captures)))
    (list
     `(func ,label (type ,sig) (param $clos (ref $Closure)) ,@(parameters xs) (result (ref eq))
            (return_call ,name ,@reads ,@(for/list ([x xs]) `(local.get ,x))))
     `(func ,name ,@(if type `((type ,type)) '())
            ,@(parameters captures) ,@(parameters xs) (result (ref eq))
            ,@(rewrite body substitutions))))
  (define private (make-hasheq))
  (append
   (append*
    (for/list ([f (in-list functions)])
      (define cb (hash-ref selected (cadr f) #f))
      (if cb (split (cadr f) cb) (list (rewrite f (hasheq))))))
   (specialize-owned-reversals
    (for/list ([build (in-list clones)]) (build private)) private)))

;; specialize-callbacks : list? hash? hash? list? [(or/c #f hash?)] -> list?
;;   Rewrite only registered scalar calls with a proven one-hop consumer.
(define (specialize-callbacks functions workers applications calls [scalar-prefixes #f])
  (cond
    [(null? calls) functions]
    [else
     (define-values (sites selected clones) (plan-callbacks functions workers applications calls))
     (if (hash-empty? sites) functions (emit-callbacks functions sites selected clones scalar-prefixes))]))

(module+ test
  (require rackunit)

  (define applications (hasheq '$raw '$checked))
  (define workers (hasheq '$loop 1))
  (define worker-form
    '(func $loop (param $env0 (ref eq)) (param $x (ref eq)) (result (ref eq))
           (local $raw (ref eq)) (local $checked (ref $Procedure))
           (block (result (ref eq))
                  (local.set $raw (local.get $env0))
                  (if (i32.eqz (ref.test (ref $Procedure) (local.get $raw)))
                      (then (call $raise-application-not-procedure (local.get $raw)) (unreachable)))
                  (local.set $checked (ref.cast (ref $Procedure) (local.get $raw)))
                  (return_call $dispatch-unary (local.get $checked) (local.get $x)))))

  ;; receiver-form : symbol? -> list?
  ;;   Model two distinct receivers that both forward to the registered loop.
  (define (receiver-form name)
    `(func ,name (param $clos (ref $Closure)) (param $f (ref eq)) (param $x (ref eq))
           (result (ref eq)) (return_call $loop (local.get $f) (local.get $x))))

  ;; callback-form : symbol? -> list?
  ;;   Return a captured value from an ordinary unary scalar entry.
  (define (callback-form name)
    `(func ,name (type $UnaryClosureCode) (param $clos (ref $Closure)) (param $x (ref eq))
           (result (ref eq)) (struct.get $Closure1 $free0 (ref.cast (ref $Closure1) (local.get $clos)))))

  ;; example : (listof symbol?) -> (values list? list?)
  ;;   Alternate receivers and keep the exact generated call nodes.
  (define (example names)
    (define calls
      (for/list ([name names] [i (in-naturals)])
        `(call ,(if (even? i) '$a '$b) (global.get $dummy-closure)
               (struct.new $Closure1 (i32.const 0) (global.get $false)
                           (struct.new $ProcedureInfo (ref.i31 (i32.const 2))
                                       (global.get $false) (ref.func $invoke-closure))
                           (global.get $false) (ref.func ,name) (ref.i31 (i32.const ,i)))
               (global.get $false))))
    (values (list* worker-form (receiver-form '$a) (receiver-form '$b)
                   `(func $caller ,@(for/list ([c calls]) `(drop ,c)))
                   (map callback-form (remove-duplicates names eq?)))
            calls))

  (test-case "the number of loop copies is independent of callbacks and receivers"
    (for ([names (list (make-list 128 '$one) (build-list 128 (lambda (i) (gensym 'callback))))])
      (define-values (fs calls) (example names))
      (define prefixes (make-hasheq))
      (define result (specialize-callbacks fs workers applications calls prefixes))
      (define distinct (length (remove-duplicates names eq?)))
      (check-equal? (hash-count prefixes) distinct)
      (check-true (for/and ([width (in-hash-values prefixes)]) (= width 1)))
      ;; One body per label, two receivers and a single loop.
      (check-equal? (length result) (+ (length fs) distinct 3))
      (define invocations
        (for/list ([f (in-list result)]
                   #:when (regexp-match? #rx"^[$]label[.]lp" (symbol->string (cadr f))))
          (car (last f))))
      (check-equal? invocations (if (= distinct 1) '(return_call) '(return_call_ref)))))

  (test-case "an environment-free receiver specializes only calls inside a loop"
    (define-values (fs calls) (example '($one)))
    (define closure (fourth (car calls)))
    (define call `(call $local ,closure (global.get $true)))
    (define use (last worker-form))
    (define loop `(loop $again (result (ref eq)) ,use))
    (for ([body (list loop use `(loop $again (return (local.get $env0)))
                      `(block (local.set $env0 (global.get $false)) ,loop))]
          [eligible? '(#t #f #f #f)])
      (define local
        `((func $local (param $env0 (ref eq)) (param $x (ref eq)) (result (ref eq))
                (local $raw (ref eq)) (local $checked (ref $Procedure)) ,body)
          (func $caller (drop ,call)) ,(last fs)))
      (define result
        (specialize-callbacks local (hasheq) applications (list (local-loop-call call 0))))
      (check-equal? (not (eq? result local)) eligible?)
      (when eligible?
        (check-match (last (second result))
                     '(drop (call $label.lp0.env1.scalar (ref.i31 (i32.const 0)) (global.get $true)))))))

  (test-case "second operand requires the exact target and keeps the first operand first"
    (define-values (fs calls) (example '($one)))
    (define closure (append (drop-right (fourth (car calls)) 1) '((call $capture))))
    (define call `(return_call $each (call $limit) ,closure))
    (for ([target '($one $other #f)])
      (define use
        (if target
            `(return_call ,target (ref.cast (ref $Closure) (local.get $env0)) (local.get $x))
            (last worker-form)))
      (define local
        `((func $each (param $x (ref eq)) (param $env0 (ref eq)) (result (ref eq))
                (local $raw (ref eq)) (local $checked (ref $Procedure))
                (loop $again (result (ref eq)) ,use))
          (func $caller ,call) ,(last fs)))
      (define result
        (specialize-callbacks local (hasheq) applications (list (local-loop-call call 1))))
      (cond
        [(eq? target '$one)
         (check-equal? (last (second result))
                       '(return_call $label.lp0.env1.scalar (call $limit) (call $capture)))
         (check-equal? (take (cddr (last result)) 2)
                       '((param $x (ref eq)) (param $cb0 (ref eq))))]
        [else (check-eq? result local)])))

  (test-case "one discarded call cannot authorize an unknown value-producing target"
    (define use (last worker-form))
    (define dropped
      `(block ,@(drop-right (cddr use) 1)
              (drop (call $dispatch-unary (local.get $checked) (local.get $x)))))
    ;; consumer : datum? -> list?
    ;;   Follow an effect-only invocation with a separate result expression.
    (define (consumer result)
      `(func $each (param $x (ref eq)) (param $env0 (ref eq)) (result (ref eq))
             (local $raw (ref eq)) (local $checked (ref $Procedure))
             (loop $again (result (ref eq)) ,dropped ,result)))
    (check-pred worker? (analyze-worker (consumer '(global.get $void)) applications 1))
    (check-false (analyze-worker (consumer use) applications 1)))

  (test-case "a resolved callback still needs its matching environment"
    (define-values (fs calls) (example '($one)))
    (for ([label '($one $other)])
      (define direct
        (cons (append (drop-right worker-form 1)
                      `((return_call ,label (ref.cast (ref $Closure) (local.get $env0)) (local.get $x))))
              (cdr fs)))
      (check-equal? (eq? direct (specialize-callbacks direct workers applications calls))
                    (eq? label '$other))))

  (test-case "typed binary calls still allow eliminating the callback closure"
    (for ([source '($checked $other)])
      (define f
        `(func $loop (param $env0 (ref eq)) (param $x (ref eq)) (result (ref eq))
               (block (result (ref eq))
                      (local.set $raw (local.get $env0))
                      (local.set $checked (ref.cast (ref $Procedure) (local.get $raw)))
                      (return_call_ref $BinaryClosureCode
                                       (ref.cast (ref $Closure) (local.get $checked))
                                       (local.get $x) (local.get $x)
                                       (ref.cast (ref $BinaryClosureCode)
                                                 (struct.get $Closure $code
                                                             (ref.cast (ref $Closure) (local.get ,source))))))))
      (define plan (analyze-worker f applications))
      (check-equal? (and plan (worker-arity plan)) (and (eq? source '$checked) 2))))

  (test-case "unregistered bindings and uses outside the application block fail closed"
    (define-values (fs calls) (example '($one $two)))
    (check-eq? (specialize-callbacks fs (hasheq) applications calls) fs)
    (check-eq? (specialize-callbacks fs workers (hasheq) calls) fs)
    (define escaping
      (cons (append (drop-right worker-form 1)
                    `((drop (local.get $env0)) ,(last worker-form)))
            (cdr fs)))
    (check-eq? (specialize-callbacks escaping workers applications calls) escaping)))
