#lang racket/base

(require racket/list racket/match "callback-arguments.rkt" "shared-types.rkt"
         "../private/parameters.rkt")

(provide make-direct-entries register-direct-entry! register-known1-wrapper!
         register-tail-helper! specialize-direct-calls)

;; Keep the checked entry for exports and calls with unknown counts.
;; Exact direct calls and fixed-arity closures can share a scalar body.
(struct entry (name arity prefix closure-type split))
(struct forwarding-entry entry (worker))

;; make-direct-entries : -> hash?
;;   Index eligible lifted functions by identity so rewritten startup functions
;;   cannot accidentally be replaced with their pre-optimization bodies.
(define (make-direct-entries) (make-hasheq))

;; register-direct-entry! : hash? list? list? list? list? list? list? list? -> void?
;;   Save the two entry conventions for one fixed-arity lifted function.
;;   The prologue starts with the arity check, followed by local initializers.
(define (register-direct-entry! entries function header environment params locals probes prologue)
  (define name (string->symbol (format "~a.scalar" (cadr function))))
  (define arity (length params))
  ;; Known helpers use a different environment convention. Only ordinary
  ;; fixed-arity closure code may advertise a scalar calling convention.
  (define closure-type
    (and (member '(type $ClosureCode) header)
         (let ([sig (scalar-signature-for arity)])
           (and sig (scalar-signature-type sig)))))
  ;; split : datum? (datum? -> datum?) -> (listof datum?)
  ;;   Share one body. Successful entries run the probes there, while a failed
  ;;   arity check runs them immediately before raising the original error.
  (define (split body rewrite)
    (match-define `(if ,mismatch (then ,failure ...)) (car prologue))
    (define adapter
      `(,@header
        (if ,mismatch (then ,@probes ,@failure))
        (return_call ,name
                     ,@(for/list ([env (in-list environment)]) `(local.get ,(cadr env)))
                     ,@(for/list ([i (in-range arity)])
                         `(array.get $Args (local.get $args) (i32.const ,i))))))
    ;; Formals already have the names used by the body. They move from locals
    ;; initialized by array.get to parameters, including unused operands.
    (define names (map cadr params))
    (define scalar-locals
      (filter (lambda (local) (not (memq (cadr local) names))) locals))
    (define scalar
      `(func ,name ,@(if closure-type `((type ,closure-type)) '())
             ,@environment ,@params (result (ref eq))
             ,@scalar-locals ,@probes ,@(rewrite (cdr prologue)) ,body))
    (list adapter scalar))
  (hash-set! entries function (entry name arity (length environment) closure-type split)))

;; register-known1-wrapper! : hash? list? list? -> void?
;;   Keep a binary wrapper's checked export and closure code unchanged. Read
;;   the capture inside the bridge, after both actuals have been evaluated.
(define (register-known1-wrapper! entries wrapper worker)
  (define target (hash-ref entries worker #f))
  (when (and target (= (entry-arity target) 2) (= (entry-prefix target) 1))
    (define label (cadr worker))
    (match wrapper
      [`(func ,name (export ,_) (type $ClosureCode)
              (param $clos (ref $Closure)) (param $args (ref $Args)) (result (ref eq))
              (return_call ,(== label) ,capture (local.get $args)))
       (define scalar (string->symbol (format "~a.scalar" name)))
       ;; split : datum? procedure? -> (listof datum?)
       ;;   Share the worker's scalar body without unpacking an argument array.
       (define (split _body _rewrite)
         (list wrapper
               `(func ,scalar (param $clos (ref $Closure))
                      (param $left (ref eq)) (param $right (ref eq)) (result (ref eq))
                      (return_call ,(entry-name target) ,capture (local.get $left) (local.get $right)))))
       (hash-set! entries wrapper (forwarding-entry scalar 2 1 #f split label))]
      ;; Leave instrumented wrappers with their original probes.
      [_ (void)])))

;; packed-operands : datum? -> (or/c #f list?)
;;   Remove only the compiler's exact array constructor and its optional probe.
(define (packed-operands form)
  (match form
    [`(block (result (ref $Args)) (call $debug-allocation-tick (i32.const 5)) ,array)
     (packed-operands array)]
    [`(array.new_fixed $Args ,n ,args ...) #:when (equal? n (length args)) args]
    [_ #f]))

(struct tail-site (label type captures args))

;; register-tail-helper! : hash? list? symbol? symbol? natural? -> void?
;;   Keep only an immediate exact tail call of the singleton direct binding.
;;   Reuse the emitted operands so that capture order and boxed locations agree
;;   with ordinary closure construction. Reject patches and intervening effects.
(define (register-tail-helper! sites block label var arity)
  ;; independent? : datum? -> boolean?
  ;;   Reject a second use hidden in an operand, even inside a scoped RHS.
  (define (independent? d)
    (if (pair? d) (andmap independent? d) (not (eq? d var))))
  (match block
    [`(block (result (ref eq))
             (local.set ,(== var) (ref.i31 (i32.const ,_)))
             (local.set ,(== var)
                        (struct.new ,(and type (or '$Closure1 '$Closure2 '$Closure3))
                                    (i32.const 0) (global.get ,_)
                                    (struct.new $ProcedureInfo (ref.i31 (i32.const ,_))
                                                (global.get ,_) (ref.func $invoke-closure))
                                    (global.get $false) (ref.func ,(== label)) ,captures ...))
             (return_call ,(== label) (ref.cast (ref $Closure) (local.get ,(== var)))
                          (array.new_fixed $Args ,(== arity) ,args ...)))
     (when (and (= arity (length args))
                (= (length captures) (case type [($Closure1) 1] [($Closure2) 2] [else 3]))
                (andmap independent? captures) (andmap independent? args))
       (hash-set! sites block (tail-site label type captures args)))]
    [_ (void)]))

;; helper-name : tail-site? -> symbol?
;;   Encode the number of hidden parameters separately from the source arity.
(define (helper-name site)
  (string->symbol (format "~a.env~a.scalar" (tail-site-label site)
                          (length (tail-site-captures site)))))

;; tail-helper-functions : tail-site? entry? list? -> (or/c #f list?)
;;   Move a scalar body to a private entry only if every use of its environment
;;   is a field read or an exact tail call to itself. Keep the checked export.
(define (tail-helper-functions site target function)
  (let/ec reject
    (define label (tail-site-label site))
    (define type (tail-site-type site))
    (define width (length (tail-site-captures site)))
    (define name (helper-name site))
    (define env (take '($env0 $env1 $env2) width))
    (define gets (for/list ([x (in-list env)]) `(local.get ,x)))
    (define reads
      (for/list ([field (in-list '($free0 $free1 $free2))] [x (in-list env)])
        `(struct.get ,type ,field (ref.cast (ref ,type) (local.get $clos)))))
    (define recursive? #f)
    ;; lower : datum? -> datum?
    ;;   Retain ordinary direct calls for the existing specialization pass.
    (define (lower d)
      (match d
        [`(return_call ,(== label) (local.get $clos) (array.new_fixed $Args ,n ,args ...))
         (unless (= n (entry-arity target) (length args)) (reject #f))
         (set! recursive? #t)
         `(return_call ,name ,@gets ,@(map lower args))]
        [(cons 'struct.get _)
         (define i (index-of reads d))
         (if i (list-ref gets i) (map lower d))]
        [(? pair?) (map lower d)]
        [_ (when (or (eq? d '$clos) (eq? d label) (memq d env)) (reject #f))
           d]))
    (match-define (list adapter scalar) ((entry-split target) (last function) values))
    (match-define `(func ,_ (type ,_) (param $clos (ref $Closure)) ,body ...) scalar)
    (define lowered (map lower body))
    (match-define `(return_call ,_ (local.get $clos) ,args ...) (last adapter))
    (and recursive?
         (list `(,@(drop-right adapter 1) (return_call ,name ,@reads ,@args))
               `(func ,name ,@(for/list ([x (in-list env)]) `(param ,x (ref eq))) ,@lowered)))))

;; Limit the number of checked adapters introduced solely for nullary
;; dispatch. Direct calls already pay for their scalar entries.
(define nullary-entry-budget 4)

;; select-nullary-entries : list? hash? hash? -> hash?
;;   Find surviving direct calls and closure references before rewriting
;;   forward references. Only modules with nullary dispatch need this scan.
(define (select-nullary-entries functions targets proven)
  (define selected (make-hasheq))
  (define referenced (make-hasheq))
  ;; nullary? : symbol? -> boolean?
  ;;   Exclude outlined helpers and non-closure entry conventions.
  (define (nullary? label)
    (define target (hash-ref targets label #f))
    (and target (eq? (entry-closure-type target) '$NullaryClosureCode)))
  ;; visit : datum? -> void?
  ;;   Count each label once, irrespective of how many sites mention it.
  (define (visit d)
    (when (pair? d)
      (match d
        [`(ref.func ,label)
         (when (nullary? label) (hash-set! referenced label #t))]
        [`(,(or 'call 'return_call) ,label ,_ ,args)
         (when (and (nullary? label) (null? (packed-operands args)))
           (hash-set! selected label #t))]
        [_ (void)])
      (for-each visit d)))
  (for-each visit functions)
  ;; Small pools cover opaque thunks, including those stored in data
  ;; structures. For larger pools only spend slots on known call targets,
  ;; in stable lift order. Every other closure keeps its checked code.
  (define candidates
    (for/list ([f (in-list functions)]
               #:do [(define label (cadr f))]
               #:when (and (hash-ref referenced label #f) (not (hash-ref selected label #f))))
      label))
  (define small? (<= (length candidates) nullary-entry-budget))
  (define remaining nullary-entry-budget)
  (for ([label (in-list candidates)]
        #:break (zero? remaining)
        #:when (or small? (hash-ref proven label #f)))
    (hash-set! selected label #t)
    (set! remaining (sub1 remaining)))
  selected)

;; specialize-direct-calls : (listof datum?) hash? [hash? hash? hash? hash? hash? hash? #:scalar-prefixes (or/c #f hash?)] -> (listof datum?)
;;   Resolve forward and recursive calls after startup bypasses and outlining.
;;   Never change the callee, argument order or tail position of a fallback.
(define (specialize-direct-calls functions entries [sites (hasheq)] [applications (hasheq)]
                                 [binary-targets (hasheq)] [shared-helpers (hasheq)]
                                 [dispatch-types (hasheq)] [nullary-targets (hasheq)]
                                 #:scalar-prefixes [scalar-prefixes #f])
  (define candidates
    (for/hasheq ([site (in-hash-values sites)]) (values (tail-site-label site) site)))
  ;; Only candidate bodies need an extra visit. A replaced function no longer
  ;; has its original entry, so both sides retain their ordinary convention.
  (define helpers (make-hasheq))
  (define targets (make-hasheq))
  (for ([f (in-list functions)] #:when (hash-has-key? entries f))
    (define label (cadr f))
    (define target (hash-ref entries f))
    (define site (hash-ref candidates label #f))
    (define helper
      (and site (entry-closure-type target) (= (entry-arity target) (length (tail-site-args site)))
           (tail-helper-functions site target f)))
    (if helper (hash-set! helpers label helper) (hash-set! targets label target)))
  (define replacements
    (for/hasheq ([(block site) (in-hash sites)]
                 #:when (hash-has-key? helpers (tail-site-label site)))
      (values block `(return_call ,(helper-name site)
                                ,@(tail-site-captures site) ,@(tail-site-args site)))))
  (define workers
    (for/hasheq ([(label _) (in-hash helpers)])
      (define site (hash-ref candidates label))
      (values (helper-name site) (length (tail-site-captures site)))))
  ;; Identify emitted scalar bodies by registration, independent of spelling.
  (when scalar-prefixes
    (for ([(name width) (in-hash workers)])
      (hash-set! scalar-prefixes name width)))
  (define callback-calls '())
  (define local-loops? (not (or (current-debug-allocations?) (current-debug-procedures?))))
  (define used (make-hasheq))
  (define nullary-entries
    (if (hash-has-key? dispatch-types '$NullaryClosureCode)
        (select-nullary-entries functions targets nullary-targets)
        (hasheq)))
  ;; scalar-pair? : symbol? -> boolean?
  ;;   Only closure constructors rewritten by this pass have typed code.
  (define (scalar-pair? proc)
    (match (hash-ref binary-targets proc #f)
      [(list a b)
       (for/and ([label (in-list (list a b))])
         (define target (hash-ref targets label #f))
         (and target (eq? (entry-closure-type target) '$BinaryClosureCode)))]
      [_ #f]))
  ;; rewrite : datum? -> datum?
  ;;   Rewrite nested operands first, retaining untouched subtrees by identity.
  (define (rewrite form)
    (cond
      [(not (pair? form)) form]
      [(and (eq? (car form) 'block) (hash-ref replacements form #f)) => rewrite]
      [else
       (define a (rewrite (car form)))
       (define d (rewrite (cdr form)))
       (define original (if (and (eq? a (car form)) (eq? d (cdr form))) form (cons a d)))
       (cond
         [(eq? a 'struct.new)
          (match original
            [`(struct.new ,(and type (or '$Closure '$ArrayClosure '$Closure1 '$Closure2 '$Closure3))
                          ,hash ,name ,info ,debug (ref.func ,label) ,captures ...)
             (define target (hash-ref targets label #f))
             (cond
               ;; Unary and binary entries are also used by callback and
               ;; flow specializations. For other widths avoid creating an
               ;; adapter just for a closure with no local dispatch sites.
               [(and target (entry-closure-type target)
                     (case (entry-arity target)
                       [(0) (hash-ref nullary-entries label #f)]
                       [(1 2) #t]
                       [else (hash-has-key? dispatch-types (entry-closure-type target))]))
                (hash-set! used label #t)
                `(struct.new ,type ,hash ,name ,info ,debug
                             (ref.func ,(entry-name target)) ,@captures)]
               [else original])]
            [_ original])]
         ;; Reuse same-signature helpers in this existing bottom-up walk.
         [(and (memq a '(call return_call)) (pair? d) (hash-ref shared-helpers (car d) #f))
          => (lambda (helper) (list* a helper (cdr d)))]
         [(and (memq a '(call return_call)) (pair? d) (eq? (car d) '$dispatch-binary))
          (match d
            [`($dispatch-binary (local.get ,proc) ,left ,right)
             #:when (scalar-pair? proc)
             (define clos `(ref.cast (ref $Closure) (local.get ,proc)))
             `(,(if (eq? a 'call) 'call_ref 'return_call_ref)
               $BinaryClosureCode ,clos ,left ,right
               (ref.cast (ref $BinaryClosureCode) (struct.get $Closure $code ,clos)))]
            [_ original])]
         [(and (memq a '(call return_call)) (pair? d) (hash-ref targets (car d) #f))
          => (lambda (target)
               (define operands (cdr d))
               (define prefix (entry-prefix target))
               (define args (and (= (length operands) (add1 prefix))
                                 (packed-operands (last operands))))
               (cond
                 [(and args (= (length args) (entry-arity target))
                       (or (not (forwarding-entry? target))
                           (hash-has-key? targets (forwarding-entry-worker target))))
                  (define call `(,a ,(entry-name target) ,@(take operands prefix) ,@args))
                  (hash-set! used (car d) #t)
                  (when (forwarding-entry? target)
                    (hash-set! used (forwarding-entry-worker target) #t))
                  ;; Register only exact calls to surviving scalar entries.
                  (cond
                    [(and (not (hash-empty? workers)) (= prefix 1)
                          (pair? args) (pair? (car args)) (eq? (caar args) 'struct.new))
                     (set! callback-calls (cons call callback-calls))]
                    ;; An environment-free receiver can already contain the
                    ;; entire loop. It has no closure prefix or private worker.
                    [(and local-loops? (zero? prefix) (= (entry-arity target) 2))
                     (for ([arg (in-list args)] [position (in-naturals)]
                           #:when (inline-callback? arg))
                       (set! callback-calls
                             (cons (local-loop-call call position) callback-calls)))])
                  call]
                 [else original]))]
         [else original])]))
  ;; Decide which adapters to emit only after visiting all call sites.
  (define rewritten
    (for/list ([f (in-list functions)])
      (cond
        [(hash-ref helpers (cadr f) #f) => (lambda (fs) (map rewrite fs))]
        [else (rewrite f)])))
  (define scalar-functions
    (append*
     (for/list ([f (in-list functions)] [f* (in-list rewritten)])
       (cond
         [(hash-has-key? helpers (cadr f)) f*]
         [(hash-ref used (cadr f) #f)
          (define target (hash-ref entries f))
          (when scalar-prefixes
            (hash-set! scalar-prefixes (entry-name target) (entry-prefix target)))
          ((entry-split target) (last f*) rewrite)]
         [else (list f*)]))))
  (specialize-callbacks scalar-functions workers applications callback-calls scalar-prefixes))

(module+ test
  (require rackunit)

  (define entries (make-direct-entries))
  (define env '((param $env0 (ref eq))))
  (define header
    `(func $f (export "f") (type $KnownCode1) ,@env (param $args (ref $Args)) (result (ref eq))))
  (define probes '((call $debug-invoke-tick)))
  (define mismatch '(i32.eqz (i32.eq (array.len (local.get $args)) (i32.const 1))))
  (define failure '((call $raise-arity-mismatch/proc (global.get $dummy-closure)
                          (array.len (local.get $args))) (unreachable)))
  (define prologue `((if ,mismatch (then ,@failure))))
  (define locals '((local $x (ref eq))))
  (define load '(array.get $Args (local.get $args) (i32.const 0)))
  (define body '(return_call $cons (local.get $env0) (local.get $x)))
  (define f `(,@header ,@locals ,@probes ,@prologue (local.set $x ,load) ,body))
  (register-direct-entry! entries f header env '((param $x (ref eq))) locals probes prologue)

  (define fallback
    '(func $fallback
       (ref.func $f)
       (call $f (local.get $env) (array.new_fixed $Args 0))
       (call $f (local.get $env) (local.get $args))
       (return_call $f (local.get $env)
                    (block (result (ref $Args)) (call $effect) (array.new_fixed $Args 1 (call $arg))))))
  (define caller
    '(func $caller
       (return_call $f (call $env)
                    (block (result (ref $Args)) (call $debug-allocation-tick (i32.const 5))
                           (array.new_fixed $Args 1 (call $arg))))))
  (check-equal? (specialize-direct-calls (list f fallback) entries) (list f fallback))
  (test-case "only exact binary calls forward through a surviving known1 worker"
    (define table (make-direct-entries))
    (define params '((param $x (ref eq)) (param $y (ref eq))))
    (define check '((if (i32.ne (array.len (local.get $args)) (i32.const 2)) (then (unreachable)))))
    (define worker `(,@header ,@check ,body))
    (define capture '(struct.get $Closure1 $free0 (ref.cast (ref $Closure1) (local.get $clos))))
    (define wrapper
      `(func $wrap (export "wrap") (type $ClosureCode)
             (param $clos (ref $Closure)) (param $args (ref $Args)) (result (ref eq))
             (return_call $f ,capture (local.get $args))))
    (define direct
      '(func $invoke (return_call $wrap (call $receiver)
                                  (array.new_fixed $Args 2 (call $first) (call $second)))))
    (define generic '(func $other (call $wrap (call $receiver) (array.new_fixed $Args 0))))
    (register-direct-entry! table worker header env params '() '() check)
    (register-known1-wrapper! table wrapper worker)
    (for ([fs (in-list (list (list wrapper worker generic) (list direct wrapper)))])
      (check-equal? (specialize-direct-calls fs table) fs))
    (match-define (list adapter scalar checked bridge call)
      (specialize-direct-calls (list worker wrapper direct) table))
    (check-equal? checked wrapper)
    (check-equal? (cadr scalar) '$f.scalar)
    (check-equal? (last call) '(return_call $wrap.scalar (call $receiver) (call $first) (call $second)))
    (check-equal? (last bridge) `(return_call $f.scalar ,capture (local.get $left) (local.get $right))))
  (test-case "a nullary closure alone does not force a second entry"
    (define clos '((param $clos (ref $Closure))))
    (define h `(func $read (type $ClosureCode) ,@clos (param $args (ref $Args)) (result (ref eq))))
    (define check '((if (array.len (local.get $args)) (then (unreachable)))))
    (define read-fn `(,@h ,@check (global.get $false)))
    (define make
      '(func $make (struct.new $Closure (i32.const 0) (global.get $false) (call $info)
                               (global.get $false) (ref.func $read))))
    (register-direct-entry! entries read-fn h clos '() '() '() check)
    (define fs (list make read-fn))
    (check-equal? (specialize-direct-calls fs entries) fs)
    (match-define (list factory adapter scalar)
      (specialize-direct-calls fs entries (hasheq) (hasheq) (hasheq) (hasheq)
                               (hasheq '$NullaryClosureCode #t)))
    (check-equal? (last (last factory)) '(ref.func $read.scalar))
    (check-equal? (last adapter) '(return_call $read.scalar (local.get $clos)))
    (check-equal? (third scalar) '(type $NullaryClosureCode)))
  (test-case "nullary dispatch bounds speculative entries and retains forward direct calls"
    (define labels '($a $b $c $d $e $f $g))
    (define targets
      (for/hasheq ([label (in-list labels)])
        (values label (entry label 0 1 '$NullaryClosureCode void))))
    (define functions
      (append
       (for/list ([label (in-list labels)])
         `(func ,label (ref.func ,label)))
       '((func $caller
           (call $f (local.get $clos) (array.new_fixed $Args 1 (global.get $false)))
           (return_call $g (local.get $clos) (array.new_fixed $Args 0))))))
    (check-equal? (hash-keys (select-nullary-entries functions targets (hasheq))) '($g))
    (define selected (select-nullary-entries functions targets targets))
    (check-equal? (hash-count selected) (add1 nullary-entry-budget))
    (check-true (hash-has-key? selected '$g))
    (check-false (hash-has-key? selected '$f))
    (check-true (hash-has-key? (select-nullary-entries functions targets (hasheq '$f #t)) '$f)))
  (test-case "only the code field of a surviving unary closure changes"
    (define clos '((param $clos (ref $Closure))))
    (define h
      `(func $g (export "g") (type $ClosureCode) ,@clos (param $args (ref $Args)) (result (ref eq))))
    (define g `(,@h ,@locals ,@prologue (local.set $x ,load) (return (local.get $x))))
    (register-direct-entry! entries g h clos '((param $x (ref eq))) locals '() prologue)
    (define make
      '(func $make (ref.func $g)
             (struct.new $Closure1 (i32.const 0) (global.get $false) (call $info)
                         (global.get $false) (ref.func $g) (local.get $capture))))
    (match-define (list factory adapter scalar)
      (specialize-direct-calls (list make g) entries))
    (check-equal? factory
                  '(func $make (ref.func $g)
                         (struct.new $Closure1 (i32.const 0) (global.get $false) (call $info)
                                     (global.get $false) (ref.func $g.scalar) (local.get $capture))))
    (check-equal? (last adapter) `(return_call $g.scalar (local.get $clos) ,load))
    (check-equal? (third scalar) '(type $UnaryClosureCode))
    (define replaced (append (drop-right g 1) '((return (global.get $false)))))
    (check-equal? (specialize-direct-calls (list make replaced) entries) (list make replaced)))
  (test-case "a tail helper keeps its checked entry and requires an independent call"
    (define clos '((param $clos (ref $Closure))))
    (define h
      `(func $loop (export "loop") (type $ClosureCode) ,@clos (param $args (ref $Args)) (result (ref eq))))
    (define read '(struct.get $Closure1 $free0 (ref.cast (ref $Closure1) (local.get $clos))))
    (define recur `(return_call $loop (local.get $clos) (array.new_fixed $Args 1 ,read)))
    (define loop `(,@h ,@locals ,@prologue (local.set $x ,load) ,recur))
    (register-direct-entry! entries loop h clos '((param $x (ref eq))) locals '() prologue)
    ;; site : datum? -> list?
    ;;   Construct the single binding and its immediate call with argument arg.
    (define (site arg)
      `(block (result (ref eq))
              (local.set $v (ref.i31 (i32.const 79)))
              (local.set $v (struct.new $Closure1 (i32.const 0) (global.get $false)
                                       (struct.new $ProcedureInfo (ref.i31 (i32.const 2))
                                                   (global.get $false) (ref.func $invoke-closure))
                                       (global.get $false) (ref.func $loop) (call $capture)))
              (return_call $loop (ref.cast (ref $Closure) (local.get $v))
                           (array.new_fixed $Args 1 ,arg))))
    (define sites (make-hasheq))
    (register-tail-helper! sites (site '(block (result (ref eq)) (local.get $v))) '$loop '$v 1)
    (check-true (hash-empty? sites))
    (define block (site '(call $arg)))
    (register-tail-helper! sites block '$loop '$v 1)
    (define outer `(func $outer ,block))
    (match-define (list caller adapter worker)
      (specialize-direct-calls (list outer loop) entries sites))
    (check-equal? caller '(func $outer (return_call $loop.env1.scalar (call $capture) (call $arg))))
    (check-equal? adapter `(,@h ,@prologue (return_call $loop.env1.scalar ,read ,load)))
    (check-equal? (last worker)
                  '(return_call $loop.env1.scalar (local.get $env0) (local.get $env0)))
    ;; A changed callee invalidates the plan even if the caller survived.
    (define replaced (append (drop-right loop 1) '((return (local.get $x)))))
    (check-equal? (specialize-direct-calls (list outer replaced) entries sites)
                  (list outer replaced)))
  (check-equal? (specialize-direct-calls (list caller fallback f) entries)
                `((func $caller (return_call $f.scalar (call $env) (call $arg)))
                  ,fallback
                  (,@header (if ,mismatch (then ,@probes ,@failure))
                            (return_call $f.scalar (local.get $env0) ,load))
                  (func $f.scalar ,@env (param $x (ref eq)) (result (ref eq)) ,@probes ,body)))
  ;; A startup pass replaced the body, invalidating the saved prologue.
  (define changed (append (drop-right f 1) '((return (local.get $x)))))
  (check-equal? (specialize-direct-calls (list caller changed) entries) (list caller changed)))
