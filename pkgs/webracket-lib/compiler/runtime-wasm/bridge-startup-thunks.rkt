;;; Inline proven calls to module-bridge wrappers during program startup.
;;; This saves wrapper compilation and call setup while keeping their Wasm
;;; exports and the original debug probes. For example, an entry helper can
;;; call $module-variable-make directly and store the resulting cell in its
;;; boxed binding. The constructor still checks that its argument is a symbol.
;;; A linklet initializer can also read the sole capture from a closure
;;; it just allocated and stored in $closedapp-clos.
;;; Proven literal-pair constructors can run in the bounded entry helpers too,
;;; retaining constant identity without compiling one wrapper per pair at startup.

#lang racket/base

(provide bypass-bridge-startup-thunks
         bypass-literal-startup-thunks
         bypass-linklet-startup-thunks)

(require racket/list
         racket/match
         racket/set
         (only-in "initializer-batches.rkt"
                  entry-result-scratch
                  top-level-initializer
                  top-level-initializer-body
                  top-level-initializer-locals)
         (only-in "../private/wasm-utils.rkt" $ Undefined))

(define bridge-cell-name  #rx"^\\$\\$webify-export-cell[0-9]+\\$[0-9]+$")
(define bridge-value-name #rx"^\\$\\$webify-export-value[0-9]+\\$[0-9]+$")
(define quoted-symbol-name #rx"^\\$symbol:quoted-symbol[0-9]+$")
(define linklet-cell-read-scratch '$linklet-cell-read-scratch)
(define startup-args-allocation-tick '(call $debug-allocation-tick (i32.const 5)))
;; allocation-without-probe : datum? -> datum?
;;   Recognize allocation operands with or without an optional debug wrapper.
(define (allocation-without-probe form)
  (match form
    [`(block (result ,_) (call $debug-allocation-tick (i32.const ,_)) ,allocation)
     allocation]
    [_ form]))

;; empty-startup-args? : datum? -> boolean?
;;   Prove arity zero in either instrumentation mode.
(define (empty-startup-args? form)
  (or (equal? form '(array.new_fixed $Args 0))
      (equal? form `(block (result (ref $Args))
                           ,startup-args-allocation-tick
                           (array.new_fixed $Args 0)))))

;; startup-args-probes : datum? -> (listof datum?)
;;   Retain the logical argument-allocation event only when the original had one.
(define (startup-args-probes args)
  (if (equal? args '(array.new_fixed $Args 0)) '() (list startup-args-allocation-tick)))

;; bridge-binding? : regexp? datum? [hash?] [symbol?] -> boolean?
;;   Recognize a generated bridge global of the requested kind.
(define (bridge-binding? pattern name [roles #f] [role #f]) ; Defaults: legacy names, no role restriction.
  (and (symbol? name)
       (if (and roles role)
           (eq? (hash-ref roles name #f) role)
           (regexp-match? pattern (symbol->string name)))))

;; checked-cell-read-result : symbol? symbol? list? list? [hash?] -> (or/c datum? #f)
;;   Copy a checked cell read into the caller's scratch and keep its runtime primitive.
(define (checked-cell-read-result primitive scratch locals body [roles #f]) ; Default: legacy generated names.
  (match body
    [`((local.set ,prefill-tmp ,(== (Undefined)))
       (return_call ,(== primitive)
         (block (result (ref eq))
           (local.set ,tmp ,(and read-cell
                                 `(struct.get $Boxed $v (ref.cast (ref $Boxed) (global.get ,cell)))))
           (if (ref.eq (local.get ,check-tmp) (global.get $undefined))
               ,(and fail `(then (drop (call $raise-unbound-variable-reference (global.get ,_))))))
           (local.get ,read-tmp))))
     #:when (and (equal? locals `((local ,tmp (ref eq))))
                 (eq? tmp prefill-tmp) (eq? tmp check-tmp) (eq? tmp read-tmp)
                 (bridge-binding? bridge-cell-name cell roles 'cell))
     `(call ,primitive
        (block (result (ref eq))
          (local.set ,scratch ,read-cell)
          (if (ref.eq (local.get ,scratch) (global.get $undefined)) ,fail)
          (local.get ,scratch)))]
    [`((local.set ,checked-prefill ,(== (Undefined)))
       (local.set ,prefill-tmp ,(== (Undefined)))
       (block (result (ref eq))
         (block
           (local.set ,tmp
             (block (result (ref eq))
               (local.set ,checked-tmp
                 ,(and read-cell `(struct.get $Boxed $v (ref.cast (ref $Boxed) (global.get ,cell)))))
               (if (ref.eq (local.get ,check-tmp) (global.get $undefined))
                   ,(and fail `(then (drop (call $raise-unbound-variable-reference (global.get ,_))))))
               (local.get ,read-tmp)))
           (local.set ,values-tmp (call $expect-one-value (local.get ,values-read-tmp))))
         (return_call ,(== primitive) (local.get ,result-tmp))))
     #:when (and (equal? locals `((local ,tmp (ref eq)) (local ,checked-tmp (ref eq))))
                 (not (eq? tmp checked-tmp))
                 (eq? tmp prefill-tmp) (eq? tmp values-tmp)
                 (eq? tmp values-read-tmp) (eq? tmp result-tmp)
                 (eq? checked-tmp checked-prefill)
                 (eq? checked-tmp check-tmp) (eq? checked-tmp read-tmp)
                 (bridge-binding? bridge-cell-name cell roles 'cell))
     ;; Independent units retain a value-count check around the checked global
     ;; read. Keep both checks, in the same order, when copying the payload.
     `(call ,primitive
        (call $expect-one-value
          (block (result (ref eq))
            (local.set ,scratch ,read-cell)
            (if (ref.eq (local.get ,scratch) (global.get $undefined)) ,fail)
            (local.get ,scratch))))]
    [_ #f]))

;; bridge-thunk-result : symbol? list? list? (or/c hash? #f) -> (or/c datum? #f)
;;   Lower the exact entry-helper bridge payload to an expression with a result.
(define (bridge-thunk-result target locals body roles)
  (match body
    [`((return_call $module-variable-make ,(and name `(global.get ,_))))
     #:when (and (null? locals) (bridge-binding? bridge-cell-name target roles 'cell))
     `(call $module-variable-make ,name)]
    [`((return ,(and value
                    `(struct.get $Boxed $v (ref.cast (ref $Boxed) (global.get ,source))))))
     #:when (and (null? locals) (bridge-binding? bridge-value-name source roles 'value))
     value]
    [_
     ;; The enclosing assignment stores its result only after this read finishes.
     (and (bridge-binding? bridge-value-name target roles 'value)
          (checked-cell-read-result '$module-variable-ref entry-result-scratch locals body roles))]))

;; bridge-thunk-instructions : datum? (list? list? -> (or/c datum? #f)) [#:requires-free? boolean?] -> (or/c list? #f)
;;   Recognize the exported nullary entry point and retain its debug instructions.
(define (bridge-thunk-instructions thunk lower-result #:requires-free? [requires-free? #f])
  (match thunk
    [`(func ,name (export ,(? string? exported-name)) (type $ClosureCode)
            (param $clos (ref $Closure)) (param $args (ref $Args)) (result (ref eq))
            ,parts ...)
     #:when (eq? name (string->symbol (string-append "$" exported-name)))
     (define-values (locals instructions)
       (splitf-at parts (lambda (part) (match part [`(local ,_ ,_) #t] [_ #f]))))
     (define-values (probes payload)
       (match instructions
         [(list* `(global.set $debug-current-procedure-name (global.get ,debug-id))
                 '(global.set $debug-current-procedure (global.get $false))
                 '(call $debug-invoke-tick) rest)
          #:when (eq? debug-id (string->symbol (string-append "$symbol:" exported-name)))
          (values (take instructions 3) rest)]
         [_ (values '() instructions)]))
     (match payload
       [`((if (i32.eqz (i32.eq (array.len (local.get $args)) (i32.const 0)))
              (then (call $raise-arity-mismatch/proc (local.get $clos) (array.len (local.get $args)))
                    (unreachable)))
          ,body ...)
        ;; Accept the original declaration and load as a pair. Only closed
        ;; wrappers may omit both, even when procedure probes are present.
        (define result
          (match* (locals body)
            [(`((local $free (ref $Free)) ,rest ...)
              `((local.set $free (struct.get $Closure $free (local.get $clos))) ,payload ...))
             (lower-result rest payload)]
            [(_ _) #:when (not requires-free?) (lower-result locals body)]
            [(_ _) #f]))
        (and result (append probes (list result)))]
       [_ #f])]
    [_ #f]))

;; lifted-function-index : (listof datum?) -> hash?
;;   Index the original lifted Wasm functions by their names.
(define (lifted-function-index lifted-functions)
  (for/hasheq ([function (in-list lifted-functions)])
    (match-define (list* 'func name _) function)
    (values name function)))

;; inlined-startup-call : list? datum? -> datum?
;;   Preserve any allocation probe before the copied debug instructions and payload.
(define (inlined-startup-call instructions args)
  `(block (result (ref eq)) ,@(startup-args-probes args) ,@instructions))

;; literal-operand? : datum? -> boolean?
;;   Accept only constant values and already constructed literal bindings.
(define (literal-operand? form)
  (match form
    [`(global.get ,(? symbol?)) #t]
    [`(ref.i31 (i32.const ,(? exact-integer?))) #t]
    [`(struct.get $Boxed $v (ref.cast (ref $Boxed) (global.get ,(? symbol?)))) #t]
    [_ #f]))

;; literal-pair-result : list? list? -> (or/c datum? #f)
;;   Copy a closed pair construction without caller locals or control transfers.
(define (literal-pair-result locals body)
  (match body
    [`((return_call $cons ,(? literal-operand? head) ,(? literal-operand? tail)))
     #:when (null? locals)
     `(call $cons ,head ,tail)]
    [_ #f]))

;; bypass-literal-startup-thunks : (listof top-level-initializer?) (listof datum?)
;;   (set/c symbol?) -> (listof top-level-initializer?)
;;   Inline proven pair literals before batching, so size limits see the copied code.
(define (bypass-literal-startup-thunks initializers lifted-functions literal-targets)
  (define functions (lifted-function-index lifted-functions))
  (for/list ([initializer (in-list initializers)])
    (define body (top-level-initializer-body initializer))
    (define rewritten
      (match body
        [`(block
           (local.set ,tmp
             (call ,callee (global.get $dummy-closure) ,(? empty-startup-args? args)))
           ,(and store
                 `(struct.set $Boxed $v (ref.cast (ref $Boxed) (global.get ,target))
                    (call $expect-one-value (local.get ,read-tmp)))))
         #:when (and (eq? tmp read-tmp) (set-member? literal-targets target))
         (define instructions
           (bridge-thunk-instructions (hash-ref functions callee #f) literal-pair-result))
         (if instructions
             `(block (local.set ,tmp ,(inlined-startup-call instructions args)) ,store)
             body)]
        [_ body]))
    (top-level-initializer rewritten (top-level-initializer-locals initializer))))

;; bypass-bridge-startup-thunks : (listof datum?) (listof datum?) [#:binding-roles hash?] -> (listof datum?)
;;   Bypass proven bridge calls in the entry helpers while leaving lifted functions intact.
(define (bypass-bridge-startup-thunks initializers lifted-functions
                                     #:binding-roles [roles #f]) ; Default: legacy generated names.
  (define functions (lifted-function-index lifted-functions))

  ;; bypass : datum? -> datum?
  ;;   Keep the allocation probe and store, and check results that may be value bundles.
  (define (bypass form)
    (match form
      [`(block
         (local.set ,(== entry-result-scratch)
           (call ,callee (global.get $dummy-closure) ,(? empty-startup-args? args)))
         ,(and store `(struct.set $Boxed $v ,(and box `(ref.cast (ref $Boxed) (global.get ,target)))
                                  (call $expect-one-value (local.get ,(== entry-result-scratch))))))
       (define instructions
         (bridge-thunk-instructions (hash-ref functions callee #f)
                                    (λ (locals body) (bridge-thunk-result target locals body roles))))
       ;; The fixed array proves arity zero. The dummy closure's environment
       ;; load cannot trap. The copied payload consumes neither operand.
       (cond
         [instructions
          (define result-store
            (match (last instructions)
              [`(call $module-variable-make ,_)
               ;; The primitive validates its argument and returns a $ModuleVariable struct.
               `(struct.set $Boxed $v ,box (local.get ,entry-result-scratch))]
              [_ store]))
          `(block (local.set ,entry-result-scratch
                    ,(inlined-startup-call instructions args))
                  ,result-store)]
         [else form])]
      [_ form]))

  (for/list ([initializer (in-list initializers)])
    (match-define (list* 'func name parts) initializer)
    `(func ,name ,@(map bypass parts))))

;; bypass-linklet-startup-thunks : (listof datum?) (set/c symbol?) [#:binding-roles hash?] -> (listof datum?)
;;   Inline exact cell operations and capture returns at linklet startup call sites.
(define (bypass-linklet-startup-thunks lifted-functions initializer-labels
                                      #:binding-roles [roles #f]) ; Default: legacy generated names.
  (define roots (for/seteq ([label (in-set initializer-labels)]) ($ label)))
  (define functions (and (not (set-empty? roots)) (lifted-function-index lifted-functions)))

  ;; rewrite-initializer : symbol? list? -> datum?
  ;;   Rewrite calls without changing their enclosing stores or value-count checks.
  (define (rewrite-initializer name parts)
    (define needs-scratch? #f)

    ;; linklet-thunk-result : list? list? -> (or/c datum? #f)
    ;;   Recognize a quoted-symbol constructor or a checked read of a generated cell.
    (define (linklet-thunk-result locals body)
      (match body
        [`((return_call $module-variable-make (global.get ,symbol-name)))
         #:when (and (null? locals) (bridge-binding? quoted-symbol-name symbol-name))
         `(call $module-variable-make (global.get ,symbol-name))]
        [_
         (define read-result
           (checked-cell-read-result '$module-variable-ref/no-check linklet-cell-read-scratch locals body roles))
         (when read-result (set! needs-scratch? #t))
         read-result]))

    ;; capture-thunk-result : list? list? -> (or/c datum? #f)
    ;;   Recognize a wrapper whose sole operation is reading capture zero.
    (define (capture-thunk-result locals body)
      (match body
        [`((return ,(and result '(array.get $Free (local.get $free) (i32.const 0)))))
         #:when (null? locals)
         result]
        [_ #f]))

    ;; rewrite : datum? -> datum?
    ;;   Replace proven calls and share unchanged subtrees.
    (define (rewrite form)
      (match form
        [`(block (result (ref eq))
            ,(and store
                  `(global.set $closedapp-clos
                     ,(app allocation-without-probe
                       `(struct.new $Closure
                         (i32.const 0) (global.get $false) (ref.i31 (i32.const 0))
                         (global.get $the-racket-realm) (ref.func $invoke-closure)
                         (global.get ,debug-id) (ref.func ,code)
                         ,(app allocation-without-probe
                           `(array.new_fixed $Free 1 (local.get ,(? symbol?))))))))
            (call ,callee (global.get $closedapp-clos) ,(? empty-startup-args? args)))
         #:when (eq? code callee)
         (match (bridge-thunk-instructions (hash-ref functions callee #f) capture-thunk-result
                                           #:requires-free? #t)
           [(list probes ... `(array.get $Free (local.get $free) ,slot))
            #:when (if (null? probes)
                       (eq? debug-id '$false)
                       (equal? (car probes)
                               `(global.set $debug-current-procedure-name (global.get ,debug-id))))
            ;; The known empty arguments satisfy arity zero. Keep the closure
            ;; operand on the stack across the probes, as in the original call.
            `(block (result (ref eq))
               ,store
               (array.get $Free
                 (struct.get $Closure $free
                   (block (result (ref $Closure))
                     (global.get $closedapp-clos)
                     ,@(startup-args-probes args)
                     ,@probes))
                 ,slot))]
           [_ form])]
        [`(call ,callee (global.get $dummy-closure) ,(? empty-startup-args? args))
         (define instructions
           (bridge-thunk-instructions (hash-ref functions callee #f) linklet-thunk-result))
         (if instructions (inlined-startup-call instructions args) form)]
        [(cons first rest)
         (define first* (rewrite first))
         (define rest* (rewrite rest))
         (if (and (eq? first first*) (eq? rest rest*)) form (cons first* rest*))]
        [_ form]))

    (define parts* (rewrite parts))
    (cond
      [needs-scratch?
       (define-values (decls body)
         (splitf-at parts* (λ (part) (memq (car part) '(export type param result local)))))
       `(func ,name ,@decls (local ,linklet-cell-read-scratch (ref eq)) ,@body)]
      [else `(func ,name ,@parts*)]))

  (if functions
      (for/list ([function (in-list lifted-functions)])
        (match-define (list* 'func name parts) function)
        (if (set-member? roots name) (rewrite-initializer name parts) function))
      lifted-functions))

(module+ test
  (require rackunit)

  (test-case "independent checked reads preserve both checks and require binding roles"
    (define roles (hasheq '$opaque-cell 'cell))
    (define locals '((local $value (ref eq)) (local $checked (ref eq))))
    (define read-cell '(struct.get $Boxed $v (ref.cast (ref $Boxed) (global.get $opaque-cell))))
    (define fail '(then (drop (call $raise-unbound-variable-reference (global.get $symbol:cell)))))
    (define body
      `((local.set $checked ,(Undefined))
        (local.set $value ,(Undefined))
        (block (result (ref eq))
          (block
            (local.set $value
              (block (result (ref eq))
                (local.set $checked ,read-cell)
                (if (ref.eq (local.get $checked) (global.get $undefined)) ,fail)
                (local.get $checked)))
            (local.set $value (call $expect-one-value (local.get $value))))
          (return_call $module-variable-ref (local.get $value)))))
    (check-equal?
     (checked-cell-read-result '$module-variable-ref '$scratch locals body roles)
     `(call $module-variable-ref
        (call $expect-one-value
          (block (result (ref eq))
            (local.set $scratch ,read-cell)
            (if (ref.eq (local.get $scratch) (global.get $undefined)) ,fail)
            (local.get $scratch)))))
    (check-false (checked-cell-read-result '$module-variable-ref '$scratch locals body))
    (for ([invalid-roles (list (hasheq) (hasheq '$opaque-cell 'value))])
      (check-false (checked-cell-read-result '$module-variable-ref '$scratch locals body invalid-roles)))
    ;; replace : datum? datum? datum? -> datum?
    ;;   Change one instruction or operand to challenge the exact safety proof.
    (define (replace old new form)
      (cond [(equal? old form) new]
            [(pair? form) (cons (replace old new (car form)) (replace old new (cdr form)))]
            [else form]))
    (for ([rejected
           (list (replace '(local.get $checked) '(local.get $other) body)
                 (replace '(local.get $value) '(local.get $other) body)
                 (replace read-cell '(call $side-effect) body)
                 (replace '(local.set $value (call $expect-one-value (local.get $value)))
                          '(call $side-effect) body))])
      (check-false (checked-cell-read-result '$module-variable-ref '$scratch locals rejected roles)))
    (check-false (checked-cell-read-result '$module-variable-ref '$scratch
                                          (cons '(local $extra (ref eq)) locals) body roles))
    (check-false (checked-cell-read-result '$module-variable-ref/no-check '$scratch locals body roles))
    (check-false (bridge-binding? bridge-cell-name '$$webify-export-cell1$1 (hasheq) 'cell)
                 "a familiar spelling cannot replace missing separate-unit metadata"))

  ;; thunk : symbol? list? datum? -> datum?
  ;;   Build a nullary exported startup wrapper with its invocation diagnostics.
  (define (thunk label locals result)
    `(func ,($ label) (export ,(symbol->string label)) (type $ClosureCode)
       (param $clos (ref $Closure)) (param $args (ref $Args)) (result (ref eq))
       (local $free (ref $Free)) ,@locals
       (global.set $debug-current-procedure-name (global.get ,($ (string->symbol (format "symbol:~a" label)))))
       (global.set $debug-current-procedure (global.get $false))
       (call $debug-invoke-tick)
       (if (i32.eqz (i32.eq (array.len (local.get $args)) (i32.const 0)))
           (then (call $raise-arity-mismatch/proc (local.get $clos) (array.len (local.get $args)))
                 (unreachable)))
       (local.set $free (struct.get $Closure $free (local.get $clos)))
       ,result))

  (for ([debug? (in-list '(#f #t))])
    ;; allocation : symbol? exact-nonnegative-integer? datum? -> datum?
    ;;   Supply the original allocation operand for either compilation mode.
    (define (allocation type kind expression)
      (if debug?
          `(block (result (ref ,type)) (call $debug-allocation-tick (i32.const ,kind)) ,expression)
          expression))
    (define args (allocation '$Args 5 '(array.new_fixed $Args 0)))
    (define probes (if debug? (list startup-args-allocation-tick) '()))
    (define constructor
      (thunk 'label.1 '() '(return_call $module-variable-make (global.get $symbol:quoted-symbol1))))
    (define constructor-body
      `(block (result (ref eq)) ,@probes
         (global.set $debug-current-procedure-name (global.get $symbol:label.1))
         (global.set $debug-current-procedure (global.get $false))
         (call $debug-invoke-tick)
         (call $module-variable-make (global.get $symbol:quoted-symbol1))))
    (define box '(ref.cast (ref $Boxed) (global.get $$webify-export-cell1$1)))
    (define initialize
      `(func $entry-initialize1
         (block (local.set ,entry-result-scratch (call $label.1 (global.get $dummy-closure) ,args))
                (struct.set $Boxed $v ,box (call $expect-one-value (local.get ,entry-result-scratch))))))
    (check-equal?
     (bypass-bridge-startup-thunks (list initialize) (list constructor))
     `((func $entry-initialize1
         (block (local.set ,entry-result-scratch ,constructor-body)
                (struct.set $Boxed $v ,box (local.get ,entry-result-scratch))))))

    (define capture (thunk 'label.2 '() '(return (array.get $Free (local.get $free) (i32.const 0)))))
    ;; A capture read requires both the declaration and its initialization.
    (define declaration '(local $free (ref $Free)))
    (define load '(local.set $free (struct.get $Closure $free (local.get $clos))))
    (define store
      `(global.set $closedapp-clos
         ,(allocation '$Closure 4
            `(struct.new $Closure
               (i32.const 0) (global.get $false) (ref.i31 (i32.const 0))
               (global.get $the-racket-realm) (ref.func $invoke-closure)
               (global.get $symbol:label.2) (ref.func $label.2)
               ,(allocation '$Free 9 '(array.new_fixed $Free 1 (local.get $captured)))))))
    (define root
      `(func $label.0
         (call $label.1 (global.get $dummy-closure) ,args)
         (block (result (ref eq)) ,store (call $label.2 (global.get $closedapp-clos) ,args))))
    (define functions (list root constructor capture))
    (define closed (remove load (remove declaration constructor)))
    (check-equal?
     (first (bypass-linklet-startup-thunks (list root closed capture) (seteq 'label.0)))
     (first (bypass-linklet-startup-thunks functions (seteq 'label.0))))
    (for ([incomplete (list (remove declaration capture) (remove load capture)
                            (remove load (remove declaration capture)))])
      (define original (list root incomplete))
      (check-equal? (bypass-linklet-startup-thunks original (seteq 'label.0)) original))
    (check-equal?
     (bypass-linklet-startup-thunks functions (seteq 'label.0))
     `((func $label.0
         ,constructor-body
         (block (result (ref eq)) ,store
           (array.get $Free
             (struct.get $Closure $free
               (block (result (ref $Closure)) (global.get $closedapp-clos) ,@probes
                 (global.set $debug-current-procedure-name (global.get $symbol:label.2))
                 (global.set $debug-current-procedure (global.get $false))
                 (call $debug-invoke-tick)))
             (i32.const 0))))
       ,constructor ,capture))
    (check-equal? (bypass-linklet-startup-thunks functions (seteq)) functions)
    ;; A nonempty argument vector must retain the call and its arity check.
    (define wrong-arity
      `(func $label.0
         (call $label.1 (global.get $dummy-closure)
               ,(allocation '$Args 5 '(array.new_fixed $Args 1 (global.get $false))))))
    (check-equal?
     (bypass-linklet-startup-thunks (list wrong-arity constructor) (seteq 'label.0))
     (list wrong-arity constructor))))

(module+ test
  ;; without-procedure-probes : datum? -> datum?
  ;;   Model the generated uninstrumented prologue and closure debug field.
  (define (without-procedure-probes form)
    (match form
      [(cons (or `(global.set $debug-current-procedure-name ,_)
                 `(global.set $debug-current-procedure ,_)
                 '(call $debug-invoke-tick)) rest)
       (without-procedure-probes rest)]
      [`(global.get ,(? (lambda (name)
                         (and (symbol? name)
                              (regexp-match? #rx"^\\$symbol:label[.]" (symbol->string name))))))
       '(global.get $false)]
      [(cons first rest) (cons (without-procedure-probes first) (without-procedure-probes rest))]
      [_ form]))
  (for ([allocation? '(#f #t)])
    (define args
      (if allocation?
          `(block (result (ref $Args)) ,startup-args-allocation-tick (array.new_fixed $Args 0))
          '(array.new_fixed $Args 0)))
    (define constructor
      (without-procedure-probes
       (thunk 'label.1 '() '(return_call $module-variable-make (global.get $symbol:quoted-symbol1)))))
    (define capture
      (without-procedure-probes
       (thunk 'label.2 '() '(return (array.get $Free (local.get $free) (i32.const 0))))))
    (define store
      '(global.set $closedapp-clos
         (struct.new $Closure (i32.const 0) (global.get $false) (ref.i31 (i32.const 0))
           (global.get $the-racket-realm) (ref.func $invoke-closure)
           (global.get $false) (ref.func $label.2)
           (array.new_fixed $Free 1 (local.get $captured)))))
    (define root
      `(func $label.0
         (call $label.1 (global.get $dummy-closure) ,args)
         (block (result (ref eq)) ,store (call $label.2 (global.get $closedapp-clos) ,args))))
    (define rewritten
      (bypass-linklet-startup-thunks (list root constructor capture) (seteq 'label.0)))
    (check-equal?
     (first rewritten)
     `(func $label.0
        (block (result (ref eq)) ,@(startup-args-probes args)
          (call $module-variable-make (global.get $symbol:quoted-symbol1)))
        (block (result (ref eq)) ,store
          (array.get $Free
            (struct.get $Closure $free
              (block (result (ref $Closure)) (global.get $closedapp-clos) ,@(startup-args-probes args)))
            (i32.const 0)))))))

(module+ test
  (for* ([allocation? '(#f #t)] [procedure? '(#f #t)])
    (test-case (format "literal constructor proofs and probes: ~a ~a" allocation? procedure?)
      (define args
        (if allocation?
            `(block (result (ref $Args)) ,startup-args-allocation-tick (array.new_fixed $Args 0))
            '(array.new_fixed $Args 0)))
      (define head '(ref.i31 (i32.const 12)))
      (define tail '(struct.get $Boxed $v (ref.cast (ref $Boxed) (global.get $earlier))))
      (define constructor
        ((if procedure? values without-procedure-probes)
         (thunk 'pair-helper '() `(return_call $cons ,head ,tail))))
      (define store
        '(struct.set $Boxed $v (ref.cast (ref $Boxed) (global.get $literal))
           (call $expect-one-value (local.get $result-temp))))
      (define initializer
        (top-level-initializer
         `(block (local.set $result-temp (call $pair-helper (global.get $dummy-closure) ,args)) ,store)
         '(($result-temp (ref eq) (global.get $undefined)))))
      (define targets (seteq '$literal))
      (define result (car (bypass-literal-startup-thunks (list initializer) (list constructor) targets)))
      (check-equal? (top-level-initializer-locals result) (top-level-initializer-locals initializer))
      (check-equal?
       (top-level-initializer-body result)
       `(block
          (local.set $result-temp
            (block (result (ref eq))
              ,@(startup-args-probes args)
              ,@(if procedure?
                    '((global.set $debug-current-procedure-name (global.get $symbol:pair-helper))
                      (global.set $debug-current-procedure (global.get $false))
                      (call $debug-invoke-tick))
                    '())
              (call $cons ,head ,tail)))
          ,store))
      (check-equal? (bypass-literal-startup-thunks (list initializer) (list constructor) (seteq))
                    (list initializer) "source provenance is required")
      (for ([payload (in-list
                      (list `(return_call $cons (local.get $free) ,tail)
                            `(return_call $cons (call $side-effect) ,tail)
                            `(return_call $other-constructor ,head ,tail)
                            `(return (block (result (ref eq))
                                       (call $side-effect) (call $cons ,head ,tail)))))])
        (define rejected (thunk 'pair-helper '() payload))
        (check-equal? (bypass-literal-startup-thunks (list initializer) (list rejected) targets)
                      (list initializer)))
      (define nonempty-args
        (top-level-initializer
         `(block (local.set $result-temp
                   (call $pair-helper (global.get $dummy-closure)
                         (array.new_fixed $Args 1 (global.get $false)))) ,store)
         (top-level-initializer-locals initializer)))
      (check-equal? (bypass-literal-startup-thunks (list nonempty-args) (list constructor) targets)
                    (list nonempty-args) "arity failures must remain observable"))))
