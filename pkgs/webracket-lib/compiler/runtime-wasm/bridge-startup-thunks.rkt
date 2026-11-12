;;; Inline proven calls to module-bridge wrappers during program startup.
;;; This saves wrapper compilation and call setup while keeping their Wasm
;;; exports and the original debug probes. For example, an entry helper can
;;; call $module-variable-make directly and store the resulting cell in its
;;; boxed binding. The constructor still checks that its argument is a symbol.
;;; A linklet initializer can also read the sole capture from a closure
;;; it just allocated and stored in $closedapp-clos.

#lang racket/base

(provide bypass-bridge-startup-thunks
         bypass-linklet-startup-thunks)

(require racket/list
         racket/match
         racket/set
         (only-in "initializer-batches.rkt" entry-result-scratch)
         (only-in "../private/wasm-utils.rkt" $ Undefined))

(define bridge-cell-name  #rx"^\\$\\$webify-export-cell[0-9]+\\$[0-9]+$")
(define bridge-value-name #rx"^\\$\\$webify-export-value[0-9]+\\$[0-9]+$")
(define quoted-symbol-name #rx"^\\$symbol:quoted-symbol[0-9]+$")
(define linklet-cell-read-scratch '$linklet-cell-read-scratch)
(define startup-args-allocation-tick '(call $debug-allocation-tick (i32.const 5)))
(define empty-startup-args
  `(block (result (ref $Args))
          ,startup-args-allocation-tick
          (array.new_fixed $Args 0)))

;; bridge-binding? : regexp? datum? -> boolean?
;;   Recognize a generated bridge global of the requested kind.
(define (bridge-binding? pattern name)
  (and (symbol? name) (regexp-match? pattern (symbol->string name))))

;; checked-cell-read-result : symbol? symbol? list? list? -> (or/c datum? #f)
;;   Copy a checked cell read into the caller's scratch and keep its runtime primitive.
(define (checked-cell-read-result primitive scratch locals body)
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
                 (bridge-binding? bridge-cell-name cell))
     `(call ,primitive
        (block (result (ref eq))
          (local.set ,scratch ,read-cell)
          (if (ref.eq (local.get ,scratch) (global.get $undefined)) ,fail)
          (local.get ,scratch)))]
    [_ #f]))

;; bridge-thunk-result : symbol? list? list? -> (or/c datum? #f)
;;   Lower the exact entry-helper bridge payload to an expression with a result.
(define (bridge-thunk-result target locals body)
  (match body
    [`((return_call $module-variable-make ,(and name `(global.get ,_))))
     #:when (and (null? locals) (bridge-binding? bridge-cell-name target))
     `(call $module-variable-make ,name)]
    [`((return ,(and value
                    `(struct.get $Boxed $v (ref.cast (ref $Boxed) (global.get ,source))))))
     #:when (and (null? locals) (bridge-binding? bridge-value-name source))
     value]
    [_
     ;; The enclosing assignment stores its result only after this read finishes.
     (and (bridge-binding? bridge-value-name target)
          (checked-cell-read-result '$module-variable-ref entry-result-scratch locals body))]))

;; bridge-thunk-instructions : datum? (list? list? -> (or/c datum? #f)) -> (or/c list? #f)
;;   Recognize the exported nullary entry point and retain its debug instructions.
(define (bridge-thunk-instructions thunk lower-result)
  (match thunk
    [`(func ,name (export ,(? string? exported-name)) (type $ClosureCode)
            (param $clos (ref $Closure)) (param $args (ref $Args)) (result (ref eq))
            (local $free (ref $Free)) ,locals ...
            ,(and set-name `(global.set $debug-current-procedure-name (global.get ,debug-id)))
            ,(and set-procedure '(global.set $debug-current-procedure (global.get $false)))
            ,(and tick '(call $debug-invoke-tick))
            (if (i32.eqz (i32.eq (array.len (local.get $args)) (i32.const 0)))
                (then (call $raise-arity-mismatch/proc (local.get $clos) (array.len (local.get $args)))
                      (unreachable)))
            (local.set $free (struct.get $Closure $free (local.get $clos)))
            ,body ...)
     #:when (and (eq? name (string->symbol (string-append "$" exported-name)))
                 (eq? debug-id (string->symbol (string-append "$symbol:" exported-name))))
     (define result (lower-result locals body))
     (and result (list set-name set-procedure tick result))]
    [_ #f]))

;; lifted-function-index : (listof datum?) -> hash?
;;   Index the original lifted Wasm functions by their names.
(define (lifted-function-index lifted-functions)
  (for/hasheq ([function (in-list lifted-functions)])
    (match-define (list* 'func name _) function)
    (values name function)))

;; inlined-startup-call : list? -> datum?
;;   Count the logical argument allocation before the copied debug probes and payload.
(define (inlined-startup-call instructions)
  `(block (result (ref eq)) ,startup-args-allocation-tick ,@instructions))

;; bypass-bridge-startup-thunks : (listof datum?) (listof datum?) -> (listof datum?)
;;   Bypass proven bridge calls in the entry helpers while leaving lifted functions intact.
(define (bypass-bridge-startup-thunks initializers lifted-functions)
  (define functions (lifted-function-index lifted-functions))

  ;; bypass : datum? -> datum?
  ;;   Keep the allocation probe and store, and check results that may be value bundles.
  (define (bypass form)
    (match form
      [`(block
         (local.set ,(== entry-result-scratch)
           (call ,callee (global.get $dummy-closure) ,(== empty-startup-args)))
         ,(and store `(struct.set $Boxed $v ,(and box `(ref.cast (ref $Boxed) (global.get ,target)))
                                  (call $expect-one-value (local.get ,(== entry-result-scratch))))))
       (define instructions
         (bridge-thunk-instructions (hash-ref functions callee #f)
                                    (λ (locals body) (bridge-thunk-result target locals body))))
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
                    ,(inlined-startup-call instructions))
                  ,result-store)]
         [else form])]
      [_ form]))

  (for/list ([initializer (in-list initializers)])
    (match-define (list* 'func name parts) initializer)
    `(func ,name ,@(map bypass parts))))

;; bypass-linklet-startup-thunks : (listof datum?) (set/c symbol?) -> (listof datum?)
;;   Inline exact cell operations and capture returns at linklet startup call sites.
(define (bypass-linklet-startup-thunks lifted-functions initializer-labels)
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
           (checked-cell-read-result '$module-variable-ref/no-check linklet-cell-read-scratch locals body))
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
                     (block (result (ref $Closure))
                       (call $debug-allocation-tick (i32.const 4))
                       (struct.new $Closure
                         (i32.const 0) (global.get $false) (ref.i31 (i32.const 0))
                         (global.get $the-racket-realm) (ref.func $invoke-closure)
                         (global.get ,debug-id) (ref.func ,code)
                         (block (result (ref $Free))
                           (call $debug-allocation-tick (i32.const 9))
                           (array.new_fixed $Free 1 (local.get ,(? symbol?))))))))
            (call ,callee (global.get $closedapp-clos) ,(== empty-startup-args)))
         #:when (eq? code callee)
         (match (bridge-thunk-instructions (hash-ref functions callee #f) capture-thunk-result)
           [(list (and set-name `(global.set $debug-current-procedure-name (global.get ,(== debug-id))))
                  set-procedure tick `(array.get $Free (local.get $free) ,slot))
            ;; The known empty arguments satisfy arity zero. Keep the closure
            ;; operand on the stack across the probes, as in the original call.
            `(block (result (ref eq))
               ,store
               (array.get $Free
                 (struct.get $Closure $free
                   (block (result (ref $Closure))
                     (global.get $closedapp-clos)
                     ,startup-args-allocation-tick
                     ,set-name
                     ,set-procedure
                     ,tick))
                 ,slot))]
           [_ form])]
        [`(call ,callee (global.get $dummy-closure) ,(== empty-startup-args))
         (define instructions
           (bridge-thunk-instructions (hash-ref functions callee #f) linklet-thunk-result))
         (if instructions (inlined-startup-call instructions) form)]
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
