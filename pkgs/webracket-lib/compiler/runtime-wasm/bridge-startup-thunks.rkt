#lang racket/base

(provide bypass-bridge-startup-thunks)

(require racket/match
         (only-in "initializer-batches.rkt" entry-result-scratch)
         (only-in "../private/wasm-utils.rkt" Undefined))

(define bridge-cell-name  #rx"^\\$\\$webify-export-cell[0-9]+\\$[0-9]+$")
(define bridge-value-name #rx"^\\$\\$webify-export-value[0-9]+\\$[0-9]+$")

;; bridge-binding? : regexp? datum? -> boolean?
;;   Recognize a generated bridge global of the requested kind.
(define (bridge-binding? pattern name)
  (and (symbol? name) (regexp-match? pattern (symbol->string name))))

;; bridge-thunk-result : symbol? list? list? -> (or/c datum? #f)
;;   Lower the exact bridge payload to an expression that leaves a result on the stack.
(define (bridge-thunk-result target locals body)
  (match body
    [`((return_call $module-variable-make ,(and name `(global.get ,_))))
     #:when (and (null? locals) (bridge-binding? bridge-cell-name target))
     `(call $module-variable-make ,name)]
    [`((local.set ,prefill-tmp ,(== (Undefined)))
       (return_call $module-variable-ref
         (block (result (ref eq))
           (local.set ,tmp ,(and read-cell
                                 `(struct.get $Boxed $v (ref.cast (ref $Boxed) (global.get ,cell)))))
           (if (ref.eq (local.get ,check-tmp) (global.get $undefined))
               ,(and fail `(then (drop (call $raise-unbound-variable-reference (global.get ,_))))))
           (local.get ,read-tmp))))
     #:when (and (equal? locals `((local ,tmp (ref eq))))
                 (eq? tmp prefill-tmp) (eq? tmp check-tmp) (eq? tmp read-tmp)
                 (bridge-binding? bridge-value-name target)
                 (bridge-binding? bridge-cell-name cell))
     ;; The enclosing assignment stores its result only after this read finishes.
     `(call $module-variable-ref
        (block (result (ref eq))
          (local.set ,entry-result-scratch ,read-cell)
          (if (ref.eq (local.get ,entry-result-scratch) (global.get $undefined)) ,fail)
          (local.get ,entry-result-scratch)))]
    [`((return ,(and value
                    `(struct.get $Boxed $v (ref.cast (ref $Boxed) (global.get ,source))))))
     #:when (and (null? locals) (bridge-binding? bridge-value-name source))
     value]
    [_ #f]))

;; bridge-thunk-instructions : symbol? datum? -> (or/c list? #f)
;;   Recognize the exported nullary entry point and retain its debug instructions.
(define (bridge-thunk-instructions target thunk)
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
     (define result (bridge-thunk-result target locals body))
     (and result (list set-name set-procedure tick result))]
    [_ #f]))

;; bypass-bridge-startup-thunks : (listof datum?) (listof datum?) -> (listof datum?)
;;   Bypass proven bridge calls in the entry helpers while leaving lifted functions intact.
(define (bypass-bridge-startup-thunks initializers lifted-functions)
  (define functions
    (for/hasheq ([function (in-list lifted-functions)])
      (match-define (list* 'func name _) function)
      (values name function)))

  ;; bypass : datum? -> datum?
  ;;   Keep the argument allocation and boxed result check around the inlined payload.
  (define (bypass form)
    (match form
      [`(block
         (local.set ,(== entry-result-scratch)
           (call ,callee (global.get $dummy-closure)
                 ,(and args '(block (result (ref $Args))
                               (call $debug-allocation-tick (i32.const 5))
                               (array.new_fixed $Args 0)))))
         ,(and store `(struct.set $Boxed $v (ref.cast (ref $Boxed) (global.get ,target))
                                  (call $expect-one-value (local.get ,(== entry-result-scratch))))))
       (define instructions (bridge-thunk-instructions target (hash-ref functions callee #f)))
       ;; The fixed array proves arity zero. The non-null dummy closure's
       ;; environment load cannot trap, and the recognized payload never reads it.
       (if instructions
           `(block (local.set ,entry-result-scratch
                     (block (result (ref eq)) (drop ,args) ,@instructions))
                   ,store)
           form)]
      [_ form]))

  (for/list ([initializer (in-list initializers)])
    (match-define (list* 'func name parts) initializer)
    `(func ,name ,@(map bypass parts))))
