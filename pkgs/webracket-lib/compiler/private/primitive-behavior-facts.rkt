#lang racket/base

(provide reviewed-primitive-behavior-clauses)

;; Each group supplies the same behavior clauses for the listed bindings.
;; A bracketed name also lists its reviewed optimizer approvals.
(define reviewed-primitive-behavior-clauses
  `(,@(for*/list ([group (in-list '([(single-result boolean-result repeatable-predicate discard)
                                    [regexp? portable host-regexp?]
                                    [pregexp? portable host-pregexp?]
                                    [byte-regexp? portable host-byte-regexp?]
                                    [byte-pregexp? portable host-byte-pregexp?]
                                    [flvector? portable host-flvector?]
                                    [bytes-converter? portable host-bytes-converter?]
                                    [continuation-mark-key? portable host-continuation-mark-key?]
                                    [continuation-mark-set? portable host-continuation-mark-set?]
                                    [continuation-prompt-tag? portable host-continuation-prompt-tag?]
                                    [thread? portable host-thread?]]
                                   [()
                                    [$stencil-vector? target wr-any-stencil-vector?]
                                    [$system-stencil-vector? target wr-system-stencil-vector?]
                                    [stencil-vector? target wr-stencil-vector?]]))]
                 [entry (in-list (cdr group))])
        (define name (car entry))
        `[((,name fold ,@(car group)))
          [signatures [([v any]) -> (values boolean)]]
          [effects none] [allocation none] [raises checks-only] [termination guaranteed]
          [lowering ,name] [fold ,(cdr entry)]])

    [(boxed?
      cons?
      [environment-variables? single-result boolean-result repeatable-predicate discard]
      [ephemeron? single-result boolean-result repeatable-predicate discard]
      external?
      [hash-placeholder? single-result boolean-result repeatable-predicate discard]
      [impersonator-property? single-result boolean-result repeatable-predicate discard]
      [instance? single-result boolean-result repeatable-predicate discard]
      linklet-bundle?
      linklet-directory?
      linklet?
      module-path-index?
      module-variable-reference?
      module-variable?
      [mpair? single-result boolean-result repeatable-predicate discard]
      [placeholder? single-result boolean-result repeatable-predicate discard]
      resolved-module-path?
      [struct? single-result boolean-result repeatable-predicate discard]
      [unquoted-printing-string? single-result boolean-result repeatable-predicate discard]
      [variable-reference? single-result boolean-result repeatable-predicate discard]
      weak-box?)
     [signatures [([v any]) -> (values boolean)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [(false? [inspector? single-result boolean-result repeatable-predicate discard] empty?)
     [signatures [([v any]) -> (values boolean)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    ,@(for/list ([name (in-list '(chaperone? continuation? fxvector? subprocess?))])
        `[((,name single-result fold))
          [signatures [([v any]) -> (values false)]]
          [effects none] [allocation none] [raises checks-only] [termination guaranteed]
          [lowering ,name] [fold (target wr-false-on-quoted-datum)]])

    [(compiled-expression? compiled-module-expression?
      impersonator? internal-definition-context? liberal-define-context?
      procedure-impersonator*? readtable? rename-transformer? set!-transformer?
      special-comment? primitive-lookup webracket-impersonator-property-predicate)
     [signatures [([v any]) -> (values false)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [(syntax-transforming? [system-big-endian? single-result])
     [signatures [() -> (values false)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [(primitive-in-category?)
     [signatures [([name any] [category any]) -> (values false)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [([mcons single-result])
     [signatures [([head any] [tail any]) -> (values mpair)]]
     [effects none] [allocation (fresh mutable)] [raises checks-only] [termination guaranteed]]

    [([mcar single-result] [mcdr single-result])
     [signatures [([p mpair]) -> (values any)]]
     [effects (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [([set-mcar! single-result] [set-mcdr! single-result])
     [signatures [([p mpair] [v any]) -> (values void)]]
     [effects (write heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [(webify-try-short-decimal)
     [signatures [([in any]) -> (values (or flonum false))]]
     [effects (read heap) (read ports) (write ports)] [allocation may] [raises may] [termination guaranteed]]

    [(webify-make-parameter)
     [signatures [([initial any] [guard any] [name symbol] [realm symbol]) -> (values procedure)]]
     [effects (read heap)] [allocation (fresh mutable)] [raises checks-only] [termination guaranteed]]

    ;; Assignment conversion passes a single operand to each constructor
    ;; and write. Reading the cell returns that value, including any
    ;; letrec placeholder. Initialization guards still run separately.
    [([boxed single-result])
     [signatures [([v any]) -> (values boxed)]]
     [effects none] [allocation (fresh mutable)] [raises checks-only] [termination guaranteed]]

    [([unboxed single-result])
     [signatures [([b boxed]) -> (values any)]]
     [effects (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [(initialize-boxed! set-boxed!)
     [signatures [([b boxed] [v any]) -> (values void)]]
     [effects (write heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [([unbox* single-result])
     [signatures [([b box]) -> (values any)]]
     [effects (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [([set-box*! single-result])
     [signatures [([b mutable-box] [v any]) -> (values void)]]
     [effects (write heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [([make-placeholder single-result])
     [signatures [([v any]) -> (values placeholder)]]
     [effects none] [allocation (fresh mutable)] [raises checks-only] [termination guaranteed]]

    [([placeholder-get single-result])
     [signatures [([p placeholder]) -> (values any)]]
     [effects (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [([placeholder-set! single-result])
     [signatures [([p placeholder] [v any]) -> (values void)]]
     [effects (write heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [(check-mlist)
     [signatures [([v (or mpair (literal ()))]) -> (values void)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [(check-vector)
     [signatures [([v vector]) -> (values void)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [(check-string)
     [signatures [([v string]) -> (values void)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [(make-void)
     [signatures [() -> (values void)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [([void single-result])
     [signatures [(#:rest [args any]) -> (values void)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [([current-inspector single-result] [current-code-inspector single-result])
     [signatures [() -> (values false)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [(compiled-position->primitive primitive->compiled-position linklet-cross-machine-type)
     [signatures [([v any]) -> (values false)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [(read-linklet-bundle-hash)
     [signatures [([in any] [cross-machine any]) -> (values false)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [(write-linklet-bundle-hash)
     [signatures [([bundle any] [out any]) -> (values void)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [(instance-describe-variable!)
     [signatures [([inst any] [sym any] [description any]) -> (values void)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [(eval-linklet reparameterize)
     [signatures [([v any]) -> (values any)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [(linklet-add-target-machine-info xor)
     [signatures [([first any] [second any]) -> (values any)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [([make-inspector single-result-or-nonreturn])
     [wasm-call pad-missing #:arity-error runtime]
     [signatures [() -> (values false)]
                 [([parent false]) -> (values false)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]
     [notes "The lightweight inspector model uses #f for the current inspector and accepts it as the parent."]]

    [([inspector-superior? single-result])
     [signatures [([inspector false] [other false]) -> (values (literal #t))]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [([current-thread single-result])
     [signatures [() -> (values thread)]]
     [effects (read runtime-state)] [allocation none] [raises checks-only] [termination guaranteed]]

    [([thread-dead? single-result])
     [signatures [([t thread]) -> (values false)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [([thread-running? single-result])
     [signatures [([t thread]) -> (values (literal #t))]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [(linklet-virtual-machine-bytes)
     [signatures [() -> (values bytes)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [(syntax-local-phase-level)
     [signatures [() -> (values (literal 0))]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [([stencil-vector-mask-width fold])
     [signatures [() -> (values (literal 26))]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]
     [lowering stencil-vector-mask-width] [fold (target wr-stencil-vector-mask-width)]]

    [([system-path-convention-type single-result])
     [signatures [() -> (values symbol)]]
     [effects (read runtime-state)] [allocation none] [raises checks-only] [termination guaranteed]]

    [([version single-result])
     [signatures [() -> (values string)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [(make-empty-hash make-empty-hashalw make-empty-hasheq make-empty-hasheqv)
     [signatures [() -> (values mutable-hash)]]
     [effects none] [allocation (fresh mutable)] [raises checks-only] [termination guaranteed]]

    [(make-weak-box)
     [signatures [([v any]) -> (values weak-box)]]
     [effects none] [allocation may] [raises checks-only] [termination guaranteed]]

    [(weak-box-value)
     [wasm-call pad-missing]
     [signatures [([b weak-box]) -> (values any)]
                 [([b weak-box] [failure any]) -> (values any)]]
     [effects (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [([make-ephemeron single-result])
     [signatures [([key any] [v any]) -> (values ephemeron)]]
     [effects none] [allocation may] [raises checks-only] [termination guaranteed]]

    [([ephemeron-value single-result])
     [wasm-call pad-missing]
     [signatures [([e ephemeron]) -> (values any)]
                 [([e ephemeron] [failure any]) -> (values any)]
                 [([e ephemeron] [failure any] [retain any]) -> (values any)]]
     [effects (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [(unsafe-make-uninterruptible-lock)
     [signatures [() -> (values uninterruptible-lock)]]
     [effects none] [allocation may] [raises checks-only] [termination guaranteed]]

    [(unsafe-uninterruptible-lock-acquire unsafe-uninterruptible-lock-release)
     [signatures [([lock uninterruptible-lock]) -> (values void)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [([unsafe-root-continuation-prompt-tag single-result])
     [signatures [() -> (values continuation-prompt-tag)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [([make-continuation-mark-key single-result])
     [wasm-call pad-missing]
     [signatures [() -> (values continuation-mark-key)]
                 [([name any]) -> (values continuation-mark-key)]]
     [effects none] [allocation may] [raises checks-only] [termination guaranteed]]

    [(current-continuation-marks)
     [wasm-call pad-missing]
     [signatures [() -> (values continuation-mark-set)]
                 [([tag continuation-prompt-tag]) -> (values continuation-mark-set)]]
     [effects none] [allocation may] [raises checks-only] [termination guaranteed]]

    [([unquoted-printing-string single-result])
     [signatures [([s string]) -> (values unquoted-printing-string)]]
     [effects none] [allocation may] [raises checks-only] [termination guaranteed]]

    [([unquoted-printing-string-value single-result])
     [signatures [([wrapper unquoted-printing-string]) -> (values string)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [([list? single-result])
     [signatures [([v any]) -> (values boolean)]]
     [effects (read heap)] [allocation none] [raises checks-only]
     [notes "The cdr walk terminates on finite chains. The loop has no cycle check."]]

    [([box-cas! single-result] [unsafe-box*-cas! single-result])
     [signatures [([b mutable-box] [old any] [new any]) -> (values boolean)]]
     [effects (read heap) (write heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [([unsafe-car single-result] [unsafe-cdr single-result])
     [signatures [([p pair]) -> (values any)]]
     [effects (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [([unsafe-vector-length single-result] unsafe-vector*-length)
     [signatures [([v vector]) -> (values exact-nonnegative-integer)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [([unsafe-string-length single-result])
     [signatures [([s string]) -> (values exact-nonnegative-integer)]]
     [effects (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [(unsafe-bytes-length)
     [signatures [([b bytes]) -> (values exact-nonnegative-integer)]]
     [effects (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [([unsafe-vector-ref single-result] [unsafe-vector*-ref single-result])
     [signatures [([v vector] [i exact-nonnegative-integer]) -> (values any)
                  [requires (vector-index-in-range v i)]]]
     [effects (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [([unsafe-vector-set! single-result] unsafe-vector*-set!)
     [signatures [([v vector] [i exact-nonnegative-integer] [x any]) -> (values void)
                  [requires (vector-index-in-range v i)]]]
     [effects (write heap)] [allocation none] [raises checks-only] [termination guaranteed]
     [notes "The core entry point writes the underlying array directly."]]

    [(unsafe-bytes-ref)
     [signatures [([b bytes] [i exact-nonnegative-integer]) -> (values byte)
                  [requires (bytes-index-in-range b i)]]]
     [effects (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [(unsafe-bytes-set!)
     [signatures [([b bytes] [i exact-nonnegative-integer] [x byte]) -> (values void)
                  [requires (bytes-index-in-range b i)]]]
     [effects (read heap) (write heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [([flvector-length single-result] [unsafe-flvector-length single-result])
     [signatures [([v flvector]) -> (values exact-nonnegative-integer)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [([flvector-ref single-result] [unsafe-flvector-ref single-result])
     [signatures [([v flvector] [i exact-nonnegative-integer]) -> (values flonum)
                  [requires (flvector-index-in-range v i)]]]
     [effects (read heap)] [allocation may] [raises checks-only] [termination guaranteed]]

    [([flvector-set! single-result] [unsafe-flvector-set! single-result])
     [signatures [([v flvector] [i exact-nonnegative-integer] [x flonum]) -> (values void)
                  [requires (flvector-index-in-range v i)]]]
     [effects (write heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [([flvector single-result])
     [signatures [(#:rest [elements flonum]) -> (values flvector)]]
     [effects none] [allocation (fresh mutable)] [raises checks-only] [termination guaranteed]]

    [([make-flvector single-result])
     [wasm-call pad-missing]
     [signatures [([n exact-nonnegative-integer]) -> (values flvector)
                  [requires (target-vector-length-valid n)]]
                 [([n exact-nonnegative-integer] [fill flonum]) -> (values flvector)
                  [requires (target-vector-length-valid n)]]]
     [effects none] [allocation (fresh mutable)] [raises checks-only] [termination guaranteed]]

    [([fxpopcount single-result]
      [fxpopcount16 single-result]
      [fxpopcount32 single-result]
      [unsafe-fxpopcount single-result]
      [unsafe-fxpopcount16 single-result]
      [unsafe-fxpopcount32 single-result])
     [signatures [([x fixnum]) -> (values exact-nonnegative-integer)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [([unsafe-fxabs single-result] [unsafe-fxnot single-result])
     [signatures [([x fixnum]) -> (values fixnum)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [([fx+/wraparound single-result]
      [fx*/wraparound single-result]
      [fxlshift/wraparound single-result]
      [fxrshift/logical single-result]
      [unsafe-fx+/wraparound single-result]
      [unsafe-fx*/wraparound single-result]
      unsafe-fxlshift
      unsafe-fxlshift/wraparound
      unsafe-fxrshift
      unsafe-fxrshift/logical)
     [signatures [([x fixnum] [y fixnum]) -> (values fixnum)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [([fx-/wraparound single-result] [unsafe-fx-/wraparound single-result])
     [signatures [([x fixnum]) -> (values fixnum)]
                 [([x fixnum] [y fixnum]) -> (values fixnum)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [([unsafe-fxmodulo single-result]
      [unsafe-fxquotient single-result]
      [unsafe-fxremainder single-result])
     [signatures [([x fixnum] [y fixnum]) -> (values fixnum) [requires (nonzero y)]]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [([unsafe-fx+ single-result] [unsafe-fx* single-result])
     [signatures [(#:rest [args fixnum]) -> (values fixnum)]]
     [effects none] [allocation may] [raises checks-only] [termination guaranteed]]

    [([unsafe-flabs single-result]
      unsafe-flceiling
      unsafe-flfloor
      [unsafe-flround single-result]
      [unsafe-flsingle single-result]
      unsafe-fltruncate)
     [signatures [([x flonum]) -> (values flonum)]]
     [effects none] [allocation may] [raises checks-only] [termination guaranteed]]

    [([unsafe-flmax single-result] [unsafe-flmin single-result])
     [signatures [([x flonum] #:rest [rest flonum]) -> (values flonum)]]
     [effects none] [allocation may] [raises checks-only] [termination guaranteed]]

    [(module-variable-make)
     [signatures [([name symbol]) -> (values module-variable)]]
     [effects none] [allocation (fresh mutable)] [raises checks-only] [termination guaranteed]]

    [(module-variable-name)
     [signatures [([cell module-variable]) -> (values symbol)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [(module-variable-constance)
     [signatures [([cell module-variable]) -> (values any)]]
     [effects (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [(module-variable-initialized?)
     [signatures [([cell module-variable]) -> (values boolean)]]
     [effects (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [(module-variable-ref module-variable-ref/no-check)
     [signatures [([cell module-variable]) -> (values any)
                  [requires (initialized-module-variable cell)]]]
     [effects (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [(module-variable-set!)
     [signatures [([cell module-variable] [v any]) -> (values void)]]
     [effects (write heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [(module-variable-set!/check-undefined!)
     [signatures [([cell module-variable] [v any]) -> (values void)
                  [requires (initialized-module-variable cell)]]]
     [effects (read heap) (write heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [(module-variable-define!)
     [signatures [([cell module-variable] [v any] [constance any]) -> (values void)]]
     [effects (write heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [(module-variables-define-consistent!)
     [signatures [([cells vector] [values-vector vector]) -> (values void)
                  [requires (module-variable-vector cells) (same-vector-length cells values-vector)]]]
     [effects (read heap) (write heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [(module-variable-reference)
     [signatures [([instance any] [cell module-variable]) -> (values module-variable-reference)]]
     [effects none] [allocation may] [raises checks-only] [termination guaranteed]]

    [(module-variable-reference-instance)
     [signatures [([reference module-variable-reference]) -> (values any)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [(module-variable-reference-variable)
     [signatures [([reference module-variable-reference]) -> (values module-variable)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [(module-path-index-join)
     [wasm-call pad-missing]
     [signatures [([path (or module-path false)] [base (or module-path-index resolved-module-path false)])
                  -> (values module-path-index)]
                 [([path (or module-path false)] [base (or module-path-index resolved-module-path false)]
                   [submodule (or nonempty-list false)]) -> (values module-path-index)]]
     [effects (read heap)] [allocation may] [raises may] [termination guaranteed]
     [notes "The path and base checks also constrain when a submodule path can be supplied."]]

    [(module-path-index-resolve)
     [wasm-call pad-missing #:arity-error runtime]
     [signatures [([mpi module-path-index]) -> (values resolved-module-path)]
                 [([mpi module-path-index] [load? any]) -> (values resolved-module-path)]
                 [([mpi module-path-index] [load? any] [src any]) -> (values resolved-module-path)]]
     [effects (read heap) (write heap)] [allocation may] [raises may] [termination guaranteed]]

    [([module-path-index-split refuse-single-result])
     [signatures [([mpi module-path-index]) -> (values any any)]]
     [effects none] [allocation may] [raises checks-only] [termination guaranteed]]

    [(module-path-index-submodule)
     [signatures [([mpi module-path-index]) -> (values (or false nonempty-list))]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [(resolved-module-path-name)
     [signatures [([path resolved-module-path]) -> (values any)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [([instance-name single-result] [instance-data single-result])
     [signatures [([inst instance]) -> (values any)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [([make-instance single-result])
     [signatures [([name any]) -> (values instance)]
                 [([name any] [data any]) -> (values instance)]
                 [([name any] [data any] [mode (or false (literal constant) (literal consistent))]
                   #:rest [bindings any]) -> (values instance) [requires (even-key-value-count bindings)]]]
     [effects none] [allocation (fresh mutable)] [raises may] [termination guaranteed]]

    [([instance-variable-names single-result])
     [signatures [([inst instance]) -> (values list)]]
     [effects (read heap)] [allocation may] [raises checks-only] [termination guaranteed]]

    [(instance-variable-box)
     [signatures [([inst instance] [key symbol] [create? any]) -> (values mutable-box)]]
     [effects (read heap) (write heap)] [allocation may] [raises may]]

    [([instance-unset-variable! single-result])
     [signatures [([inst instance] [key symbol]) -> (values void)]]
     [effects (read heap) (write heap)] [allocation may] [raises may]]

    [([instance-set-variable-value! single-result])
     [signatures [([inst instance] [key symbol] [v any]) -> (values void)]
                 [([inst instance] [key symbol] [v any] [constant? any]) -> (values void)]]
     [effects (read heap) (write heap)] [allocation may] [raises may]]

    [(instance-variable-value)
     [signatures [([inst instance] [key symbol]) -> (values any)]
                 [([inst instance] [key symbol] [failure any]) -> unknown
                  [effects (read heap) (invoke failure)] [termination may-diverge]]]
     [allocation may] [raises may]
     [notes "The supplied failure procedure can return any number of values."]]

    [(linklet-name)
     [signatures [([l linklet]) -> (values (or symbol false))]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [(linklet-import-variables linklet-export-variables)
     [signatures [([l linklet]) -> (values list)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [(linklet-summarize-target-machine-info)
     [signatures [([l any]) -> (values mutable-hash)]]
     [effects none] [allocation (fresh mutable)] [raises checks-only] [termination guaranteed]]

    [(linklet-body-reserved-symbol?)
     [signatures [([v symbol]) -> (values false)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [(linklet-bundle->hash)
     [signatures [([b linklet-bundle]) -> (values mutable-hash)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [(linklet-directory->hash)
     [signatures [([d linklet-directory]) -> (values mutable-hash)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [(hash->linklet-bundle)
     [signatures [([ht mutable-hash]) -> (values linklet-bundle)]]
     [effects (read heap)] [allocation may] [raises may] [termination guaranteed]]

    [(hash->linklet-directory)
     [signatures [([ht mutable-hash]) -> (values linklet-directory)]]
     [effects (read heap)] [allocation may] [raises may] [termination guaranteed]]

    [(make-compiled-linklet)
     [signatures [([name (or symbol false)] [imports list] [exports list] [proc procedure]) -> (values linklet)]]
     [effects (read heap)] [allocation may] [raises may]
     [notes "Validation traverses the nested import lists and checks for duplicate exports."]]

    [(recompile-linklet)
     [wasm-call pad-missing]
     [signatures [([l any]) -> (values any) [allocation none]]
                 [([l any] [info any]) -> (values any) [allocation none]]
                 [([l any] [info any] [keys any]) -> (values any #:rest any) [allocation may]]
                 [([l any] [info any] [keys any] [get-import any]) -> (values any #:rest any) [allocation may]]
                 [([l any] [info any] [keys any] [get-import any] [options any]) -> (values any #:rest any)
                  [allocation may]]]
     [effects none] [raises checks-only] [termination guaranteed]
     [notes "A supplied non-false key argument yields the original value and the keys as two values."]]

    [(correlated?)
     [signatures [([v any]) -> (values boolean)]]
     [effects (read runtime-state) (write runtime-state) (read heap)]
     [allocation may] [raises checks-only] [termination guaranteed]]

    [(correlated-source correlated-line correlated-column correlated-position correlated-span correlated-e)
     [signatures [([c correlated]) -> (values any)]]
     [effects (read runtime-state) (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [(correlated-property-symbol-keys)
     [signatures [([c correlated]) -> (values list)]]
     [effects (read runtime-state) (read heap)] [allocation may] [raises checks-only] [termination guaranteed]]

    [(correlated-property)
     [wasm-call pad-missing]
     [signatures [([c correlated] [key any]) -> (values any)]
                 [([c correlated] [key any] [v any]) -> (values correlated)]]
     [effects (read runtime-state) (read heap)] [allocation may] [raises checks-only] [termination guaranteed]]

    [(correlated->datum)
     [signatures [([v any]) -> (values any)]]
     [effects (read runtime-state) (write runtime-state) (read heap)] [allocation may] [raises checks-only]
     [notes "The conversion recurses through pair fields and nested correlations."]]

    [(datum->correlated)
     [wasm-call pad-missing]
     [signatures [([v any]) -> (values correlated)]
                 [([v any] [location (or false srcloc correlated vector list)]) -> (values correlated)]
                 [([v any] [location (or false srcloc correlated vector list)] [properties (or false correlated)])
                  -> (values correlated)]]
     [effects (read runtime-state) (write runtime-state) (read heap)]
     [allocation may] [raises may] [termination guaranteed]]

    [(stencil-vector-length $stencil-vector-length unsafe-stencil-vector-length
      stencil-vector-mask $stencil-vector-mask unsafe-stencil-vector-mask)
     [signatures [([sv (or stencil-vector system-stencil-vector)]) -> (values exact-nonnegative-integer)]]
     [effects (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [(stencil-vector-ref $stencil-vector-ref unsafe-stencil-vector-ref)
     [signatures [([sv (or stencil-vector system-stencil-vector)] [i exact-nonnegative-integer]) -> (values any)
                  [requires (stencil-slot-index-in-range sv i)]]]
     [effects (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [(stencil-vector-set! $stencil-vector-set! unsafe-stencil-vector-set!)
     [signatures [([sv (or stencil-vector system-stencil-vector)] [i exact-nonnegative-integer] [v any]) -> (values void)
                  [requires (stencil-slot-index-in-range sv i)]]]
     [effects (write heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [(stencil-vector unsafe-stencil-vector)
     [signatures [([mask exact-nonnegative-integer] #:rest [values-list any]) -> (values stencil-vector)]]
     [effects none] [allocation (fresh mutable)] [raises may] [termination guaranteed]]

    [($system-stencil-vector)
     [signatures [([mask exact-nonnegative-integer] #:rest [values-list any]) -> (values system-stencil-vector)]]
     [effects none] [allocation (fresh mutable)] [raises may] [termination guaranteed]]

    [(stencil-vector-update unsafe-stencil-vector-update)
     [signatures [([sv (or stencil-vector system-stencil-vector)] [remove exact-nonnegative-integer]
                   [add exact-nonnegative-integer] #:rest [additions any]) -> (values (or stencil-vector system-stencil-vector))]]
     [effects (read heap)] [allocation (fresh mutable)] [raises may] [termination guaranteed]]

    [($system-stencil-vector-update)
     [signatures [([sv (or stencil-vector system-stencil-vector)] [remove exact-nonnegative-integer]
                   [add exact-nonnegative-integer] #:rest [additions any]) -> (values system-stencil-vector)]]
     [effects (read heap)] [allocation (fresh mutable)] [raises may] [termination guaranteed]]

    [($system-stencil-vector-truncate!)
     [signatures [([sv (or stencil-vector system-stencil-vector)] [mask exact-nonnegative-integer]) -> (values void)]]
     [effects (write heap)] [allocation may] [raises may] [termination guaranteed]
     [notes "This entry changes the mask while keeping the backing slots."]]

    ;; Numeric helpers. The raw Math imports resolve each host method at call time.
    [(flacosh
      flasinh
      flatanh
      flcosh
      flsinh
      fltanh
      unsafe-flacos
      unsafe-flacosh
      unsafe-flasin
      unsafe-flasinh
      [unsafe-flatan single-result]
      unsafe-flatanh
      unsafe-flcos
      unsafe-flcosh
      unsafe-flexp
      [unsafe-fllog single-result]
      unsafe-flsin
      unsafe-flsinh
      unsafe-flsqrt
      unsafe-fltan
      unsafe-fltanh)
     [signatures [([x flonum]) -> (values flonum)]]
     [effects (read external) (invoke-host)] [allocation may] [raises may] [termination may-diverge]]

    [(unsafe-flexpt)
     [signatures [([base flonum] [exponent flonum]) -> (values flonum)]]
     [effects (read external) (invoke-host)] [allocation may] [raises may] [termination may-diverge]
     [notes "The power helper can compute certain special cases before using the host Math.pow method."]]

    [(acosh asinh atanh cosh sinh tanh)
     [signatures [([x number]) -> (values number)]]
     [effects (read external) (invoke-host)] [allocation may] [raises may] [termination may-diverge]]

    [(order-of-magnitude)
     [signatures [([x (or fixnum flonum)]) -> (values fixnum)]]
     [effects (read external) (invoke-host)] [allocation may] [raises may] [termination may-diverge]
     [notes "The runtime checks positivity and finiteness before consulting Math.log and Math.pow."]]

    [(radians->degrees degrees->radians)
     [signatures [([x (or fixnum flonum)]) -> (values flonum)]]
     [effects none] [allocation may] [raises checks-only] [termination guaranteed]]

    [(sgn)
     [signatures [([x real]) -> (values (or fixnum flonum))]]
     [effects none] [allocation may] [raises checks-only] [termination guaranteed]]

    [(sqr)
     [signatures [([x number]) -> (values number)]]
     [effects none] [allocation may] [raises checks-only] [termination guaranteed]]

    [([min single-result] [max single-result])
     [signatures [([first real] #:rest [rest real]) -> (values real)]]
     [effects none] [allocation may] [raises checks-only] [termination guaranteed]]

    [([unsafe-fl< single-result] [unsafe-fl> single-result])
     [signatures [([first flonum] #:rest [rest flonum]) -> (values boolean)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [([unsafe-fx- single-result] [unsafe-fxmax single-result] [unsafe-fxmin single-result])
     [signatures [([first fixnum] #:rest [rest fixnum]) -> (values fixnum)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [([unsafe-fl/ single-result-or-nonreturn])
     [signatures [([first flonum] #:rest [rest flonum]) -> (values flonum)]]
     [effects none] [allocation may] [raises checks-only] [termination guaranteed]
     [notes "With one operand, return its reciprocal. Otherwise divide from left to right."]]

    [([unsafe-fx< single-result-or-nonreturn]
      [unsafe-fx<= single-result-or-nonreturn]
      [unsafe-fx= single-result-or-nonreturn]
      [unsafe-fx> single-result-or-nonreturn]
      [unsafe-fx>= single-result-or-nonreturn])
     [signatures [([first fixnum] #:rest [rest fixnum]) -> (values boolean)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]
     [notes "A single operand succeeds. Longer calls compare adjacent operands."]]

    [([unsafe-fxand single-result-or-nonreturn]
      [unsafe-fxior single-result-or-nonreturn]
      [unsafe-fxxor single-result-or-nonreturn])
     [signatures [(#:rest [args fixnum]) -> (values fixnum)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]
     [notes "The empty conjunction returns -1. The empty inclusive and exclusive disjunctions return 0."]]

    ;; List primitives. Only the bounded left operations accept an arbitrary
    ;; tail while also establishing termination from a finite prefix.
    [(first last)
     [signatures [([xs nonempty-list]) -> (values any)]]
     [effects (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [(rest)
     [signatures [([xs nonempty-list]) -> (values list)]]
     [effects (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [(last-pair)
     [signatures [([xs pair]) -> (values pair)]]
     [effects (read heap)] [allocation none] [raises checks-only]
     [notes "The walk accepts an improper tail. Termination requires a finite pair chain."]]

    [(second)
     [signatures [([xs list]) -> (values any) [requires (list-index-in-range xs (literal 1))]]]
     [effects (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]
    [(third)
     [signatures [([xs list]) -> (values any) [requires (list-index-in-range xs (literal 2))]]]
     [effects (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]
    [(fourth)
     [signatures [([xs list]) -> (values any) [requires (list-index-in-range xs (literal 3))]]]
     [effects (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]
    [(fifth)
     [signatures [([xs list]) -> (values any) [requires (list-index-in-range xs (literal 4))]]]
     [effects (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]
    [(sixth)
     [signatures [([xs list]) -> (values any) [requires (list-index-in-range xs (literal 5))]]]
     [effects (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]
    [(seventh)
     [signatures [([xs list]) -> (values any) [requires (list-index-in-range xs (literal 6))]]]
     [effects (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]
    [(eighth)
     [signatures [([xs list]) -> (values any) [requires (list-index-in-range xs (literal 7))]]]
     [effects (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]
    [(ninth)
     [signatures [([xs list]) -> (values any) [requires (list-index-in-range xs (literal 8))]]]
     [effects (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]
    [(tenth)
     [signatures [([xs list]) -> (values any) [requires (list-index-in-range xs (literal 9))]]]
     [effects (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]
    [(eleventh)
     [signatures [([xs list]) -> (values any) [requires (list-index-in-range xs (literal 10))]]]
     [effects (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]
    [(twelfth)
     [signatures [([xs list]) -> (values any) [requires (list-index-in-range xs (literal 11))]]]
     [effects (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]
    [(thirteenth)
     [signatures [([xs list]) -> (values any) [requires (list-index-in-range xs (literal 12))]]]
     [effects (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]
    [(fourteenth)
     [signatures [([xs list]) -> (values any) [requires (list-index-in-range xs (literal 13))]]]
     [effects (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]
    [(fifteenth)
     [signatures [([xs list]) -> (values any) [requires (list-index-in-range xs (literal 14))]]]
     [effects (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [([length single-result])
     [signatures [([xs list]) -> (values fixnum)]]
     [effects (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [([reverse single-result] alt-reverse permutations)
     [signatures [([xs list]) -> (values list)]]
     [effects (read heap)] [allocation may] [raises checks-only] [termination guaranteed]]

    [(add-between)
     [signatures [([xs list] [separator any]) -> (values list)]]
     [effects (read heap)] [allocation may] [raises checks-only] [termination guaranteed]]

    [(check-list)
     [signatures [([xs list]) -> (values void)] [([who any] [xs list]) -> (values void)]]
     [effects (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [(check-naturals)
     [signatures [([n exact-nonnegative-integer]) -> (values void)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [(make-list)
     [signatures [([n exact-nonnegative-integer] [fill any]) -> (values list)
                  [requires (target-list-length-valid n)]]]
     [effects none] [allocation may] [raises checks-only] [termination guaranteed]]

    [(build-list)
     [signatures [([n exact-nonnegative-integer] [build procedure]) -> (values list)
                  [requires (target-list-length-valid n)]]]
     [effects (invoke build)] [allocation may] [raises may] [termination may-diverge]]

    [(build-string)
     [signatures [([n exact-nonnegative-integer] [build procedure]) -> (values mutable-string)
                  [requires (target-string-length-valid n)]]]
     [effects (invoke build)] [allocation may] [raises may] [termination may-diverge]]

    [(take)
     [signatures [([xs any] [n exact-nonnegative-integer]) -> (values list)
                  [requires (pair-prefix-length xs n)]]]
     [effects (read heap)] [allocation may] [raises checks-only] [termination guaranteed]]

    [(drop)
     [signatures [([xs any] [n exact-nonnegative-integer]) -> (values any)
                  [requires (pair-prefix-length xs n)]]]
     [effects (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [([split-at refuse-single-result])
     [signatures [([xs any] [n exact-nonnegative-integer]) -> (values list any)
                  [requires (pair-prefix-length xs n)]]]
     [effects (read heap)] [allocation may] [raises checks-only] [termination guaranteed]]

    [(take-right)
     [signatures [([xs any] [n exact-nonnegative-integer]) -> (values any)]]
     [effects (read heap)] [allocation none] [raises may]
     [notes "The two cursors look for the end of the pair chain."]]

    [(drop-right)
     [signatures [([xs any] [n exact-nonnegative-integer]) -> (values any)]]
     [effects (read heap)] [allocation may] [raises may]
     [notes "The finished prefix preserves the non-pair tail of the original chain."]]

    [([split-at-right refuse-single-result])
     [signatures [([xs any] [n exact-nonnegative-integer]) -> (values list any)]]
     [effects (read heap)] [allocation may] [raises may]
     [notes "The right-edge walk depends on reaching a non-pair tail."]]

    [(list-set)
     [signatures [([xs list] [i exact-nonnegative-integer] [v any]) -> (values list)
                  [requires (list-index-in-range xs i)]]]
     [effects (read heap)] [allocation may] [raises checks-only] [termination guaranteed]]

    [(list-update)
     [signatures [([xs pair] [i exact-nonnegative-integer] [update procedure]) -> (values pair)]]
     [effects (read heap) (invoke update)] [allocation may] [raises may] [termination may-diverge]]

    [(qq-append)
     [signatures [([xs list] [tail any]) -> (values any)]]
     [effects (read heap)] [allocation may] [raises checks-only] [termination guaranteed]]

    [(append*)
     [signatures [(#:rest [prefix list] #:last [lists list]) -> (values any)]]
     [effects (read heap)] [allocation may] [raises may]
     [notes "The helper checks the intermediate lists. The final appended value supplies the tail."]]

    [(flatten)
     [signatures [([v any]) -> (values list)]]
     [effects (read heap)] [allocation may] [raises checks-only]
     [notes "The recursive walk follows both pair fields."]]

    [(cartesian-product)
     [signatures [(#:rest [lists list]) -> (values list)]]
     [effects (read heap)] [allocation may] [raises checks-only] [termination guaranteed]]

    [(shuffle)
     [signatures [([xs list]) -> (values list)]]
     [effects (read parameters) (read runtime-state) (read heap) (write heap)]
     [allocation may] [raises checks-only] [termination guaranteed]]

    [(range range-proc)
     [signatures [([end (or fixnum flonum)]) -> (values list)]
                 [([start (or fixnum flonum)] [end (or fixnum flonum)]) -> (values list)]
                 [([start (or fixnum flonum)] [end (or fixnum flonum)] [step (or fixnum flonum)])
                  -> (values list)]]
     [effects none] [allocation may] [raises may] [termination may-diverge]
     [notes "The flonum loop can fail to advance at floating-point precision."]]

    [(inclusive-range)
     [signatures [([start (or fixnum flonum)] [end (or fixnum flonum)]) -> (values list)]
                 [([start (or fixnum flonum)] [end (or fixnum flonum)] [step (or fixnum flonum)])
                  -> (values list)]]
     [effects none] [allocation may] [raises may] [termination may-diverge]
     [notes "The flonum loop can fail to advance at floating-point precision."]]

    [(inclusive-range-proc)
     [wasm-call pad-missing]
     [signatures [([start (or fixnum flonum)] [end (or fixnum flonum)]) -> (values list)]
                 [([start (or fixnum flonum)] [end (or fixnum flonum)] [step (or fixnum flonum)])
                  -> (values list)]]
     [effects none] [allocation may] [raises may] [termination may-diverge]
     [notes "The flonum loop can fail to advance at floating-point precision."]]

    [(filter filter-not remf*)
     [signatures [([keep? procedure] [xs list]) -> (values list)]]
     [effects (read heap) (invoke keep?)] [allocation may] [raises may] [termination may-diverge]]

    [([partition refuse-single-result])
     [signatures [([keep? procedure] [xs list]) -> (values list list)]]
     [effects (read heap) (invoke keep?)] [allocation may] [raises may] [termination may-diverge]]

    [(argmax argmin)
     [signatures [([score procedure] [xs nonempty-list]) -> (values any)]]
     [effects (read heap) (invoke score)] [allocation may] [raises may] [termination may-diverge]]

    [(assf memf)
     [signatures [([match? procedure] [xs any]) -> (values (or pair false))]]
     [effects (read heap) (invoke match?)] [allocation may] [raises may] [termination may-diverge]]

    [(findf remf)
     [signatures [([match? procedure] [xs any]) -> (values any)]]
     [effects (read heap) (invoke match?)] [allocation may] [raises may] [termination may-diverge]]

    [(assw memw)
     [signatures [([needle any] [xs any]) -> (values (or pair false))]]
     [effects (read heap) (invoke-stored-procedure)] [allocation may] [raises may] [termination may-diverge]
     [notes "The equal-always? comparator can call a structure's equality procedure."]]

    [(takef)
     [signatures [([xs any] [keep? procedure]) -> (values list)]]
     [effects (read heap) (invoke keep?)] [allocation may] [raises may] [termination may-diverge]]

    [(dropf takef-right dropf-right)
     [signatures [([xs any] [keep? procedure]) -> (values any)]]
     [effects (read heap) (invoke keep?)] [allocation may] [raises may] [termination may-diverge]]

    [(splitf-at)
     [signatures [([xs any] [keep? procedure]) -> (values list any)]]
     [effects (read heap) (invoke keep?)] [allocation may] [raises may] [termination may-diverge]]

    [(splitf-at-right)
     [signatures [([xs any] [keep? procedure]) -> (values any any)]]
     [effects (read heap) (invoke keep?)] [allocation may] [raises may] [termination may-diverge]]

    [(map filter-map)
     [signatures [([proc procedure] [xs list] #:rest [other-lists list]) -> (values list)]]
     [effects (read heap) (invoke proc)] [allocation may] [raises may] [termination may-diverge]]

    [(andmap ormap append-map)
     [signatures [([proc procedure] [xs list] #:rest [other-lists list]) -> unknown]]
     [effects (read heap) (invoke proc)] [allocation may] [raises may] [termination may-diverge]
     [notes "One normal return path forwards a callback result directly, including its value count."]]

    [(for-each)
     [signatures [([proc procedure] [xs list] #:rest [other-lists list]) -> (values void)]]
     [effects (read heap) (invoke proc)] [allocation may] [raises may] [termination may-diverge]]

    [(count)
     [signatures [([match? procedure] [xs list] #:rest [other-lists list]) -> (values fixnum)]]
     [effects (read heap) (invoke match?)] [allocation may] [raises may] [termination may-diverge]]

    [(foldl foldr)
     [signatures [([combine procedure] [init any] [xs list] #:rest [other-lists list]) -> unknown]]
     [effects (read heap) (invoke combine)] [allocation may] [raises may] [termination may-diverge]
     [notes "A final callback can supply the entire result."]]

    [(index-where)
     [signatures [([xs any] [match? procedure]) -> (values (or fixnum false))]]
     [effects (read heap) (invoke match?)] [allocation may] [raises may] [termination may-diverge]]

    [(indexes-where)
     [signatures [([xs list] [match? procedure]) -> (values list)]]
     [effects (read heap) (invoke match?)] [allocation may] [raises may] [termination may-diverge]]

    [(index-of)
     [wasm-call pad-missing]
     [signatures [([xs any] [v any]) -> (values (or fixnum false)) [effects (read heap) (invoke-stored-procedure)]]
                 [([xs any] [v any] [same? procedure]) -> (values (or fixnum false)) [effects (read heap) (invoke same?)]]]
     [allocation may] [raises may] [termination may-diverge]]

    [(indexes-of)
     [wasm-call pad-missing]
     [signatures [([xs list] [v any]) -> (values list) [effects (read heap) (invoke-stored-procedure)]]
                 [([xs list] [v any] [same? procedure]) -> (values list) [effects (read heap) (invoke same?)]]]
     [allocation may] [raises may] [termination may-diverge]]

    [(list-prefix?)
     [wasm-call pad-missing]
     [signatures [([xs list] [ys list]) -> (values boolean) [effects (read heap) (invoke-stored-procedure)]]
                 [([xs list] [ys list] [same? procedure]) -> (values boolean) [effects (read heap) (invoke same?)]]]
     [allocation may] [raises may] [termination may-diverge]]

    [(take-common-prefix)
     [wasm-call pad-missing]
     [signatures [([xs list] [ys list]) -> (values list) [effects (read heap) (invoke-stored-procedure)]]
                 [([xs list] [ys list] [same? procedure]) -> (values list) [effects (read heap) (invoke same?)]]]
     [allocation may] [raises may] [termination may-diverge]]

    [(drop-common-prefix)
     [wasm-call pad-missing]
     [signatures [([xs list] [ys list]) -> (values list list) [effects (read heap) (invoke-stored-procedure)]]
                 [([xs list] [ys list] [same? procedure]) -> (values list list) [effects (read heap) (invoke same?)]]]
     [allocation may] [raises may] [termination may-diverge]]

    [(split-common-prefix)
     [wasm-call pad-missing]
     [signatures [([xs list] [ys list]) -> (values list list list) [effects (read heap) (invoke-stored-procedure)]]
                 [([xs list] [ys list] [same? procedure]) -> (values list list list) [effects (read heap) (invoke same?)]]]
     [allocation may] [raises may] [termination may-diverge]]

    [(group-by)
     [wasm-call pad-missing]
     [signatures [([key procedure] [xs list]) -> (values list) [effects (read heap) (invoke key) (invoke-stored-procedure)]]
                 [([key procedure] [xs list] [same? procedure]) -> (values list) [effects (read heap) (invoke key) (invoke same?)]]]
     [allocation may] [raises may] [termination may-diverge]]

    [(remove*)
     [wasm-call pad-missing]
     [signatures [([needles list] [xs any]) -> (values any) [effects (read heap) (invoke-stored-procedure)]]
                 [([needles list] [xs any] [same? procedure]) -> (values any) [effects (read heap) (invoke same?)]]]
     [allocation may] [raises may] [termination may-diverge]]

    [(remq* remv*)
     [signatures [([needles list] [xs any]) -> (values any)]]
     [effects (read heap)] [allocation may] [raises may]
     [notes "The fixed comparators compare directly. Scanning the second list requires a finite chain."]]

    [(remw)
     [signatures [([needle any] [xs any]) -> (values any)]]
     [effects (read heap) (invoke-stored-procedure)] [allocation may] [raises may] [termination may-diverge]]

    [(remw*)
     [signatures [([needles list] [xs any]) -> (values any)]]
     [effects (read heap) (invoke-stored-procedure)] [allocation may] [raises may] [termination may-diverge]]

    [(sort)
     [signatures [([xs list] [less? procedure]) -> (values list)]]
     [effects (read heap) (invoke less?)] [allocation may] [raises may] [termination may-diverge]]

    [(sort/expanded-keywords)
     [signatures [([xs list] [less? procedure] [key-label any] [key (or false procedure)]
                   [cache-label any] [cache? any]) -> (values list)]]
     [effects (read heap) (invoke less?) (invoke key)] [allocation may] [raises may] [termination may-diverge]]

    [(vector-sort)
     [wasm-call pad-missing]
     [signatures [([v vector] [less? procedure]) -> (values mutable-vector)]
                 [([v vector] [less? procedure] [start exact-nonnegative-integer]) -> (values mutable-vector)]
                 [([v vector] [less? procedure] [start exact-nonnegative-integer] [end exact-nonnegative-integer])
                  -> (values mutable-vector)]]
     [effects (read heap) (invoke less?)] [allocation may] [raises may] [termination may-diverge]]

    [(vector-sort!)
     [wasm-call pad-missing]
     [signatures [([v mutable-vector] [less? procedure]) -> (values mutable-vector)]
                 [([v mutable-vector] [less? procedure] [start exact-nonnegative-integer]) -> (values mutable-vector)]
                 [([v mutable-vector] [less? procedure] [start exact-nonnegative-integer] [end exact-nonnegative-integer])
                  -> (values mutable-vector)]]
     [effects (read heap) (write heap) (invoke less?)] [allocation may] [raises may] [termination may-diverge]
     [notes "The Wasm helper returns the sorted vector."]]

    [(vector-sort/expanded-keywords)
     [signatures [([v vector] [less? procedure] [key-label any] [key (or false procedure)]
                   [cache-label any] [cache? any]) -> (values mutable-vector)]]
     [effects (read heap) (invoke less?) (invoke key)] [allocation may] [raises may] [termination may-diverge]]

    [(vector-sort!/expanded-keywords)
     [signatures [([v mutable-vector] [less? procedure] [key-label any] [key (or false procedure)]
                   [cache-label any] [cache? any]) -> (values (or mutable-vector void))]]
     [effects (read heap) (write heap) (invoke less?) (invoke key)] [allocation may] [raises may] [termination may-diverge]
     [notes "The key path returns the result of vector-copy!."]]

    ;; Compatibility wrappers expose the target behavior of supported calls.
    [([hash-weak? single-result])
     [signatures [([table hash]) -> (values false)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [(chaperone-struct)
     [signatures [([value any] #:rest [properties any]) -> (values any)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]
     [notes "The compatibility helper returns the supplied value."]]

    [(chaperone-procedure)
     [signatures [([proc procedure] [wrapper (or false procedure)] #:rest [properties any]) -> (values procedure)]]
     [effects (read heap)] [allocation may] [raises checks-only] [termination guaranteed]
     [notes "The helper returns the supplied procedure or wrapper directly."]]

    [(unsafe-chaperone-procedure unsafe-impersonate-procedure)
     [signatures [([proc procedure] [wrapper procedure] #:rest [properties any]) -> (values procedure)]]
     [effects (read heap)] [allocation may] [raises checks-only] [termination guaranteed]
     [notes "The helper returns the wrapper procedure directly."]]

    [(chaperone-box)
     [signatures [([b box] [read-proc procedure] [write-proc procedure] #:rest [properties any]) -> (values box)]]
     [effects (read heap)] [allocation may] [raises may]
     [notes "The helper checks the procedure arities, including callable structures, and returns the original box."]]

    [(chaperone-vector)
     [signatures [([v vector] [read-proc (or false procedure)] [write-proc (or false procedure)]
                   #:rest [properties any]) -> (values vector)]]
     [effects (read heap)] [allocation may] [raises may]
     [notes "The helper checks the optional procedure arities and returns the original vector."]]

    [(chaperone-hash)
     [signatures [([ht hash] [ref-proc procedure] [set-proc procedure]
                   [remove-proc procedure] [key-proc procedure] #:rest [properties any]) -> (values hash)]]
     [effects (read heap)] [allocation may] [raises may]
     [notes "The helper checks the required procedure arities and returns the original hash table."]]

    [([make-impersonator-property refuse-single-result])
     [signatures [([name symbol]) -> (values impersonator-property procedure procedure)]]
     [effects none] [allocation may] [raises checks-only] [termination guaranteed]
     [notes "The predicate and accessor are shared compatibility procedures."]]

    [(webracket-impersonator-property-accessor)
     [wasm-call pad-missing #:arity-error runtime]
     [signatures [([value any]) -> never [allocation may] [raises may]]
                 [([value any] [fallback any]) -> unknown [effects (read heap) (invoke fallback)]
                  [allocation may] [raises may] [termination may-diverge]]]
     [notes "A procedure fallback supplies the full result. The one-argument form raises a contract error."]]

    [([impersonator-property-accessor-procedure? single-result])
     [signatures [([v any]) -> (values boolean)]]
     [effects (read runtime-state)] [allocation none] [raises checks-only] [termination guaranteed]]

    [(impersonator-val)
     [signatures [([v any]) -> never]]
     [effects (read runtime-state) (write runtime-state) (control continuations)]
     [allocation may] [raises may] [termination guaranteed]
     [notes "The target raises an unsupported-operation exception."]]

    [([make-hash-placeholder single-result]
      [make-hasheq-placeholder single-result]
      [make-hasheqv-placeholder single-result]
      [make-hashalw-placeholder single-result])
     [signatures [([entries association-list]) -> (values hash-placeholder)]]
     [effects (read heap)] [allocation may] [raises checks-only] [termination guaranteed]]

    [([make-weak-hasheq single-result]
      [make-weak-hasheqv single-result]
      [make-ephemeron-hasheq single-result])
     [wasm-call pad-missing]
     [signatures [() -> (values mutable-hash) [effects none]]
                 [([entries association-list]) -> (values mutable-hash) [effects (read heap)]]]
     [allocation (fresh mutable)] [raises checks-only] [termination guaranteed]
     [notes "The target creates a strong mutable table with the corresponding key comparison."]]

    [([make-weak-hash single-result] [make-weak-hashalw single-result])
     [wasm-call pad-missing]
     [signatures [() -> (values mutable-hash) [effects none]
                  [raises checks-only] [termination guaranteed]]
                 [([entries association-list]) -> (values mutable-hash)
                  [effects (read heap) (invoke-stored-procedure)] [raises may] [termination may-diverge]]]
     [allocation (fresh mutable)]
     [notes "The target builds a strong table. Hashing and comparing keys can use structure properties."]]

    [([make-reader-graph single-result])
     [signatures [([value any]) -> (values any)]]
     [effects (read heap) (read runtime-state) (write runtime-state) (control continuations)]
     [allocation may] [raises may] [termination guaranteed]
     [notes "Placeholder resolution limits recursive depth and raises an unsupported-operation exception at that limit."]]

    [(procedure->method)
     [signatures [([proc procedure]) -> (values procedure)]]
     [effects (read heap)] [allocation may] [raises checks-only] [termination guaranteed]
     [notes "The target returns the original procedure after checking the argument."]]

    [(procedure-extract-target)
     [signatures [([proc procedure]) -> (values false)]]
     [effects (read heap)] [allocation may] [raises checks-only] [termination guaranteed]]

    [(primitive-result-arity)
     [signatures [([proc primitive-procedure]) -> (values any)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [([procedure-result-arity single-result])
     [signatures [([proc procedure]) -> (values any)]]
     [effects (read heap)] [allocation may] [raises checks-only] [termination guaranteed]
     [notes "Only primitive procedures supply the stored result-arity field."]]

    [([custom-write? single-result] [custom-print-quotable? single-result])
     [signatures [([v any]) -> (values boolean)]]
     [effects (read heap)] [allocation may] [raises checks-only] [termination guaranteed]]

    [([unsafe-struct? single-result] [unsafe-sealed-struct? single-result])
     [signatures [([v any] [descriptor any]) -> (values boolean)]]
     [effects (read heap)] [allocation none] [raises checks-only] [termination guaranteed]
     [notes "The sealed-structure helper delegates to the same subtype test."]]

    [(struct->list)
     [signatures [([v struct]) -> (values list) [raises checks-only] [termination guaranteed]]
                 [([v any] [on-opaque (or (literal error) (literal return-false) (literal skip))])
                  -> (values (or list false)) [raises may]]]
     [effects (read heap)] [allocation may]
     [notes "The on-opaque mode selects a fallback for non-structure arguments."]]

    [(struct->vector)
     [wasm-call pad-missing]
     [signatures [([v struct]) -> (values mutable-vector)]
                 [([v struct] [opaque-value any]) -> (values mutable-vector)]]
     [effects (read heap) (read runtime-state) (write runtime-state)]
     [allocation (fresh mutable)] [raises checks-only] [termination guaranteed]
     [notes "Interning the structure tag can update the symbol table."]]

    [(module-path?)
     [signatures [([v any]) -> (values boolean)]]
     [effects (read heap)] [allocation none] [raises checks-only] [termination guaranteed]
     [notes "The target recognizes symbols, strings, paths, and pairs headed by submod."]]

    [(variable-reference->instance)
     [wasm-call pad-missing]
     [signatures [([ref variable-reference]) -> (values false)]
                 [([ref variable-reference] [ref-site? any]) -> (values false)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [(variable-reference->module-path-index variable-reference->module-source
      variable-reference->resolved-module-path variable-reference->module-source/submod)
     [signatures [([ref variable-reference]) -> (values false)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]
     [notes "The compatibility wrappers validate the reference and report no module origin."]]

    [(variable-reference->module-base-phase)
     [signatures [([ref variable-reference]) -> (values (literal 0))]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [([variable-reference-constant? single-result]
      [variable-reference-from-unsafe? single-result])
     [signatures [([ref variable-reference]) -> (values boolean)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [(variable-reference->namespace)
     [signatures [([ref variable-reference]) -> (values runtime-namespace)]]
     [effects (read runtime-state)] [allocation none] [raises checks-only] [termination guaranteed]]

    [(make-empty-namespace)
     [signatures [() -> (values runtime-namespace)]]
     [effects (read runtime-state)] [allocation (fresh mutable)] [raises checks-only] [termination guaranteed]]

    [(namespace?)
     [signatures [([v any]) -> (values boolean)]]
     [effects (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [(namespace-call-with-registry-lock)
     [signatures [([ns namespace] [thunk procedure]) -> unknown]]
     [effects (read heap) (invoke thunk)] [allocation may] [raises may] [termination may-diverge]
     [notes "The target invokes the thunk and forwards its results."]]

    [(namespace-variable-value-simple)
     [signatures [([ns runtime-namespace] [name symbol]) -> (values any)]]
     [effects (read heap) (read runtime-state) (write runtime-state) (control continuations)]
     [allocation may] [raises may] [termination guaranteed]
     [notes "An absent or uninitialized variable raises. This entry expects a core namespace."]]

    [(namespace-set-variable-value!)
     [wasm-call pad-missing #:arity-error runtime]
     [signatures [([name symbol] [value any]) -> (values void)]
                 [([name symbol] [value any] [mapped? any]) -> (values void)]
                 [([name symbol] [value any] [mapped? any] [ns runtime-namespace]) -> (values void)]
                 [([name symbol] [value any] [mapped? any] [ns runtime-namespace] [constant? any]) -> (values void)]]
     [effects (read heap) (write heap) (read runtime-state)] [allocation may] [raises may]
     [notes "The namespace defaults to the current parameter. Constants reject reassignment. WebRacket has no separate identifier map."]]

    [(namespace-undefine-variable!)
     [wasm-call pad-missing #:arity-error runtime]
     [signatures [([name symbol]) -> (values void)]
                 [([name symbol] [ns runtime-namespace]) -> (values void)]]
     [effects (read heap) (write heap) (read runtime-state)] [allocation may] [raises checks-only]
     [termination guaranteed]
     [notes "Remove the variable from the supplied namespace or the current namespace."]]

    [(datum-intern-literal)
     [signatures [([value any]) -> (values any)]]
     [effects (read heap)] [allocation may] [raises checks-only] [termination guaranteed]
     [notes "The helper converts strings and byte strings to immutable values and preserves other values."]]

    [(exn:break exn:break:hang-up exn:break:terminate make-exn:break make-exn:break:hang-up make-exn:break:terminate)
     [signatures [([message string] [marks any] [continuation any]) -> (values exn)]]
     [effects (read runtime-state) (write runtime-state) (read heap)]
     [allocation may] [raises checks-only] [termination guaranteed]]

    [([exn:break? single-result]
      [exn:break:hang-up? single-result]
      [exn:break:terminate? single-result])
     [signatures [([v any]) -> (values boolean)]]
     [effects (read runtime-state) (write runtime-state) (read heap)]
     [allocation may] [raises checks-only] [termination guaranteed]]

    [(exn:break-continuation)
     [signatures [([v exn:break]) -> (values any)]]
     [effects (read runtime-state) (write runtime-state) (read heap)]
     [allocation may] [raises checks-only] [termination guaranteed]]

    [(make-rename-transformer)
     [signatures [([id identifier]) -> (values identifier)]]
     [effects (read runtime-state) (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [(syntax-local-introduce)
     [signatures [([stx syntax]) -> (values syntax)]]
     [effects (read runtime-state) (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [(syntax-original? syntax-tainted?)
     [signatures [([stx syntax]) -> (values false)]]
     [effects (read runtime-state) (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [(syntax-source-module)
     [wasm-call pad-missing]
     [signatures [([stx syntax]) -> (values false)]
                 [([stx syntax] [option any]) -> (values false)]]
     [effects (read runtime-state) (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [(syntax-local-infer-name)
     [wasm-call pad-missing #:arity-error runtime]
     [signatures [([stx syntax]) -> (values false)]
                 [([stx syntax] [option any]) -> (values false)]]
     [effects (read runtime-state) (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [(make-syntax-introducer)
     [wasm-call pad-missing #:arity-error runtime]
     [signatures [() -> (values procedure)] [([as-use-site? any]) -> (values procedure)]]
     [effects none] [allocation may] [raises checks-only] [termination guaranteed]]

    [(make-syntax-delta-introducer)
     [wasm-call pad-missing #:arity-error runtime]
     [signatures [([extension syntax] [base (or syntax false)]) -> (values procedure)]
                 [([extension syntax] [base (or syntax false)] [phase (or exact-integer false)])
                  -> (values procedure)]]
     [effects (read runtime-state) (read heap)] [allocation may] [raises checks-only] [termination guaranteed]]

    [(identifier-binding)
     [wasm-call pad-missing #:arity-error runtime]
     [signatures [([id identifier]) -> (values false)]
                 [([id identifier] [phase (or exact-integer false)]) -> (values false)]
                 [([id identifier] [phase (or exact-integer false)] [top-level-symbol? any]) -> (values false)]
                 [([id identifier] [phase (or exact-integer false)] [top-level-symbol? any] [exact-scopes? any])
                  -> (values false)]]
     [effects (read runtime-state) (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [(free-identifier=?)
     [wasm-call pad-missing #:arity-error runtime]
     [signatures [([a identifier] [b identifier]) -> (values boolean)]
                 [([a identifier] [b identifier] [a-phase (or exact-integer false)]) -> (values boolean)]
                 [([a identifier] [b identifier] [a-phase (or exact-integer false)] [b-phase (or exact-integer false)])
                  -> (values boolean)]]
     [effects (read runtime-state) (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [(bound-identifier=?)
     [wasm-call pad-missing #:arity-error runtime]
     [signatures [([a identifier] [b identifier]) -> (values boolean)]
                 [([a identifier] [b identifier] [phase (or exact-integer false)]) -> (values boolean)]]
     [effects (read runtime-state) (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [(check-duplicate-identifier)
     [signatures [([ids list]) -> (values (or identifier false))]]
     [effects (read runtime-state) (read heap)] [allocation may] [raises may]
     [notes "The traversal validates identifiers as it visits them."]]

    [(generate-temporaries)
     [signatures [([forms (or list syntax)]) -> (values list)]]
     [effects (read runtime-state) (write runtime-state) (read heap)]
     [allocation may] [raises may]
     [notes "The syntax path first converts the supplied form to a list."]]

    [(set!-transformer-procedure)
     [signatures [([v any]) -> never]]
     [allocation may] [raises may]
     [notes "The runtime always raises an argument error for the unsupported transformer type."]]

    [(syntax-local-value)
     [wasm-call pad-missing #:arity-error runtime]
     [signatures [([id identifier]) -> never [allocation may] [raises may]]
                 [([id identifier] [failure (or false procedure)]) -> (values any)
                  [effects (read runtime-state) (read heap) (invoke failure)]
                  [allocation may] [raises may] [termination may-diverge]]
                 [([id identifier] [failure (or false procedure)] [context any]) -> (values any)
                  [effects (read runtime-state) (read heap) (invoke failure)]
                  [allocation may] [raises may] [termination may-diverge]]]
     [notes "The target uses the failure thunk if supplied and checks its single result."]]

    [(syntax-property)
     [wasm-call pad-missing]
     [signatures [([stx syntax] [key any]) -> (values any)]
                 [([stx syntax] [key any] [v any]) -> (values syntax)]
                 [([stx syntax] [key any] [v any] [preserve? any]) -> (values syntax)]]
     [effects (read runtime-state) (read heap) (invoke-stored-procedure)]
     [allocation may] [raises may] [termination may-diverge]]

    [(syntax-property-symbol-keys)
     [signatures [([stx syntax]) -> (values list)]]
     [effects (read runtime-state) (read heap)] [allocation may] [raises checks-only] [termination guaranteed]]

    [([bytes-open-converter single-result])
     [signatures [([from string] [to string]) -> (values bytes-converter)]]
     [effects none] [allocation (fresh mutable)] [raises checks-only] [termination guaranteed]
     [notes "The target allocates a passthrough converter."]]

    [([bytes-close-converter single-result])
     [signatures [([converter bytes-converter]) -> (values void)]]
     [effects (write heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [(bytes-convert-end)
     [wasm-call pad-missing]
     [signatures [([converter bytes-converter]) -> (values mutable-bytes (literal complete))]
                 [([converter bytes-converter] [dest (or false bytes)])
                  -> (values (or mutable-bytes (literal 0)) (literal complete))]
                 [([converter bytes-converter] [dest (or false bytes)] [start any])
                  -> (values (or mutable-bytes (literal 0)) (literal complete))]
                 [([converter bytes-converter] [dest (or false bytes)] [start any] [end any])
                  -> (values (or mutable-bytes (literal 0)) (literal complete))]]
     [effects none] [allocation may] [raises checks-only] [termination guaranteed]
     [notes "Finalization emits an empty bytes value or reports zero bytes written."]]

    [(bytes-convert)
     [signatures [([converter bytes-converter] [source bytes])
                  -> (values mutable-bytes exact-nonnegative-integer (literal complete))]
                 [([converter bytes-converter] [source bytes] [start exact-nonnegative-integer])
                  -> (values mutable-bytes exact-nonnegative-integer (literal complete))]
                 [([converter bytes-converter] [source bytes] [start exact-nonnegative-integer] [end exact-nonnegative-integer])
                  -> (values mutable-bytes exact-nonnegative-integer (literal complete))]
                 [([converter bytes-converter] [source bytes] [start exact-nonnegative-integer] [end exact-nonnegative-integer]
                   [dest (or false mutable-bytes)])
                  -> (values (or mutable-bytes exact-nonnegative-integer) exact-nonnegative-integer (literal complete))
                  [effects (read heap) (write heap)]]
                 [([converter bytes-converter] [source bytes] [start exact-nonnegative-integer] [end exact-nonnegative-integer]
                   [dest (or false mutable-bytes)] [dest-start exact-nonnegative-integer])
                  -> (values (or mutable-bytes exact-nonnegative-integer) exact-nonnegative-integer (literal complete))
                  [effects (read heap) (write heap)]]
                 [([converter bytes-converter] [source bytes] [start exact-nonnegative-integer] [end exact-nonnegative-integer]
                   [dest (or false mutable-bytes)] [dest-start exact-nonnegative-integer] [dest-end any])
                  -> (values (or mutable-bytes exact-nonnegative-integer) exact-nonnegative-integer (literal complete))
                  [effects (read heap) (write heap)]]]
     [effects (read heap)] [allocation may] [raises may]
     [notes "The compatibility helper copies the selected input bytes. A destination buffer receives the copy in place."]]

    [([environment-variables-ref single-result])
     [signatures [([env environment-variables] [name bytes]) -> (values false)]]
     [effects (read heap)] [allocation none] [raises may]
     [notes "The compatibility entry validates that the name excludes null and equals bytes."]]

    [(port-read-handler)
     [signatures [([port input-port]) -> (values procedure)]]
     [effects (read ports) (read runtime-state)] [allocation none] [raises checks-only] [termination guaranteed]]

    [(non-empty-string?)
     [signatures [([v any]) -> (values boolean)]]
     [effects (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [([string->unreadable-symbol single-result])
     [signatures [([name string]) -> (values symbol)]]
     [effects none] [allocation may] [raises checks-only] [termination guaranteed]]

    [(system-type)
     [wasm-call pad-missing]
     [signatures [() -> (values (literal unix)) [allocation none]]
                 [([mode (or (literal os) (literal os*) (literal arch) (literal word) (literal vm)
                             (literal gc) (literal link) (literal machine) (literal target-machine)
                             (literal so-suffix) (literal so-mode) (literal fs-change) (literal cross))])
                  -> (values (or symbol fixnum string false immutable-vector)) [allocation may]]]
     [effects none] [raises checks-only] [termination guaranteed]]

    [([continuation-prompt-available? single-result-or-nonreturn])
     [wasm-call pad-missing]
     [signatures [([tag continuation-prompt-tag]) -> (values (literal #t))
                  [effects none] [allocation none] [raises checks-only] [termination guaranteed]]
                 [([tag continuation-prompt-tag] [continuation any]) -> never
                  [allocation may] [raises may]]]
     [notes "The one-argument form accepts the root prompt. The continuation predicate rejects every explicit continuation."]]

    ;; Paths and the virtual filesystem.
    [(current-drive)
     [signatures [() -> (values path)]]
     [effects none] [allocation may] [raises checks-only] [termination guaranteed]
     [notes "The target constructs a path from the virtual root constant."]]

    [(find-system-path)
     [signatures [([kind symbol]) -> (values path)]]
     [effects (read runtime-state)] [allocation may] [raises may]
     [notes "The target selects from its virtual paths and configured application directory."]]

    [(get-installation-name)
     [wasm-call pad-missing]
     [signatures [() -> (values string)
                  [effects none] [allocation none] [raises checks-only] [termination guaranteed]]
                 [([config hash]) -> (values any) [effects (read heap) (invoke-stored-procedure)]
                  [allocation may] [raises may] [termination may-diverge]]]
     [notes "A supplied table can override the default version string with any value."]]

    [(link-exists?)
     [signatures [([p path-string]) -> (values false)]]
     [effects (read heap)] [allocation may] [raises checks-only] [termination guaranteed]
     [notes "The target validates the path and returns false."]]

    [(find-executable-path)
     [wasm-call pad-missing #:arity-error runtime]
     [signatures [([name (or path string)]) -> (values false)]
                 [([name (or path string)] [relative (or false path string)]) -> (values false)]
                 [([name (or path string)] [relative (or false path string)] [deepest? any]) -> (values false)]]
     [effects (read heap)] [allocation may] [raises may]
     [notes "The target validates the inputs and returns false."]]

    [([resolve-path single-result])
     [signatures [([p path-string]) -> (values path)]]
     [effects (read heap)] [allocation may] [raises checks-only] [termination guaranteed]
     [notes "The target performs a representation conversion to a path."]]

    [(normal-case-path)
     [signatures [([p (or path-for-some-system path-string)]) -> (values path-for-some-system)]]
     [effects (read heap)] [allocation may] [raises checks-only] [termination guaranteed]]

    [(simplify-path)
     [wasm-call pad-missing]
     [signatures [([p (or path-for-some-system string)]) -> (values path-for-some-system)]
                 [([p (or path-for-some-system string)] [use-filesystem? any]) -> (values path-for-some-system)]]
     [effects (read heap)] [allocation may] [raises may]
     [notes "The target simplifies path components syntactically."]]

    [(path->complete-path)
     [wasm-call pad-missing]
     [signatures [([p (or path string)]) -> (values path) [effects (read heap) (read parameters)]]
                 [([p (or path string)] [base (or path string)]) -> (values path) [effects (read heap)]]]
     [allocation may] [raises may]
     [notes "The default base is the current directory."]]

    [(normalize-path)
     [wasm-call pad-missing]
     [signatures [([p path-string]) -> (values path)]
                 [([p path-string] [base path-string]) -> (values path)]]
     [effects (read heap) (read parameters)] [allocation may] [raises may]
     [notes "The target loads the current directory before checking for an explicit complete base."]]

    [(simple-form-path)
     [signatures [([p (or path string)]) -> (values path)]]
     [effects (read heap) (read parameters)] [allocation may] [raises may]]

    [(reroot-path)
     [signatures [([p (or path string)] [root (or path string)]) -> (values path)]]
     [effects (read heap) (read parameters)] [allocation may] [raises may]]

    [(find-relative-path)
     [wasm-call pad-missing]
     [signatures [([base (or path-for-some-system string)] [p (or path-for-some-system string)])
                  -> (values (or path-for-some-system string))]
                 [([base (or path-for-some-system string)] [p (or path-for-some-system string)] [more-than-root? any])
                  -> (values (or path-for-some-system string))]
                 [([base (or path-for-some-system string)] [p (or path-for-some-system string)]
                   [more-than-root? any] [more-than-same? any])
                  -> (values (or path-for-some-system string))]
                 [([base (or path-for-some-system string)] [p (or path-for-some-system string)]
                   [more-than-root? any] [more-than-same? any] [normalize-case? any])
                  -> (values (or path-for-some-system string))]]
     [effects (read heap)] [allocation may] [raises may]
     [notes "Some roots cause the helper to return the supplied path or string."]]

    [(shrink-path-wrt)
     [signatures [([p path] [others list]) -> (values (or path false))]]
     [effects (read heap)] [allocation may] [raises may]
     [notes "The other paths are validated individually."]]

    [(file-name-from-path)
     [signatures [([p path-string]) -> (values (or path false))]]
     [effects (read heap)] [allocation may] [raises checks-only] [termination guaranteed]]

    [(filename-extension)
     [signatures [([p path-string]) -> (values (or mutable-bytes false))]]
     [effects (read heap)] [allocation may] [raises checks-only] [termination guaranteed]]

    [(path<?)
     [signatures [([first path] #:rest [rest path]) -> (values boolean)]]
     [effects (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [(some-system-path->string)
     [signatures [([p path-for-some-system]) -> (values immutable-string)]]
     [effects (read heap)] [allocation may] [raises may]
     [notes "The target decodes the path bytes as UTF-8."]]

    [(string->some-system-path)
     [signatures [([p string] [convention (or (literal unix) (literal windows))]) -> (values path-for-some-system)]]
     [effects (read heap)] [allocation may] [raises may]
     [notes "Empty and null-containing encodings can be rejected."]]

    [(file-exists? directory-exists?)
     [signatures [([p (or path string)]) -> (values boolean)]]
     [effects (read heap) (io external) (invoke-host)] [allocation may] [raises may] [termination may-diverge]]

    [(file-or-directory-type)
     [wasm-call pad-missing]
     [signatures [([p (or path string)]) -> (values (or false (literal file) (literal directory)))]
                 [([p (or path string)] [must-exist? any]) -> (values (or false (literal file) (literal directory)))]]
     [effects (read heap) (io external) (invoke-host)] [allocation may] [raises may] [termination may-diverge]]

    [([file-size single-result])
     [signatures [([p (or path string)]) -> (values fixnum)]]
     [effects (read heap) (io external) (invoke-host)] [allocation may] [raises may] [termination may-diverge]]

    [(file-or-directory-identity)
     [wasm-call pad-missing]
     [signatures [([p (or path string)]) -> (values fixnum)]
                 [([p (or path string)] [as-link? any]) -> (values fixnum)]]
     [effects (read heap) (io external) (invoke-host)] [allocation may] [raises may] [termination may-diverge]]

    [(file-or-directory-stat)
     [wasm-call pad-missing]
     [signatures [([p (or path string)]) -> (values mutable-hash)]
                 [([p (or path string)] [as-link? any]) -> (values mutable-hash)]]
     [effects (read heap) (io external) (invoke-host)] [allocation may] [raises may] [termination may-diverge]]

    [(file-or-directory-permissions)
     [wasm-call pad-missing]
     [signatures [([p (or path string)]) -> (values list)]
                 [([p (or path string)] [mode (or false (literal bits) exact-nonnegative-integer)])
                  -> (values (or list fixnum void))]]
     [effects (read heap) (io external) (invoke-host)] [allocation may] [raises may] [termination may-diverge]]

    [(file-or-directory-modify-seconds)
     [wasm-call pad-missing]
     [signatures [([p (or path string)]) -> (values fixnum)]
                 [([p (or path string)] [seconds (or false exact-nonnegative-integer)]) -> (values (or fixnum void))]
                 [([p (or path string)] [seconds (or false exact-nonnegative-integer)] [failure procedure])
                  -> unknown [effects (read heap) (io external) (invoke-host) (invoke failure)]]]
     [effects (read heap) (io external) (invoke-host)] [allocation may] [raises may] [termination may-diverge]
     [notes "On failure, the optional supplied procedure can return any number of results."]]

    [(delete-file delete-directory make-directory* make-parent-directory*)
     [signatures [([p (or path string)]) -> (values void)]]
     [effects (read heap) (io external) (invoke-host)] [allocation may] [raises may] [termination may-diverge]]

    [(delete-directory/files)
     [wasm-call pad-missing]
     [signatures [([p (or path string)]) -> (values void)]
                 [([p (or path string)] [must-exist? any]) -> (values void)]]
     [effects (read heap) (io external) (invoke-host)] [allocation may] [raises may] [termination may-diverge]]

    [(make-directory)
     [wasm-call pad-missing]
     [signatures [([p (or path string)]) -> (values void)]
                 [([p (or path string)] [permissions any]) -> (values void)]]
     [effects (read heap) (io external) (invoke-host)] [allocation may] [raises may] [termination may-diverge]]

    [(rename-file-or-directory)
     [wasm-call pad-missing]
     [signatures [([from (or path string)] [to (or path string)]) -> (values void)]
                 [([from (or path string)] [to (or path string)] [exists-ok? any]) -> (values void)]]
     [effects (read heap) (io external) (invoke-host)] [allocation may] [raises may] [termination may-diverge]]

    [(copy-directory/files)
     [wasm-call pad-missing]
     [signatures [([from (or path string)] [to (or path string)]) -> (values void)]
                 [([from (or path string)] [to (or path string)] [keep-modify-seconds? any]) -> (values void)]
                 [([from (or path string)] [to (or path string)] [keep-modify-seconds? any] [preserve-links? any])
                  -> (values void)]]
     [effects (read heap) (io external) (invoke-host)] [allocation may] [raises may] [termination may-diverge]]

    [(copy-file)
     [wasm-call pad-missing]
     [signatures [([from (or path string)] [to (or path string)]) -> (values void)]
                 [([from (or path string)] [to (or path string)] [exists-ok? any]) -> (values void)]
                 [([from (or path string)] [to (or path string)] [exists-ok? any]
                   [permissions (or false exact-nonnegative-integer)]) -> (values void)]
                 [([from (or path string)] [to (or path string)] [exists-ok? any]
                   [permissions (or false exact-nonnegative-integer)] [replace-permissions? any]) -> (values void)]]
     [effects (read heap) (io external) (invoke-host)] [allocation may] [raises may] [termination may-diverge]]

    [(filesystem-root-list)
     [signatures [() -> (values list)]]
     [effects (io external) (invoke-host)] [allocation may] [raises may] [termination may-diverge]]

    [(directory-list)
     [wasm-call pad-missing]
     [signatures [() -> (values list) [effects (read parameters) (read heap) (io external) (invoke-host)]]
                 [([p path-string]) -> (values list)]
                 [([p path-string] [build? any]) -> (values list)]]
     [effects (read heap) (io external) (invoke-host)]
     [allocation may] [raises may] [termination may-diverge]]

    [(webracket-directory-list-build-first)
     [signatures [([build? any] [p path-string]) -> (values list)]]
     [effects (read heap) (io external) (invoke-host)]
     [allocation may] [raises may] [termination may-diverge]]

    [(webracket-vfs-write-file)
     [signatures [([p (or path string)] [content bytes]) -> (values void)]]
     [effects (read heap) (io external) (invoke-host)] [allocation may] [raises may] [termination may-diverge]]

    [(file->bytes)
     [wasm-call pad-missing]
     [signatures [([p (or path string)]) -> (values immutable-bytes)]
                 [([p (or path string)] [mode (or (literal binary) (literal text))]) -> (values immutable-bytes)]]
     [effects (read heap) (io external) (invoke-host)] [allocation may] [raises may] [termination may-diverge]]

    [(file->string)
     [wasm-call pad-missing]
     [signatures [([p (or path string)]) -> (values immutable-string)]
                 [([p (or path string)] [mode (or (literal binary) (literal text))]) -> (values immutable-string)]]
     [effects (read heap) (io external) (invoke-host)] [allocation may] [raises may] [termination may-diverge]]

    [(file->bytes-lines file->lines)
     [wasm-call pad-missing]
     [signatures [([p (or path string)]) -> (values list)]
                 [([p (or path string)] [mode (or (literal binary) (literal text))]) -> (values list)]
                 [([p (or path string)] [mode (or (literal binary) (literal text))] [line-mode symbol])
                  -> (values list)]]
     [effects (read heap) (io external) (invoke-host)]
     [allocation may] [raises may] [termination may-diverge]]

    [(open-input-file)
     [wasm-call pad-missing]
     [signatures [([p (or path string)]) -> (values input-port)]
                 [([p (or path string)] [mode (or (literal binary) (literal text))]) -> (values input-port)]
                 [([p (or path string)] [mode (or (literal binary) (literal text))] [for-module? any])
                  -> (values input-port)]]
     [effects (read heap) (io external) (invoke-host)]
     [allocation (fresh mutable)] [raises may] [termination may-diverge]]

    [(open-output-file)
     [wasm-call pad-missing]
     [signatures [([p (or path string)]) -> (values output-port)]
                 [([p (or path string)] [mode symbol]) -> (values output-port)]
                 [([p (or path string)] [mode symbol] [exists symbol]) -> (values output-port)]
                 [([p (or path string)] [mode symbol] [exists symbol] [permissions (or false exact-nonnegative-integer)])
                  -> (values output-port)]
                 [([p (or path string)] [mode symbol] [exists symbol] [permissions (or false exact-nonnegative-integer)]
                   [replace-permissions? any]) -> (values output-port)]]
     [effects (read heap) (io external) (invoke-host)]
     [allocation (fresh mutable)] [raises may] [termination may-diverge]]

    [(file-position*)
     [signatures [([port port]) -> (values (or fixnum false))]]
     [effects (read ports)] [allocation none] [raises may]
     [notes "The helper checks the closed flag and reads the input or output cursor."]]

    [(call-with-input-file call-with-input-file*)
     [wasm-call pad-missing]
     [signatures [([p (or path string)] [consume procedure]) -> unknown]
                 [([p (or path string)] [consume procedure] [mode symbol]) -> unknown]]
     [effects (read heap) (write ports) (io external) (invoke-host) (invoke consume)]
     [allocation may] [raises may] [termination may-diverge]
     [notes "The callback receives the new port and supplies the full result."]]

    [(with-input-from-file)
     [wasm-call pad-missing]
     [signatures [([p (or path string)] [thunk procedure]) -> unknown]
                 [([p (or path string)] [thunk procedure] [mode symbol]) -> unknown]]
     [effects (read heap) (write ports) (read parameters) (write parameters) (io external)
              (invoke-host) (invoke thunk)]
     [allocation may] [raises may] [termination may-diverge]]

    [(call-with-output-file call-with-output-file*)
     [signatures [([p (or path string)] [produce procedure]) -> unknown]
                 [([p (or path string)] [produce procedure] [option1 any]) -> unknown]
                 [([p (or path string)] [produce procedure] [option1 any] [option2 any]) -> unknown]
                 [([p (or path string)] [produce procedure] [option1 any] [option2 any] [option3 any]) -> unknown]
                 [([p (or path string)] [produce procedure] [option1 any] [option2 any] [option3 any] [option4 any])
                  -> unknown]]
     [effects (read heap) (write ports) (io external) (invoke-host) (invoke produce)]
     [allocation may] [raises may] [termination may-diverge]]

    [(with-output-to-file)
     [signatures [([p (or path string)] [thunk procedure]) -> unknown]
                 [([p (or path string)] [thunk procedure] [option1 any]) -> unknown]
                 [([p (or path string)] [thunk procedure] [option1 any] [option2 any]) -> unknown]
                 [([p (or path string)] [thunk procedure] [option1 any] [option2 any] [option3 any]) -> unknown]
                 [([p (or path string)] [thunk procedure] [option1 any] [option2 any] [option3 any] [option4 any])
                  -> unknown]]
     [effects (read heap) (write ports) (read parameters) (write parameters) (io external)
              (invoke-host) (invoke thunk)]
     [allocation may] [raises may] [termination may-diverge]]

    [(display-to-file)
     [wasm-call pad-missing]
     [signatures [([value any] [p (or path string)]) -> (values void)]
                 [([value any] [p (or path string)] [mode symbol]) -> (values void)]
                 [([value any] [p (or path string)] [mode symbol] [exists symbol]) -> (values void)]]
     [effects (read heap) (read parameters) (write ports) (io external) (invoke-host) (invoke-stored-procedure)]
     [allocation may] [raises may] [termination may-diverge]]

    [(display-lines-to-file)
     [wasm-call pad-missing]
     [signatures [([values-list list] [p (or path string)]) -> (values void)]
                 [([values-list list] [p (or path string)] [separator any]) -> (values void)]
                 [([values-list list] [p (or path string)] [separator any] [mode symbol]) -> (values void)]
                 [([values-list list] [p (or path string)] [separator any] [mode symbol] [exists symbol]) -> (values void)]]
     [effects (read heap) (read parameters) (write ports) (io external) (invoke-host) (invoke-stored-procedure)]
     [allocation may] [raises may] [termination may-diverge]]

    [(make-temporary-directory)
     [wasm-call pad-missing]
     [signatures [() -> (values path)] [([template string]) -> (values path)]
                 [([template string] [base (or path string false)]) -> (values path)]]
     [effects (read heap) (read runtime-state) (write runtime-state) (io external) (invoke-host)]
     [allocation may] [raises may] [termination may-diverge]]

    [(make-temporary-directory*)
     [wasm-call pad-missing]
     [signatures [([prefix bytes] [suffix bytes]) -> (values path)]
                 [([prefix bytes] [suffix bytes] [base (or path string false)]) -> (values path)]]
     [effects (read heap) (read runtime-state) (write runtime-state) (io external) (invoke-host)]
     [allocation may] [raises may] [termination may-diverge]]

    [(make-temporary-file)
     [wasm-call pad-missing]
     [signatures [() -> (values path)] [([template string]) -> (values path)]
                 [([template string] [copy-from (or path string false (literal directory))]) -> (values path)]
                 [([template string] [copy-from (or path string false (literal directory))] [base (or path string false)])
                  -> (values path)]]
     [effects (read heap) (read runtime-state) (write runtime-state) (io external) (invoke-host)]
     [allocation may] [raises may] [termination may-diverge]]

    [(make-temporary-file*)
     [wasm-call pad-missing]
     [signatures [([prefix bytes] [suffix bytes]) -> (values path)]
                 [([prefix bytes] [suffix bytes] [copy-from (or path string false)]) -> (values path)]
                 [([prefix bytes] [suffix bytes] [copy-from (or path string false)] [base (or path string false)])
                  -> (values path)]]
     [effects (read heap) (read runtime-state) (write runtime-state) (io external) (invoke-host)]
     [allocation may] [raises may] [termination may-diverge]]

    ;; Text primitives with local scans, imported Unicode operations and bootstrap regexp support.
    [(string-prefix? string-suffix? string-contains?)
     [signatures [([text string] [part string]) -> (values boolean)]]
     [effects (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [([string-find single-result])
     [signatures [([text string] [part string]) -> (values (or fixnum false))]]
     [effects (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [(string-take string-drop string-take-right string-drop-right)
     [signatures [([text string] [count exact-nonnegative-integer]) -> (values mutable-string)
                  [requires (string-count-in-range text count)]]]
     [effects (read heap)] [allocation (fresh mutable)] [raises checks-only] [termination guaranteed]]

    [(string-upcase string-downcase string-foldcase string-titlecase)
     [signatures [([text string]) -> (values mutable-string)]]
     [effects (read heap) (read external) (invoke-host)]
     [allocation (fresh mutable)] [raises may] [termination may-diverge]
     [notes "The Wasm loop delegates Unicode character conversion or classification to the host."]]

    [(string-ci<? string-ci<=? string-ci>? string-ci>=?)
     [signatures [([only string]) -> (values (literal #t)) [effects none]
                  [allocation none] [raises checks-only] [termination guaranteed]]
                 [([first string] [second string] #:rest [rest string]) -> (values boolean)
                  [effects (read heap) (read external) (invoke-host)]
                  [allocation may] [raises may] [termination may-diverge]]]
     [notes "A comparison folds codepoints through the host Unicode helper."]]

    [(string-join)
     [signatures [([strings list]) -> (values string)]
                 [([strings list] [separator string]) -> (values string)]]
     [effects (read heap)] [allocation may] [raises may]
     [notes "The target validates each list element and can return a shared empty string."]]

    [(bytes-join)
     [signatures [([byte-strings list] [separator bytes]) -> (values bytes)]]
     [effects (read heap)] [allocation may] [raises may]
     [notes "The target validates each list element and can return a shared empty byte string."]]

    [(string-replace)
     [signatures [([text string] [from string] [to string]) -> (values mutable-string)]
                 [([text string] [from string] [to string] [all? boolean]) -> (values mutable-string)]]
     [effects (read heap)] [allocation (fresh mutable)] [raises may] [termination guaranteed]]

    [(string-split)
     [wasm-call pad-missing]
     [signatures [([text string]) -> (values list)]
                 [([text string] [separator string]) -> (values list)]
                 [([text string] [separator string] [trim? any]) -> (values list)]
                 [([text string] [separator string] [trim? any] [repeat? any]) -> (values list)]]
     [effects (read heap)] [allocation may] [raises checks-only] [termination guaranteed]]

    [(string-trim-left string-trim-right)
     [signatures [([text string] [separator (or char false)]) -> (values string)]]
     [effects (read heap)] [allocation may] [raises checks-only] [termination guaranteed]]

    [(string-trim)
     [wasm-call pad-missing]
     [signatures [([text string]) -> (values string)]
                 [([text string] [separator string]) -> (values string)]
                 [([text string] [separator string] [left? any]) -> (values string)]
                 [([text string] [separator string] [left? any] [right? any]) -> (values string)]
                 [([text string] [separator string] [left? any] [right? any] [repeat? any]) -> (values string)]]
     [effects (read heap)] [allocation may] [raises checks-only] [termination guaranteed]
     [notes "An empty explicit separator returns promptly, including with repeated trimming enabled."]]

    [([number->string single-result])
     [signatures [([n number]) -> (values string)]
                 [([n number] [radix exact-integer]) -> (values string)]]
     [effects (read external) (invoke-host)] [allocation may] [raises may] [termination may-diverge]
     [notes "Formatting flonums can use the JavaScript bridge."]]

    [(string->number)
     [wasm-call pad-missing]
     [signatures [([text string]) -> (values (or number false))]
                 [([text string] [radix exact-integer]) -> (values (or number false))]
                 [([text string] [radix exact-integer] [convert-mode symbol]) -> (values (or number false))]
                 [([text string] [radix exact-integer] [convert-mode symbol] [decimal-mode symbol])
                  -> (values (or number false))]
                 [([text string] [radix exact-integer] [convert-mode symbol] [decimal-mode symbol] [single-mode symbol])
                  -> (values (or number false))]]
     [effects (read heap) (read external) (invoke-host)] [allocation may] [raises may] [termination may-diverge]
     [notes "The polar-number path can call the host cosine and sine methods."]]

    [(external-number->flonum)
     [signatures [([v external]) -> (values (or flonum false))]]
     [effects (read external) (invoke-host)] [allocation may] [raises may] [termination may-diverge]]

    [(external-string->string)
     [signatures [([v external]) -> (values (or string false))]]
     [effects (read external) (invoke-host)] [allocation may] [raises may] [termination may-diverge]]

    [(regexp pregexp webracket-literal-regexp webracket-literal-pregexp)
     [signatures [([source string]) -> (values regexp-value)]]
     [effects none] [allocation may] [raises checks-only] [termination guaranteed]
     [notes "The core helper stores a pattern source and tag for bootstrap matching."]]

    [(byte-regexp byte-pregexp webracket-literal-byte-regexp webracket-literal-byte-pregexp)
     [signatures [([source bytes]) -> (values regexp-value)]]
     [effects none] [allocation may] [raises checks-only] [termination guaranteed]
     [notes "The core helper stores a byte pattern source and tag for bootstrap matching."]]

    [(regexp-match)
     [signatures [([pattern regexp-value] [input (or string bytes)]) -> (values (or list false))]]
     [effects (read heap)] [allocation may] [raises checks-only] [termination guaranteed]]

    [(regexp-match-positions)
     [signatures [([pattern regexp-value] [input string]) -> (values (or list false))]]
     [effects (read heap)] [allocation may] [raises checks-only] [termination guaranteed]]

    [(regexp-match?)
     [signatures [([pattern regexp-value] [input (or string bytes)]) -> (values boolean)]]
     [effects (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [(regexp-replace)
     [wasm-call pad-missing #:arity-error runtime]
     [signatures [([pattern (or regexp-value string bytes)] [input (or string bytes)] [replacement (or string bytes procedure)])
                  -> (values (or string bytes))]
                 [([pattern (or regexp-value string bytes)] [input (or string bytes)] [replacement (or string bytes procedure)]
                   [prefix bytes]) -> (values (or string bytes))]]
     [effects (read heap)] [allocation may] [raises may] [termination guaranteed]
     [notes "The core subset uses string replacement. It preserves the input for other replacement shapes."]]

    [(regexp-replace*)
     [signatures [([pattern (or regexp-value string bytes)] [input (or string bytes)] [replacement (or string bytes procedure)]
                   #:rest [options any]) -> (values (or string bytes))]]
     [effects (read heap)] [allocation may] [raises may] [termination guaranteed]
     [notes "The core subset uses string replacement. It preserves the input for other replacement shapes."]]

    ;; Continuations and runtime dispatch. Several entry points forward a callback's full result.
    [(call-with-continuation-barrier)
     [signatures [([thunk procedure]) -> unknown]]
     [effects (read heap) (invoke thunk)] [allocation may] [raises may] [termination may-diverge]]

    [(call-with-escape-continuation)
     [signatures [([proc procedure]) -> unknown]]
     [effects (read heap) (control continuations) (invoke proc)]
     [allocation may] [raises may] [termination may-diverge]]

    [(call-with-exception-handler)
     [signatures [([handler procedure] [thunk procedure]) -> unknown]]
     [effects (read heap) (control continuations) (invoke handler) (invoke thunk)]
     [allocation may] [raises may] [termination may-diverge]]

    [(dynamic-wind)
     [signatures [([before procedure] [body procedure] [after procedure]) -> unknown]]
     [effects (read heap) (invoke before) (invoke body) (invoke after)]
     [allocation may] [raises may] [termination may-diverge]]

    [(catch)
     [signatures [([matches? procedure] [handler procedure] [thunk procedure]) -> unknown]]
     [effects (read heap) (control continuations) (invoke matches?) (invoke handler) (invoke thunk)]
     [allocation may] [raises may] [termination may-diverge]]

    [(catch*)
     [signatures [([predicates list] [handlers list] [thunk procedure]) -> unknown]]
     [effects (read heap) (control continuations) (invoke-stored-procedure) (invoke thunk)]
     [allocation may] [raises may] [termination may-diverge]]

    [(call-with-immediate-continuation-mark)
     [wasm-call pad-missing]
     [signatures [([key any] [receive procedure]) -> unknown]
                 [([key any] [receive procedure] [fallback any]) -> unknown]]
     [effects (read heap) (invoke receive)] [allocation may] [raises may] [termination may-diverge]
     [notes "The target passes the fallback value to the procedure."]]

    [(continuation-mark-set-first)
     [wasm-call pad-missing]
     [signatures [([marks (or false continuation-mark-set)] [key any]) -> (values any)]
                 [([marks (or false continuation-mark-set)] [key any] [fallback any]) -> (values any)]
                 [([marks (or false continuation-mark-set)] [key any] [fallback any] [tag continuation-prompt-tag])
                  -> (values any)]]
     [effects (read parameters)] [allocation none] [raises checks-only] [termination guaranteed]
     [notes "The parameterization key returns the active value. Other keys return the fallback."]]

    [(extend-parameterization)
     [signatures [([base any] #:rest [bindings any]) -> (values parameterization)
                  [requires (even-key-value-count bindings)]]]
     [effects (read heap) (read runtime-state)]
     [allocation may] [raises may]
     [notes "Builds a new overlay and applies the known parameters' built-in guards."]]

    [(cache-configuration)
     [signatures [([slot exact-nonnegative-integer] [compute procedure]) -> unknown]]
     [effects (read heap) (read runtime-state) (write runtime-state) (invoke compute)]
     [allocation may] [raises may] [termination may-diverge]
     [notes "The target uses eight slots and stores the full result of the callback the first time a slot is used."]]

    [(check-range)
     [signatures [([start real] [end real] [step real]) -> (values void)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]]

    [(check-range-generic)
     [signatures [([who any] [start real] [end real] [step real]) -> (values void)]]
     [effects none] [allocation none] [raises checks-only] [termination guaranteed]
     [notes "These checks validate the three operands as real numbers."]]

    [(compile-linklet)
     [wasm-call pad-missing]
     [signatures [([body any]) -> (values (or linklet false))]
                 [([body any] [info any]) -> (values (or linklet false))]
                 [([body any] [info any] [keys any]) -> (values (or linklet false) #:rest any)]
                 [([body any] [info any] [keys any] [get-import any])
                  -> (values (or linklet false) #:rest any)]
                 [([body any] [info any] [keys any] [get-import any] [options any])
                  -> (values (or linklet false) #:rest any)]]
     [effects (read heap)] [allocation may] [raises checks-only]
     [notes "The target constructs an interpreted linklet or returns false. A non-false key argument adds a second result. Import traversal needs a finite pair chain."]]

    [(instantiate-linklet)
     [signatures [([linklet linklet] [imports list]) -> (values instance)]
                 [([linklet linklet] [imports list] [target (or false instance)]) -> unknown]
                 [([linklet linklet] [imports list] [target (or false instance)] [use-prompt? any]) -> unknown]]
     [effects (read heap) (write heap) (invoke-stored-procedure)]
     [allocation may] [raises may] [termination may-diverge]
     [notes "Instantiation can execute compiled linklet code and update instance slots. A supplied instance exposes the code's result."]]

    [(module-call-with-prompt)
     [signatures [([thunk any] #:rest [args any]) -> never]]
     [effects (read runtime-state) (write runtime-state) (control continuations)]
     [allocation may] [raises may] [termination guaranteed]
     [notes "The target raises an unsupported-operation exception."]]

    [(dynamic-require)
     [wasm-call pad-missing #:arity-error runtime]
     [signatures [([module-path any] [export any]) -> never
                  [effects (read runtime-state) (write runtime-state) (control continuations)]
                  [allocation may] [raises may] [termination guaranteed]]
                 [([module-path any] [export any] [failure (or false procedure)]) -> unknown
                  [effects (read heap) (read runtime-state) (write runtime-state)
                           (control continuations) (invoke failure)]
                  [allocation may] [raises may] [termination may-diverge]]]
     [notes "The target raises an unsupported-operation exception or forwards the supplied fallback thunk's result."]]

    [(module-name-fixup module-path-fixup)
     [signatures [([source any] [path list]) -> (values (or path symbol pair))]]
     [effects (read heap)] [allocation may] [raises may]
     [notes "The recursive pass normalizes a path, symbol or submodule chain and can fall back to top-level."]]

    [(primitive-table)
     [wasm-call pad-missing #:arity-error runtime]
     [signatures [([name symbol]) -> (values any)]
                 [([name symbol] [table any]) -> (values void)]]
     [effects (read heap) (read runtime-state) (write runtime-state)]
     [allocation may] [raises checks-only] [termination guaranteed]]

    [(checked-procedure-check-and-extract)
     [signatures [([descriptor struct-type] [v any] [fallback procedure] [arg1 any] [arg2 any]) -> unknown]]
     [effects (read heap) (invoke-stored-procedure) (invoke fallback)]
     [allocation may] [raises may] [termination may-diverge]]

    [(custom-print-quotable-accessor)
     [wasm-call pad-missing]
     [signatures [([value any]) -> (values any)]
                 [([value any] [fallback any]) -> (values any)]]
     [effects (read heap)] [allocation may] [raises may]
     [notes "The helper looks up the property and can return the supplied fallback value."]]

    [(custom-write-accessor)
     [wasm-call pad-missing #:arity-error runtime]
     [signatures [([value any]) -> (values any)]
                 [([value any] [fallback any]) -> (values any)]]
     [effects (read heap)] [allocation may] [raises may]
     [notes "The helper looks up the property and can return the supplied fallback value."]]

    [(object-name)
     [signatures [([v any]) -> unknown]]
     [effects (read heap) (invoke-stored-procedure)]
     [allocation may] [raises may] [termination may-diverge]
     [notes "The procedure-valued object-name property supplies the full result."]]

    [(procedure->external)
     [signatures [([proc procedure]) -> (values external)]]
     [effects (read heap) (read runtime-state) (write runtime-state) (read external) (invoke-host)]
     [allocation may] [raises may] [termination may-diverge]]

    [(unsafe-ffi-primitive)
     [signatures [([name symbol]) -> (values procedure)]]
     [effects (read heap) (read runtime-state) (write runtime-state)]
     [allocation may] [raises may]
     [notes "The generated initialization code populates the registry. A missing name raises."]]

    ;; Ports, printing and serialization.
    [(display displayln)
     [wasm-call pad-missing]
     [signatures [([v any]) -> (values void)]
                 [([v any] [out output-port]) -> (values void)]]
     [effects (read heap) (read parameters) (read ports) (write ports) (io ports)
              (invoke-stored-procedure) (invoke-host)]
     [allocation may] [raises may] [termination may-diverge]]

    [(format)
     [signatures [([pattern string] #:rest [args any]) -> (values immutable-string)]]
     [effects (read heap) (read parameters) (invoke-stored-procedure) (invoke-host)]
     [allocation may] [raises may] [termination may-diverge]]

    [([fprintf single-result])
     [signatures [([out output-port] [pattern string] #:rest [args any]) -> (values void)]]
     [effects (read heap) (read parameters) (read ports) (write ports) (io ports)
              (invoke-stored-procedure) (invoke-host)]
     [allocation may] [raises may] [termination may-diverge]]

    [([print-values refuse-single-result])
     [signatures [(#:rest [args any]) -> (same-values args)]]
     [effects (read parameters) (read heap) (invoke-stored-procedure)]
     [allocation may] [raises may] [termination may-diverge]
     [notes "The active printer receives the values before the helper returns them all."]]

    [(js-log)
     [signatures [([v any]) -> (values void)]]
     [effects (read heap) (read parameters) (io external) (invoke-host) (invoke-stored-procedure)]
     [allocation may] [raises may] [termination may-diverge]]

    [([port-display-handler single-result] [port-write-handler single-result])
     [wasm-call pad-missing]
     [signatures [([out output-port]) -> (values procedure)
                  [effects (read heap) (read runtime-state)]]
                 [([out output-port] [handler procedure]) -> (values void)
                  [effects (read heap)]]]
     [allocation may] [raises may]
     [notes "The compatibility getter returns the default. The setter validates its arguments and returns void."]]

    [([port-print-handler single-result])
     [wasm-call pad-missing]
     [signatures [([out output-port]) -> (values procedure)
                  [effects (read heap) (read runtime-state)]]
                 [([out output-port] [handler procedure]) -> (values void)
                  [effects (read heap) (write runtime-state)]]]
     [allocation may] [raises may]
     [notes "The target stores a shared print handler in a runtime global."]]

    [(call-with-output-string)
     [signatures [([produce procedure]) -> (values mutable-string)]]
     [effects (read heap) (read ports) (invoke produce)]
     [allocation may] [raises may] [termination may-diverge]]

    [(make-input-port)
     [signatures [([name any] [read any] [peek any] [close procedure]) -> (values input-port)]
                 [([name any] [read any] [peek any] [close procedure] [progress any]) -> (values input-port)]
                 [([name any] [read any] [peek any] [close procedure] [progress any] [commit any]) -> (values input-port)]
                 [([name any] [read any] [peek any] [close procedure] [progress any] [commit any] [location any])
                  -> (values input-port)]
                 [([name any] [read any] [peek any] [close procedure] [progress any] [commit any] [location any]
                   [count-lines any]) -> (values input-port)]
                 [([name any] [read any] [peek any] [close procedure] [progress any] [commit any] [location any]
                   [count-lines any] [initial-position any]) -> (values input-port)]
                 [([name any] [read any] [peek any] [close procedure] [progress any] [commit any] [location any]
                   [count-lines any] [initial-position any] [buffer-mode any]) -> (values input-port)]]
     [effects (read heap)] [allocation (fresh mutable)] [raises may]
     [notes "The constructor validates and stores the port procedures."]]

    [(make-output-port)
     [signatures [([name any] [ready any] [write any] [close procedure]) -> (values output-port)]
                 [([name any] [ready any] [write any] [close procedure] [write-special any]) -> (values output-port)]
                 [([name any] [ready any] [write any] [close procedure] [write-special any] [write-evt any])
                  -> (values output-port)]
                 [([name any] [ready any] [write any] [close procedure] [write-special any] [write-evt any]
                   [write-special-evt any]) -> (values output-port)]
                 [([name any] [ready any] [write any] [close procedure] [write-special any] [write-evt any]
                   [write-special-evt any] [location any]) -> (values output-port)]
                 [([name any] [ready any] [write any] [close procedure] [write-special any] [write-evt any]
                   [write-special-evt any] [location any] [count-lines any]) -> (values output-port)]
                 [([name any] [ready any] [write any] [close procedure] [write-special any] [write-evt any]
                   [write-special-evt any] [location any] [count-lines any] [initial-position any])
                  -> (values output-port)]
                 [([name any] [ready any] [write any] [close procedure] [write-special any] [write-evt any]
                   [write-special-evt any] [location any] [count-lines any] [initial-position any] [buffer-mode any])
                  -> (values output-port)]]
     [effects (read heap)] [allocation (fresh mutable)] [raises may]
     [notes "The constructor validates and stores the port procedures."]]

    [(read)
     [wasm-call pad-missing #:arity-error runtime]
     [signatures [() -> never] [([in input-port]) -> never]]
     [effects (read heap) (read runtime-state) (write runtime-state) (control continuations)]
     [allocation may] [raises may] [termination guaranteed]
     [notes "The core entry raises an unsupported-operation exception."]]

    [(read-syntax)
     [wasm-call pad-missing #:arity-error runtime]
     [signatures [() -> never] [([source any]) -> never] [([source any] [in input-port]) -> never]]
     [effects (read heap) (read runtime-state) (write runtime-state) (control continuations)]
     [allocation may] [raises may] [termination guaranteed]
     [notes "The core entry raises an unsupported-operation exception."]]

    [(read-byte-or-special)
     [wasm-call pad-missing]
     [signatures [() -> (values (or byte eof false))]
                 [([in input-port]) -> (values (or byte eof false))]
                 [([in input-port] [wrap any]) -> (values (or byte eof false))]
                 [([in input-port] [wrap any] [source any]) -> (values (or byte eof false))]]
     [effects (read heap) (read ports) (write ports) (read parameters) (io ports) (invoke-stored-procedure)]
     [allocation may] [raises may] [termination may-diverge]]

    [(read-char-or-special)
     [wasm-call pad-missing]
     [signatures [() -> (values (or char eof false))]
                 [([in input-port]) -> (values (or char eof false))]
                 [([in input-port] [wrap any]) -> (values (or char eof false))]
                 [([in input-port] [wrap any] [source any]) -> (values (or char eof false))]]
     [effects (read heap) (read ports) (write ports) (read parameters) (io ports) (invoke-stored-procedure)]
     [allocation may] [raises may] [termination may-diverge]]

    [(peek-byte-or-special)
     [wasm-call pad-missing]
     [signatures [() -> (values (or byte eof false))]
                 [([in input-port]) -> (values (or byte eof false))]
                 [([in input-port] [skip exact-nonnegative-integer]) -> (values (or byte eof false))]
                 [([in input-port] [skip exact-nonnegative-integer] [progress any]) -> (values (or byte eof false))]
                 [([in input-port] [skip exact-nonnegative-integer] [progress any] [wrap any])
                  -> (values (or byte eof false))]
                 [([in input-port] [skip exact-nonnegative-integer] [progress any] [wrap any] [source any])
                  -> (values (or byte eof false))]]
     [effects (read heap) (read ports) (read parameters) (io ports) (invoke-stored-procedure)]
     [allocation may] [raises may] [termination may-diverge]]

    [(peek-char-or-special)
     [wasm-call pad-missing]
     [signatures [() -> (values (or char eof false))]
                 [([in input-port]) -> (values (or char eof false))]
                 [([in input-port] [skip exact-nonnegative-integer]) -> (values (or char eof false))]
                 [([in input-port] [skip exact-nonnegative-integer] [wrap any]) -> (values (or char eof false))]
                 [([in input-port] [skip exact-nonnegative-integer] [wrap any] [source any])
                  -> (values (or char eof false))]]
     [effects (read heap) (read ports) (read parameters) (io ports) (invoke-stored-procedure)]
     [allocation may] [raises may] [termination may-diverge]]

    [(reset-current-error-port! reset-current-input-port! reset-current-output-port!)
     [signatures [() -> (values void)]]
     [effects (write parameters)] [allocation may] [raises checks-only] [termination guaranteed]]

    [(s-exp->fasl)
     [signatures [([value any]) -> (values mutable-bytes)]
                 [([value any] [out (or false output-string-port)]) -> (values (or mutable-bytes void))
                  [effects (read heap) (write ports)]]]
     [effects (read heap)] [allocation may] [raises may]
     [notes "Serializing to the default temporary port yields a byte string. An explicit output string port receives the bytes."]]

    [(fasl->s-exp)
     [signatures [([data bytes]) -> (values any)]]
     [effects (read heap) (read runtime-state) (write runtime-state)]
     [allocation may] [raises may]
     [notes "Decoding allocates composite values and can intern identifiers."]]

    ;; Exception-reporting primitives have no normal return.
    [([raise-argument-error single-result-or-nonreturn])
     [signatures [([who any] [expected any] [value-or-position any] #:rest [args any]) -> never]]
     [effects (read heap) (read parameters) (read runtime-state) (write runtime-state)
              (invoke-stored-procedure) (invoke-host) (control continuations)]
     [allocation may] [raises may] [termination may-diverge]]

    [([raise-argument-error* single-result-or-nonreturn])
     [signatures [([who any] [realm any] [expected any] [value-or-position any] #:rest [args any]) -> never]]
     [effects (read heap) (read parameters) (read runtime-state) (write runtime-state)
              (invoke-stored-procedure) (invoke-host) (control continuations)]
     [allocation may] [raises may] [termination may-diverge]]

    [([raise-arguments-error single-result-or-nonreturn])
     [signatures [([who any] [message any] #:rest [fields any]) -> never]]
     [effects (read heap) (read parameters) (read runtime-state) (write runtime-state)
              (invoke-stored-procedure) (invoke-host) (control continuations)]
     [allocation may] [raises may] [termination may-diverge]]

    [([error single-result-or-nonreturn])
     [signatures [([message any] #:rest [args any]) -> never]]
     [effects (read heap) (read parameters) (read runtime-state) (write runtime-state)
              (invoke-stored-procedure) (invoke-host) (control continuations)]
     [allocation may] [raises may] [termination may-diverge]]

    [(match:error)
     [signatures [([value any] [locations any] [name any]) -> never]]
     [effects (read heap) (read parameters) (read runtime-state) (write runtime-state)
              (invoke-stored-procedure) (invoke-host) (control continuations)]
     [allocation may] [raises may] [termination may-diverge]]

    [(raise-binding-result-arity-error raise-definition-result-arity-error)
     [signatures [([expected any] [args any]) -> never]]
     [effects (read heap) (read parameters) (read runtime-state) (write runtime-state)
              (invoke-stored-procedure) (invoke-host) (control continuations)]
     [allocation may] [raises may] [termination may-diverge]]

    [(raise-read-eof-error raise-read-error)
     [wasm-call pad-missing]
     [signatures [([message string] [source any] [line (or false exact-nonnegative-integer)]
                   [column (or false exact-nonnegative-integer)] [position (or false exact-nonnegative-integer)]
                   [span (or false exact-nonnegative-integer)]) -> never]
                 [([message string] [source any] [line (or false exact-nonnegative-integer)]
                   [column (or false exact-nonnegative-integer)] [position (or false exact-nonnegative-integer)]
                   [span (or false exact-nonnegative-integer)] [extra-srclocs list]) -> never]]
     [effects (read heap) (read runtime-state) (write runtime-state) (control continuations)]
     [allocation may] [raises may]
     [notes "The helpers validate source-location fields and build their respective read exceptions."]]

    [(raise-unbound-variable-reference)
     [signatures [([name symbol]) -> never]]
     [effects (read heap) (read runtime-state) (write runtime-state) (control continuations)]
     [allocation may] [raises may] [termination guaranteed]]

    [(do-raise-syntax-error)
     [signatures [([who any] [constructor procedure] [name (or symbol false)] [message string]
                   [form any] [sub-form any] [extra-syntax list] [suffix any]) -> never]]
     [effects (read heap) (read parameters) (read runtime-state) (write runtime-state)
              (invoke-stored-procedure) (invoke-host) (invoke constructor) (control continuations)]
     [allocation may] [raises may] [termination may-diverge]]

    ;; Hash traversal and direct memory access.
    [(hash-map/copy)
     [signatures [([table hash] [transform procedure]) -> (values hash)]
                 [([table hash] [transform procedure] [kind symbol]) -> (values hash)]]
     [effects (read heap) (invoke transform) (invoke-stored-procedure)]
     [allocation may] [raises may] [termination may-diverge]]

    [(mutable-hash-iterate-first)
     [signatures [([table hash]) -> (values (or fixnum pair false))]]
     [effects (read heap)] [allocation may] [raises checks-only] [termination guaranteed]
     [notes "The cursor is an index for mutable tables or a chain of entries for immutable tables."]]

    [(mutable-hash-iterate-next)
     [signatures [([table hash] [cursor (or exact-nonnegative-integer pair)])
                  -> (values (or fixnum pair false))]]
     [effects (read heap)] [allocation may] [raises may]
     [notes "The cursor type depends on the table representation."]]

    [(mutable-hash-iterate-key mutable-hash-iterate-value)
     [wasm-call pad-missing #:arity-error runtime]
     [signatures [([table hash] [cursor (or exact-nonnegative-integer pair)]) -> (values any)]
                 [([table hash] [cursor (or exact-nonnegative-integer pair)] [fallback any]) -> (values any)]]
     [effects (read heap)] [allocation may] [raises may]
     [notes "An immutable-table cursor must describe an entry usable by the internal iterator."]]

    [(mutable-hash-iterate-pair)
     [wasm-call pad-missing #:arity-error runtime]
     [signatures [([table hash] [cursor (or exact-nonnegative-integer pair)]) -> (values pair)]
                 [([table hash] [cursor (or exact-nonnegative-integer pair)] [fallback any]) -> (values pair)]]
     [effects (read heap)] [allocation may] [raises may]
     [notes "The mutable-table path builds a pair even when using the fallback. The internal immutable path expects an entry."]]

    [(mutable-hash-iterate-key+value)
     [wasm-call pad-missing #:arity-error runtime]
     [signatures [([table hash] [cursor (or exact-nonnegative-integer pair)]) -> (values any any)]
                 [([table hash] [cursor (or exact-nonnegative-integer pair)] [fallback any]) -> (values any any)]]
     [effects (read heap)] [allocation may] [raises may]
     [notes "The mutable-table path returns two fallback values when the supplied index is absent."]]

    [(unsafe-immutable-hash-iterate-first)
     [signatures [([table immutable-hash]) -> (values (or pair false))]]
     [effects (read heap)] [allocation may] [raises checks-only] [termination guaranteed]]

    [(unsafe-immutable-hash-iterate-next)
     [signatures [([table immutable-hash] [cursor pair]) -> (values (or pair false))]]
     [effects (read heap)] [allocation may] [raises may]
     [notes "The internal cursor comes from a traversal of an immutable table."]]

    [(unsafe-immutable-hash-iterate-key unsafe-immutable-hash-iterate-value)
     [signatures [([table immutable-hash] [cursor pair]) -> (values any)]]
     [effects (read heap)] [allocation may] [raises may]
     [notes "The internal cursor supplies the entry. Some hash kinds allocate an adapter."]]

    [(unsafe-immutable-hash-iterate-pair)
     [signatures [([table immutable-hash] [cursor pair]) -> (values pair)]]
     [effects (read heap)] [allocation may] [raises may]]

    [([unsafe-immutable-hash-iterate-key+value refuse-single-result])
     [signatures [([table immutable-hash] [cursor pair]) -> (values any any)]]
     [effects (read heap)] [allocation may] [raises may]]

    [([unsafe-struct*-ref single-result] unsafe-struct-ref)
     [signatures [([v struct] [index fixnum]) -> (values any)
                  [requires (struct-field-index-in-range v index)]]]
     [effects (read heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [([unsafe-struct*-set! single-result] unsafe-struct-set!)
     [signatures [([v struct] [index fixnum] [field any]) -> (values void)
                  [requires (struct-field-index-in-range v index)]]]
     [effects (write heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [(unsafe-struct*-cas!)
     [signatures [([v struct] [index fixnum] [old any] [new any]) -> (values boolean)
                  [requires (struct-field-index-in-range v index)]]]
     [effects (read heap) (write heap)] [allocation none] [raises checks-only] [termination guaranteed]]

    [([unsafe-vector-copy single-result])
     [wasm-call pad-missing]
     [signatures [([v vector]) -> (values mutable-vector) [raises checks-only] [termination guaranteed]]
                 [([v vector] [start exact-nonnegative-integer]) -> (values mutable-vector) [raises may]]
                 [([v vector] [start exact-nonnegative-integer] [end exact-nonnegative-integer])
                  -> (values mutable-vector) [raises may]]]
     [effects (read heap)] [allocation (fresh mutable)]
     [notes "The unsafe binding shares the checked vector copy helper."]]

    [(unsafe-make-struct-type-property/guard-calls-no-arguments)
     [wasm-call pad-missing]
     [signatures [([name symbol]) -> (values struct-type-property procedure procedure)]
                 [([name symbol] [guard (or false symbol procedure)]) -> (values struct-type-property procedure procedure)]
                 [([name symbol] [guard (or false symbol procedure)] [supers list])
                  -> (values struct-type-property procedure procedure)]
                 [([name symbol] [guard (or false symbol procedure)] [supers list] [can-impersonate? any])
                  -> (values struct-type-property procedure procedure)]
                 [([name symbol] [guard (or false symbol procedure)] [supers list] [can-impersonate? any]
                   [accessor-name (or false symbol)]) -> (values struct-type-property procedure procedure)]
                 [([name symbol] [guard (or false symbol procedure)] [supers list] [can-impersonate? any]
                   [accessor-name (or false symbol)] [contract-name (or false string symbol)])
                  -> (values struct-type-property procedure procedure)]
                 [([name symbol] [guard (or false symbol procedure)] [supers list] [can-impersonate? any]
                   [accessor-name (or false symbol)] [contract-name (or false string symbol)] [realm symbol])
                  -> (values struct-type-property procedure procedure)]]
     [effects (read heap) (read runtime-state) (write runtime-state)]
     [allocation may] [raises may]
     [notes "The helper delegates to the checked property factory, which constructs the descriptor, predicate, and accessor."]]

    [([floating-point-bytes->real single-result])
     [wasm-call pad-missing]
     [signatures [([data bytes]) -> (values flonum)]
                 [([data bytes] [big-endian? any]) -> (values flonum)]
                 [([data bytes] [big-endian? any] [start exact-nonnegative-integer]) -> (values flonum)]
                 [([data bytes] [big-endian? any] [start exact-nonnegative-integer] [end exact-nonnegative-integer])
                  -> (values flonum)]]
     [effects (read heap)] [allocation may] [raises may]
     [notes "The helper checks the bounds and accepts a four- or eight-byte span."]]

    [([real->floating-point-bytes single-result])
     [wasm-call pad-missing]
     [signatures [([n real] [size (or (literal 4) (literal 8))]) -> (values mutable-bytes)
                  [allocation (fresh mutable)] [raises checks-only] [termination guaranteed]]
                 [([n real] [size (or (literal 4) (literal 8))] [big-endian? any]) -> (values mutable-bytes)
                  [allocation (fresh mutable)] [raises checks-only] [termination guaranteed]]
                 [([n real] [size (or (literal 4) (literal 8))] [big-endian? any] [out (or false mutable-bytes)])
                  -> (values mutable-bytes) [effects (read heap) (write heap)]]
                 [([n real] [size (or (literal 4) (literal 8))] [big-endian? any] [out (or false mutable-bytes)]
                   [start exact-nonnegative-integer]) -> (values mutable-bytes) [effects (read heap) (write heap)]]]
     [effects none] [allocation may] [raises may]
     [notes "With a supplied buffer, the conversion writes into that buffer and returns it."]]

    [(unsafe-flrandom)
     [wasm-call pad-missing]
     [signatures [() -> (values flonum)] [([generator any]) -> (values flonum)]]
     [effects (read parameters) (read runtime-state) (read heap) (write heap)]
     [allocation may] [raises checks-only] [termination guaranteed]
     [notes "The target advances an explicit generator or the current generator."]]

    [(webracket-debug-allocation-budget! webracket-debug-invoke-budget!)
     [signatures [([budget fixnum]) -> (values void)]]
     [effects (write runtime-state)] [allocation may] [raises may]
     [notes "A positive budget requires the corresponding instrumentation mode."]]

    [(webracket-debug-allocation-counters)
     [signatures [() -> (values list)]]
     [effects (read runtime-state)] [allocation may] [raises checks-only] [termination guaranteed]]

    [([raise single-result-or-nonreturn])
     [signatures [([v any]) -> never]
                 [([v any] [barrier any]) -> never]]
     [effects (control continuations)] [allocation none] [raises may] [termination guaranteed]]))
