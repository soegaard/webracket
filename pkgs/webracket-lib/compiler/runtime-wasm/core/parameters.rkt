#lang racket

(provide compile-parameter-global-forms
         compile-parameter-global-names
         promoted-parameter-primitive-global-forms
         promoted-parameter-primitive-global-names
         parameter-runtime-string-constants
         parameter-runtime-symbol-constants
         compile-parameter-core-runtime-helper-forms
         compile-parameter-runtime-helper-forms
         current-security-guard-core-runtime-helper-forms
         current-security-guard-runtime-helper-forms
         current-custodian-core-runtime-helper-forms
         current-custodian-runtime-helper-forms
         current-pseudo-random-generator-core-runtime-helper-forms
         current-pseudo-random-generator-runtime-helper-forms
         current-environment-variables-runtime-helper-forms
         current-print-runtime-helper-forms
         current-readtable-core-runtime-helper-forms
         current-readtable-runtime-helper-forms
         current-read-interaction-runtime-helper-forms
         current-load-relative-directory-runtime-helper-forms
         parameterization-runtime-helper-forms
         namespace-parameter-core-runtime-helper-forms
         namespace-parameter-runtime-helper-forms
         parameterization-binding-runtime-helper-forms
         parameterization-binding-core-runtime-helper-forms
         parameter-core-runtime-helpers
         parameterization-call-runtime-helper-forms
         parameterization-global-forms
         parameterization-global-names
         parameterization-initializer-forms
         parameter-runtime-only-helpers
         parameter-width-core-runtime-helper-forms
         parameter-width-runtime-helper-forms
         parameter-error-rendering-core-runtime-helper-forms
         parameter-error-rendering-runtime-helper-forms
         parameter-directory-runtime-helper-forms
         environment-parameter-global-forms
         environment-parameter-global-names
         environment-parameter-initializer-forms
         error-rendering-handler-global-forms
         error-rendering-handler-global-names
         error-value-handler-late-initializer-forms
         error-syntax-handler-late-initializer-forms
         print-read-parameter-global-forms
         print-read-parameter-global-names
         print-read-parameter-late-initializer-forms
         reader-printer-policy-parameter-global-forms
         reader-printer-policy-parameter-global-names
         reader-printer-policy-parameter-primitive-global-forms
         reader-printer-policy-parameter-primitive-global-names
         reader-printer-policy-parameter-helper-forms)

(require "../core-helper.rkt")

;; parameter-runtime-string-constants : (listof (list/c symbol? string?))
;;   Declare string constants used by parameter and parameterization helpers.
(define parameter-runtime-string-constants
  '((parameter?        "parameter?")
    (parameterization? "parameterization?")
    (cache-configuration-index "(integer-in 0 7)")
    (current-print:procedure-arity-1 "(procedure-arity-includes/c 1)")
    (print-syntax-width-value "(or/c 0 +inf.0 (and/c exact-integer? (>=/c 3)))")
    (parameter-procedure-arity-2 "(procedure-arity-includes/c 2)")
    (parameter-target-machine "(or/c symbol? #f)")
    (parameter-load-relative-directory "(or/c (and/c path-string? complete-path?) #f)")
    (error-print-width-value "(and/c exact-integer? (>=/c 3))")
    (readtable-or-false "(or/c readtable? #f)")
    (current-environment-variables:environment-variables? "environment-variables?")))

;; parameter-runtime-symbol-constants : (listof symbol?)
;;   Declare symbols used by reader, printer, and compile parameters.
(define parameter-runtime-symbol-constants
  '(load-on-demand-enabled
    make-parameter
    call-with-parameterization-primitive-entry
    arg1-name
    arg1-debug-id
    read-square-bracket-as-paren
    read-curly-brace-as-paren
    read-square-bracket-with-tag
    read-curly-brace-with-tag
    read-accept-reader
    read-accept-lang
    read-accept-compiled
    read-accept-box
    read-accept-bar-quote
    read-accept-graph
    read-syntax-accept-graph
    read-accept-dot
    read-accept-infix-dot
    read-accept-quasiquote
    read-cdot
    read-single-flonum
    read-decimal-as-inexact
    read-case-sensitive
    print-syntax-width
    error-print-width
    error-print-source-location
    break-enabled-key
    exception-handler-key
    parameterization-key
    current-compile-target-machine
    current-compile-realm
    current-print
    default-print
    current-environment-variables))

;; typed-parameter-specs : (listof list?)
;;   Describe backing cells and guards shared by direct and scoped assignments.
(define typed-parameter-specs
  '((current-print $current-print-value (callback 1))
    (current-read-interaction $current-read-interaction-value (callback 2))
    (error-value->string-handler $error-value->string-handler-value (callback 2))
    (error-syntax->string-handler $error-syntax->string-handler-value (callback 2))
    (error-syntax->name-handler $error-syntax->name-handler-value (callback 1))
    (error-module-path->string-handler $error-module-path->string-handler-value (callback 2))
    (print-syntax-width $print-syntax-width-value (width syntax))
    (error-print-width $error-print-width-value (width error))
    (current-readtable $current-readtable-value false)
    (current-namespace $current-namespace-value (reference $Namespace namespace?))
    (current-compile-realm $current-compile-realm-value (reference $Symbol symbol?))
    (current-compile-target-machine $current-compile-target-machine-value target-machine)
    (current-directory $current-directory-path (directory 0))
    (current-directory-for-user $current-directory-for-user-path (directory 0))
    (current-load-relative-directory $current-load-relative-directory-path (directory 1))
    (current-environment-variables $current-environment-variables-value
                                   (reference $EnvironmentVariables current-environment-variables:environment-variables?))
    (current-pseudo-random-generator $current-pseudo-random-generator-value
                                     (reference $PseudoRandomGenerator pseudo-random-generator?))
    (current-logger $current-logger-value (reference $Logger logger?))
    (current-thread-group $current-thread-group-value (reference $ThreadGroup thread-group?))
    (current-custodian $current-custodian-value (reference $Custodian custodian?))
    (current-security-guard $current-security-guard-value (reference $SecurityGuard security-guard?))))

;; parameter-primitive-global : symbol? -> symbol?
;;   Name the registered runtime procedure used to identify a parameter.
(define (parameter-primitive-global name)
  (string->symbol (format "$prim:~a" name)))

;; parameter-guard-name : symbol? -> symbol?
;;   Name the guard that validates and normalizes a parameter's new value.
(define (parameter-guard-name name)
  (string->symbol (format "$guard-parameter:~a" name)))

;; parameter-setter-forms : symbol? symbol? -> list?
;;   Validate $v and update its active binding or the parameter's default cell.
(define (parameter-setter-forms name cell)
  `((local.set $v (call ,(parameter-guard-name name) (local.get $v)))
    (if (i32.eqz (call $parameterization-set!
                       (global.get $current-parameterization-value)
                       (global.get ,(parameter-primitive-global name))
                       (local.get $v)))
        (then (global.set ,cell (local.get $v))))
    (global.get $void)))

;; typed-parameter-form : list? -> datum?
;;   Generate an optional getter and guarded setter using the scoped lookup.
(define (typed-parameter-form spec)
  (match-define (list name cell _guard) spec)
  `(func ,(string->symbol (format "$~a" name)) (type $Prim01)
         (param $v (ref eq)) ;; optional value, omitted to read the current setting
         (result   (ref eq))
         (if (ref.eq (local.get $v) (global.get $missing))
             (then (return (call $parameter-value-or-global
                                 (global.get ,(parameter-primitive-global name))
                                 (global.get ,cell)))))
         ,@(parameter-setter-forms name cell)))

;; typed-parameter-guard-form : list? -> datum?
;;   Emit the check or conversion used before storing a typed parameter.
(define (typed-parameter-guard-form spec)
  (match-define (list name _cell guard) spec)
  (define who `(global.get ,(string->symbol (format "$symbol:~a" name))))
  (define v '(local.get $v))
  (define (check condition expected)
    `((if ,condition (then (return ,v)))
      (call $raise-argument-error1 ,who (global.get ,expected) ,v)
      (unreachable)))
  (define body
    (match guard
      [`(reference ,type ,expected)
       (check `(ref.test (ref ,type) ,v) (string->symbol (format "$string:~a" expected)))]
      [`(callback ,arity)
       (define expected (if (= arity 1) '$string:current-print:procedure-arity-1
                                          '$string:parameter-procedure-arity-2))
       (check `(if (result i32) (ref.eq (call $procedure? ,v) (global.get $true))
                    (then (call $procedure-arity-includes?/checked/i32
                                (ref.cast (ref $Procedure) ,v) (i32.const ,arity)))
                    (else (i32.const 0)))
              expected)]
      ['false (check `(ref.eq ,v (global.get $false)) '$string:readtable-or-false)]
      ['target-machine
       (check `(i32.or (ref.eq ,v (global.get $false)) (ref.test (ref $Symbol) ,v))
              '$string:parameter-target-machine)]
      [`(width ,kind)
       (define syntax? (eq? kind 'syntax))
       (define above-minimum `(i32.ge_s (call $integer-compare/i32 ,v (global.get $three)) (i32.const 0)))
       (check `(if (result i32) (ref.eq (call $exact-integer? ,v) (global.get $true))
                    (then ,(if syntax? `(i32.or (ref.eq ,v (global.get $zero)) ,above-minimum) above-minimum))
                    (else ,(if syntax?
                               `(if (result i32) (ref.test (ref $Flonum) ,v)
                                    (then (f64.eq (struct.get $Flonum $v (ref.cast (ref $Flonum) ,v))
                                                  (f64.const +inf)))
                                    (else (i32.const 0)))
                               '(i32.const 0))))
              (if syntax? '$string:print-syntax-width-value '$string:error-print-width-value))]
      [`(directory ,load-relative?)
       `((call $guard-directory-parameter ,who ,v (i32.const ,load-relative?)))]))
  `(func ,(parameter-guard-name name)
         (param $v (ref eq)) ;; proposed value
         (result   (ref eq))
         ,@body))

;; typed-parameter-identity-tests : symbol? (-> symbol? datum?) -> list?
;;   Match the registered procedure objects used by setters and scoped bindings.
(define (typed-parameter-identity-tests local on-match)
  (for/list ([spec (in-list typed-parameter-specs)])
    (define name (car spec))
    `(if (ref.eq (local.get ,local) (global.get ,(parameter-primitive-global name)))
         (then ,(on-match name)))))

;; reader-printer-policy-parameter-specs : (listof (list symbol? symbol? symbol?))
;;   Describe each boolean policy's function, value cell, and primitive procedure.
(define reader-printer-policy-parameter-specs
  '(( $load-on-demand-enabled
      $load-on-demand-enabled-value
      $prim:load-on-demand-enabled)
    ( $use-user-specific-search-paths
      $use-user-specific-search-paths-value
      $prim:use-user-specific-search-paths)
    ( $read-square-bracket-as-paren
      $read-square-bracket-as-paren-value
      $prim:read-square-bracket-as-paren)
    ( $read-curly-brace-as-paren
      $read-curly-brace-as-paren-value
      $prim:read-curly-brace-as-paren)
    ( $read-square-bracket-with-tag
      $read-square-bracket-with-tag-value
      $prim:read-square-bracket-with-tag)
    ( $read-curly-brace-with-tag
      $read-curly-brace-with-tag-value
      $prim:read-curly-brace-with-tag)
    ( $read-accept-reader
      $read-accept-reader-value
      $prim:read-accept-reader)
    ( $read-accept-lang
      $read-accept-lang-value
      $prim:read-accept-lang)
    ( $read-accept-compiled
      $read-accept-compiled-value
      $prim:read-accept-compiled)
    ( $read-accept-box
      $read-accept-box-value
      $prim:read-accept-box)
    ( $read-accept-bar-quote
      $read-accept-bar-quote-value
      $prim:read-accept-bar-quote)
    ( $read-accept-graph
      $read-accept-graph-value
      $prim:read-accept-graph)
    ( $read-syntax-accept-graph
      $read-syntax-accept-graph-value
      $prim:read-syntax-accept-graph)
    ( $read-accept-dot
      $read-accept-dot-value
      $prim:read-accept-dot)
    ( $read-accept-infix-dot
      $read-accept-infix-dot-value
      $prim:read-accept-infix-dot)
    ( $read-accept-quasiquote
      $read-accept-quasiquote-value
      $prim:read-accept-quasiquote)
    ( $read-cdot
      $read-cdot-value
      $prim:read-cdot)
    ( $read-single-flonum
      $read-single-flonum-value
      $prim:read-single-flonum)
    ( $read-decimal-as-inexact
      $read-decimal-as-inexact-value
      $prim:read-decimal-as-inexact)
    ( $read-case-sensitive
      $read-case-sensitive-value
      $prim:read-case-sensitive)
    ( $print-pair-curly-braces
      $print-pair-curly-braces-value
      $prim:print-pair-curly-braces)
    ( $print-mpair-curly-braces
      $print-mpair-curly-braces-value
      $prim:print-mpair-curly-braces)
    ( $print-unreadable
      $print-unreadable-value
      $prim:print-unreadable)
    ( $print-graph
      $print-graph-value
      $prim:print-graph)
    ( $print-struct
      $print-struct-value
      $prim:print-struct)
    ( $print-box
      $print-box-value
      $prim:print-box)
    ( $print-vector-length
      $print-vector-length-value
      $prim:print-vector-length)
    ( $print-hash-table
      $print-hash-table-value
      $prim:print-hash-table)
    ( $print-boolean-long-form
      $print-boolean-long-form-value
      $prim:print-boolean-long-form)
    ( $print-reader-abbreviations
      $print-reader-abbreviations-value
      $prim:print-reader-abbreviations)
    ( $print-as-expression
      $print-as-expression-value
      $prim:print-as-expression)
    ( $error-print-source-location
      $error-print-source-location-value
      $prim:error-print-source-location)))

;; parameter-global-form-name : datum? -> symbol?
;;   Return the Wasm global name declared by a parameter backing-cell form.
(define (parameter-global-form-name form)
  (match form
    [`(global ,name . ,_) name]
    [_ (error 'parameter-global-form-name
              "expected global form, got: ~s"
              form)]))

;; environment-parameter-global-forms : (listof datum?)
;;   Declare the global backing cell for current-environment-variables.
(define environment-parameter-global-forms
  '(
               (global $current-environment-variables-value (mut (ref eq)) (ref.i31 (i32.const 0)))))

;; environment-parameter-global-names : (listof symbol?)
;;   Enumerate current-environment-variables globals shared by split modules.
(define environment-parameter-global-names
  (map parameter-global-form-name environment-parameter-global-forms))

;; environment-parameter-initializer-forms : (listof datum?)
;;   Initialize the current-environment-variables backing value.
(define environment-parameter-initializer-forms
  '(
                     (global.set $current-environment-variables-value
                                 (struct.new $EnvironmentVariables
                                             (i32.const 0)))))

;; print-read-parameter-global-forms : (listof datum?)
;;   Declare globals backing current-print and current-read-interaction.
(define print-read-parameter-global-forms
  '(
               (global $current-print-value       (mut (ref eq)) (global.get $false))
               (global $current-read-interaction-value (mut (ref eq)) (global.get $false))))

;; print-read-parameter-global-names : (listof symbol?)
;;   Enumerate current-print/current-read-interaction globals shared by split modules.
(define print-read-parameter-global-names
  (map parameter-global-form-name print-read-parameter-global-forms))

;; print-read-parameter-late-initializer-forms : (listof datum?)
;;   Install the default printer and reader after primitive globals are ready.
(define print-read-parameter-late-initializer-forms
  '(
                    (global.set $current-print-value
                                (struct.new $PrimitiveProcedure
                                            (i32.const 0)
                                            (global.get $symbol:default-print)
                                            (struct.new $ProcedureInfo
                                              (ref.i31 (i32.const 2))
                                              (global.get $the-racket/primitive-realm)
                                              (ref.func $primitive-invoke:shape-1))
                                            (ref.func $default-current-print)
                                            (global.get $false)))
                    (global.set $current-read-interaction-value
                                (struct.new $PrimitiveProcedure
                                            (i32.const 0)
                                            (global.get $symbol:default-read-interaction)
                                            (struct.new $ProcedureInfo
                                              (ref.i31 (i32.const 4))
                                              (global.get $the-racket/primitive-realm)
                                              (ref.func $primitive-invoke:shape-2))
                                            (ref.func $default-current-read-interaction)
                                            (global.get $false)))))

;; error-rendering-handler-global-forms : (listof datum?)
;;   Declare globals backing error-rendering handler parameters.
(define error-rendering-handler-global-forms
  '(
               (global $error-value->string-handler-value (mut (ref eq)) (global.get $false))
               (global $error-syntax->string-handler-value (mut (ref eq)) (global.get $false))
               (global $error-syntax->name-handler-value (mut (ref eq)) (global.get $false))
               (global $error-module-path->string-handler-value (mut (ref eq)) (global.get $false))))

;; error-rendering-handler-global-names : (listof symbol?)
;;   Enumerate error-rendering handler globals shared by split modules.
(define error-rendering-handler-global-names
  (map parameter-global-form-name error-rendering-handler-global-forms))

;; error-value-handler-late-initializer-forms : (listof datum?)
;;   Initialize error-value->string-handler after primitive globals are ready.
(define error-value-handler-late-initializer-forms
  '(
                    (global.set $error-value->string-handler-value
                                (struct.new $PrimitiveProcedure
                                            (i32.const 0)
                                            (global.get $symbol:error-value->string-handler)
                                            (struct.new $ProcedureInfo
                                              (ref.i31 (i32.const 4))
                                              (global.get $the-racket/primitive-realm)
                                              (ref.func $primitive-invoke:shape-2))
                                            (ref.func $default-error-value->string-handler)
                                            (global.get $false)))))

;; error-syntax-handler-late-initializer-forms : (listof datum?)
;;   Initialize syntax and module-path error-rendering handlers.
(define error-syntax-handler-late-initializer-forms
  '(
                    (global.set $error-syntax->string-handler-value
                                (struct.new $PrimitiveProcedure
                                            (i32.const 0)
                                            (global.get $symbol:error-syntax->string-handler)
                                            (struct.new $ProcedureInfo
                                              (ref.i31 (i32.const 4))
                                              (global.get $the-racket/primitive-realm)
                                              (ref.func $primitive-invoke:shape-2))
                                            (ref.func $default-error-syntax->string-handler)
                                            (global.get $false)))
                    (global.set $error-syntax->name-handler-value
                                (struct.new $PrimitiveProcedure
                                            (i32.const 0)
                                            (global.get $symbol:error-syntax->name-handler)
                                            (struct.new $ProcedureInfo
                                              (ref.i31 (i32.const 2))
                                              (global.get $the-racket/primitive-realm)
                                              (ref.func $primitive-invoke:shape-1))
                                            (ref.func $default-error-syntax->name-handler)
                                            (global.get $false)))
                    (global.set $error-module-path->string-handler-value
                                (struct.new $PrimitiveProcedure
                                            (i32.const 0)
                                            (global.get $symbol:error-module-path->string-handler)
                                            (struct.new $ProcedureInfo
                                              (ref.i31 (i32.const 4))
                                              (global.get $the-racket/primitive-realm)
                                              (ref.func $primitive-invoke:shape-2))
                                            (ref.func $default-error-module-path->string-handler)
                                            (global.get $false)))))

;; reader-printer-policy-parameter-global-forms : (listof datum?)
;;   Declare reader, printer, and error-rendering policy parameter globals.
(define reader-printer-policy-parameter-global-forms
  '(
               (global $load-on-demand-enabled-value (mut (ref eq)) (global.get $true))
               (global $use-user-specific-search-paths-value (mut (ref eq)) (global.get $true))
               (global $read-square-bracket-as-paren-value (mut (ref eq)) (global.get $true))
               (global $read-curly-brace-as-paren-value   (mut (ref eq)) (global.get $true))
               (global $read-square-bracket-with-tag-value (mut (ref eq)) (global.get $false))
               (global $read-curly-brace-with-tag-value   (mut (ref eq)) (global.get $false))
               (global $read-accept-reader-value       (mut (ref eq)) (global.get $true))
               (global $read-accept-lang-value         (mut (ref eq)) (global.get $true))
               (global $read-accept-compiled-value     (mut (ref eq)) (global.get $false))
               (global $read-accept-box-value          (mut (ref eq)) (global.get $true))
               (global $read-accept-bar-quote-value    (mut (ref eq)) (global.get $true))
               (global $read-accept-graph-value        (mut (ref eq)) (global.get $true))
               (global $read-syntax-accept-graph-value (mut (ref eq)) (global.get $false))
               (global $read-accept-dot-value          (mut (ref eq)) (global.get $true))
               (global $read-accept-infix-dot-value    (mut (ref eq)) (global.get $true))
               (global $read-accept-quasiquote-value   (mut (ref eq)) (global.get $true))
               (global $read-cdot-value                (mut (ref eq)) (global.get $false))
               (global $read-single-flonum-value       (mut (ref eq)) (global.get $false))
               (global $read-decimal-as-inexact-value  (mut (ref eq)) (global.get $true))
               (global $read-case-sensitive-value      (mut (ref eq)) (global.get $true))
               (global $current-readtable-value        (mut (ref eq)) (global.get $false))
               (global $print-pair-curly-braces-value       (mut (ref eq)) (global.get $false))
               (global $print-mpair-curly-braces-value      (mut (ref eq)) (global.get $true))
               (global $print-unreadable-value              (mut (ref eq)) (global.get $true))
               (global $print-graph-value                   (mut (ref eq)) (global.get $false))
               (global $print-struct-value                  (mut (ref eq)) (global.get $true))
               (global $print-box-value                     (mut (ref eq)) (global.get $true))
               (global $print-vector-length-value           (mut (ref eq)) (global.get $false))
               (global $print-hash-table-value              (mut (ref eq)) (global.get $true))
               (global $print-boolean-long-form-value       (mut (ref eq)) (global.get $false))
               (global $print-reader-abbreviations-value    (mut (ref eq)) (global.get $false))
               (global $print-as-expression-value           (mut (ref eq)) (global.get $true))
               (global $print-syntax-width-value       (mut (ref eq)) (ref.i31 (i32.const 512)))
               (global $error-print-width-value        (mut (ref eq)) (ref.i31 (i32.const 512)))
               (global $error-print-source-location-value (mut (ref eq)) (global.get $true))))

;; reader-printer-policy-parameter-global-names : (listof symbol?)
;;   Enumerate reader/printer policy parameter globals shared by split modules.
(define reader-printer-policy-parameter-global-names
  (map parameter-global-form-name reader-printer-policy-parameter-global-forms))

;; reader-printer-policy-parameter-primitive-global-forms : (listof datum?)
;;   Declare primitive procedure globals used by reader/printer policy parameters.
(define reader-printer-policy-parameter-primitive-global-forms
  (for/list ([spec (in-list reader-printer-policy-parameter-specs)])
    (match-define (list _name _global primitive) spec)
    `(global ,primitive (mut (ref eq)) (global.get $undefined))))

;; reader-printer-policy-parameter-primitive-global-names : (listof symbol?)
;;   Enumerate reader/printer policy primitive procedure globals shared by split modules.
(define reader-printer-policy-parameter-primitive-global-names
  (map parameter-global-form-name
       reader-printer-policy-parameter-primitive-global-forms))

;; reader-printer-policy-parameter-helper-names : (listof symbol?)
;;   Preserve the runtime emission order for generated policy parameters.
(define reader-printer-policy-parameter-helper-names
  (list* '$reader-printer-policy-parameter?/i32
         '$coerce-boolean-parameter-value
         (map first reader-printer-policy-parameter-specs)))

;; compile-parameter-global-forms : (listof datum?)
;;   Declare globals backing compile metadata parameters.
(define compile-parameter-global-forms
  '(
               (global $current-compile-target-machine-value (mut (ref eq)) (global.get $missing))
               (global $current-compile-realm-value (mut (ref eq)) (global.get $false))))

;; compile-parameter-global-names : (listof symbol?)
;;   Enumerate compile metadata parameter globals shared by split modules.
(define compile-parameter-global-names
  (map parameter-global-form-name compile-parameter-global-forms))

;; promoted-parameter-primitive-global-forms : (listof datum?)
;;   Declare primitive procedure globals needed by promoted parameter helpers.
(define promoted-parameter-primitive-global-forms
  (for/list ([name (in-list (append '(js-log current-input-port current-output-port current-error-port)
                                   (map car typed-parameter-specs)))])
    `(global ,(parameter-primitive-global name) (mut (ref eq)) (global.get $undefined))))

;; promoted-parameter-primitive-global-names : (listof symbol?)
;;   Enumerate primitive procedure globals needed by promoted parameter helpers.
(define promoted-parameter-primitive-global-names
  (map parameter-global-form-name promoted-parameter-primitive-global-forms))

;; parameterization-global-forms : (listof datum?)
;;   Declare the current parameterization backing global and #%paramz support state.
(define parameterization-global-forms
  '(
               (global $current-parameterization-value (mut (ref eq)) (global.get $false))
               (global $break-enabled-key             (mut (ref eq)) (global.get $void))
               (global $exception-handler-key         (mut (ref eq)) (global.get $void))
               (global $parameterization-key          (mut (ref eq)) (global.get $void))
               (global $cache-configuration-values    (mut (ref eq)) (global.get $void))))

;; parameterization-global-names : (listof symbol?)
;;   Enumerate parameterization state globals shared by split core/program modules.
(define parameterization-global-names
  '($current-parameterization-value
    $break-enabled-key
    $exception-handler-key
    $parameterization-key
    $cache-configuration-values))

;; parameterization-initializer-forms : (listof datum?)
;;   Initialize #%paramz keys and the current parameterization backing value.
(define parameterization-initializer-forms
  '(
                     (global.set $break-enabled-key
                                 (global.get $symbol:break-enabled-key))
                     (global.set $exception-handler-key
                                 (global.get $symbol:exception-handler-key))
                     (global.set $parameterization-key
                                 (global.get $symbol:parameterization-key))
                     (global.set $current-parameterization-value
                                 (struct.new $Parameterization
                                             (i32.const 0)
                                             (global.get $false)
                                             (global.get $null)))))

;; compile-parameter-helper-names : (listof symbol?)
;;   Preserve the runtime emission order for compile metadata parameters.
(define compile-parameter-helper-names
  '($current-compile-target-machine/get
    $current-compile-target-machine/set
    $current-compile-target-machine
    $current-compile-realm/get
    $current-compile-realm/set
    $current-compile-realm))

;; compile-parameter-core-runtime-helper-names : (listof symbol?)
;;   Name compile metadata parameter helpers available in core runtime.
(define compile-parameter-core-runtime-helper-names
  compile-parameter-helper-names)

;; compile-parameter-runtime-only-helper-names : (listof symbol?)
;;   Preserve runtime-only compile metadata parameter emission order.
(define compile-parameter-runtime-only-helper-names
  (remove* compile-parameter-core-runtime-helper-names
           compile-parameter-helper-names
           eq?))

;; parameterization-runtime-only-helper-names : (listof symbol?)
;;   Preserve the runtime emission order for parameterization predicates and accessors.
(define parameterization-runtime-only-helper-names
  '($current-parameterization
    $parameterization?
    $parameter?
    $webify-make-parameter
    $invoke-webify-parameter
    $reparameterize))

;; namespace-parameter-helper-names : (listof symbol?)
;;   Preserve the runtime emission order for current-namespace parameter helpers.
(define namespace-parameter-helper-names
  '($current-namespace/get
    $current-namespace/set
    $current-namespace))

;; namespace-parameter-core-runtime-helper-names : (listof symbol?)
;;   Name current-namespace parameter helpers available in core runtime.
(define namespace-parameter-core-runtime-helper-names
  namespace-parameter-helper-names)

;; namespace-parameter-runtime-only-helper-names : (listof symbol?)
;;   Preserve runtime-only current-namespace parameter emission order.
(define namespace-parameter-runtime-only-helper-names
  (remove* namespace-parameter-core-runtime-helper-names
           namespace-parameter-helper-names
           eq?))

;; parameterization-binding-helper-names : (listof symbol?)
;;   Preserve the runtime emission order for parameterization binding helpers.
(define parameterization-binding-helper-names
  (append '($guard-directory-parameter
            $guard-parameter-binding
            $build-parameterization-bindings
            $extend-parameterization
            $parameterization-ref
            $parameter-value-or-global
            $parameterization-set!
            $extend-current-parameterization!)
          (map (compose parameter-guard-name car) typed-parameter-specs)))

;; parameterization-binding-promoted-runtime-helper-names : (listof symbol?)
;;   Keep guards for the standalone core setters with the scoped lookup helpers.
(define parameterization-binding-promoted-runtime-helper-names
  (append '($parameterization-ref
            $parameter-value-or-global
            $parameterization-set!
            $extend-current-parameterization!)
          (for/list ([spec (in-list typed-parameter-specs)]
                     #:unless (match (caddr spec) [`(directory ,_) #t] [_ #f]))
            (parameter-guard-name (car spec)))))

;; parameterization-binding-runtime-only-helper-names : (listof symbol?)
;;   Preserve the runtime emission order for parameterization binding helpers.
(define parameterization-binding-runtime-only-helper-names
  (remove* parameterization-binding-promoted-runtime-helper-names
           parameterization-binding-helper-names
           eq?))

;; parameterization-call-runtime-only-helper-names : (listof symbol?)
;;   Preserve the runtime emission order for parameterization call/configuration helpers.
(define parameterization-call-runtime-only-helper-names
  '($call-with-parameterization
    $cache-configuration))

;; parameter-width-helper-names : (listof symbol?)
;;   Preserve the runtime emission order for printer width parameters.
(define parameter-width-helper-names
  '($print-syntax-width
    $error-print-width))

;; parameter-width-core-runtime-helper-names : (listof symbol?)
;;   Name printer width parameters available in core runtime.
(define parameter-width-core-runtime-helper-names
  parameter-width-helper-names)

;; parameter-width-runtime-only-helper-names : (listof symbol?)
;;   Preserve runtime-only printer width parameter emission order.
(define parameter-width-runtime-only-helper-names
  (remove* parameter-width-core-runtime-helper-names
           parameter-width-helper-names
           eq?))

;; parameter-error-rendering-helper-names : (listof symbol?)
;;   Preserve the runtime emission order for error rendering parameters.
(define parameter-error-rendering-helper-names
  '($error-syntax->name-handler
    $error-value->string-handler
    $error-syntax->string-handler
    $error-module-path->string-handler))

;; parameter-error-rendering-core-runtime-helper-names : (listof symbol?)
;;   Name error-rendering parameter helpers available in core runtime.
(define parameter-error-rendering-core-runtime-helper-names
  parameter-error-rendering-helper-names)

;; parameter-error-rendering-runtime-only-helper-names : (listof symbol?)
;;   Preserve runtime-only error-rendering parameter emission order.
(define parameter-error-rendering-runtime-only-helper-names
  (remove* parameter-error-rendering-core-runtime-helper-names
           parameter-error-rendering-helper-names
           eq?))

;; parameter-directory-runtime-only-helper-names : (listof symbol?)
;;   Preserve the runtime emission order for current directory parameters.
(define parameter-directory-runtime-only-helper-names
  '($current-directory
    $current-directory-for-user))

;; current-security-guard-helper-names : (listof symbol?)
;;   Preserve the runtime emission order for current-security-guard.
(define current-security-guard-helper-names
  '($current-security-guard))

;; current-security-guard-core-runtime-helper-names : (listof symbol?)
;;   Name current-security-guard helpers available in core runtime.
(define current-security-guard-core-runtime-helper-names
  current-security-guard-helper-names)

;; current-security-guard-runtime-only-helper-names : (listof symbol?)
;;   Preserve runtime-only current-security-guard emission order.
(define current-security-guard-runtime-only-helper-names
  (remove* current-security-guard-core-runtime-helper-names
           current-security-guard-helper-names
           eq?))

;; current-custodian-helper-names : (listof symbol?)
;;   Preserve the runtime emission order for current-custodian.
(define current-custodian-helper-names
  '($current-custodian))

;; current-custodian-core-runtime-helper-names : (listof symbol?)
;;   Name current-custodian helpers available in core runtime.
(define current-custodian-core-runtime-helper-names
  current-custodian-helper-names)

;; current-custodian-runtime-only-helper-names : (listof symbol?)
;;   Preserve runtime-only current-custodian emission order.
(define current-custodian-runtime-only-helper-names
  (remove* current-custodian-core-runtime-helper-names
           current-custodian-helper-names
           eq?))

;; current-pseudo-random-generator-helper-names : (listof symbol?)
;;   Preserve the runtime emission order for current-pseudo-random-generator.
(define current-pseudo-random-generator-helper-names
  '($current-pseudo-random-generator))

;; current-pseudo-random-generator-core-runtime-helper-names : (listof symbol?)
;;   Name current-pseudo-random-generator helpers available in core runtime.
(define current-pseudo-random-generator-core-runtime-helper-names
  current-pseudo-random-generator-helper-names)

;; current-pseudo-random-generator-runtime-only-helper-names : (listof symbol?)
;;   Preserve runtime-only current-pseudo-random-generator emission order.
(define current-pseudo-random-generator-runtime-only-helper-names
  (remove* current-pseudo-random-generator-core-runtime-helper-names
           current-pseudo-random-generator-helper-names
           eq?))

;; current-environment-variables-runtime-only-helper-names : (listof symbol?)
;;   Preserve the runtime emission order for current-environment-variables.
(define current-environment-variables-runtime-only-helper-names
  '($current-environment-variables))

;; current-print-helper-names : (listof symbol?)
;;   Preserve the runtime emission order for current-print.
(define current-print-helper-names
  '($current-print
    $default-current-print))

;; current-print-core-runtime-helper-names : (listof symbol?)
;;   Name current-print helpers available in core runtime.
(define current-print-core-runtime-helper-names
  current-print-helper-names)

;; current-print-runtime-only-helper-names : (listof symbol?)
;;   Preserve the monolithic runtime emission order for current-print.
(define current-print-runtime-only-helper-names
  current-print-helper-names)

;; current-readtable-helper-names : (listof symbol?)
;;   Preserve the runtime emission order for current-readtable.
(define current-readtable-helper-names
  '($current-readtable))

;; current-readtable-core-runtime-helper-names : (listof symbol?)
;;   Name current-readtable helpers available in core runtime.
(define current-readtable-core-runtime-helper-names
  current-readtable-helper-names)

;; current-readtable-runtime-only-helper-names : (listof symbol?)
;;   Preserve runtime-only current-readtable emission order.
(define current-readtable-runtime-only-helper-names
  (remove* current-readtable-core-runtime-helper-names
           current-readtable-helper-names
           eq?))

;; current-read-interaction-runtime-only-helper-names : (listof symbol?)
;;   Preserve the runtime emission order for current-read-interaction.
(define current-read-interaction-runtime-only-helper-names
  '($current-read-interaction))

;; current-load-relative-directory-runtime-only-helper-names : (listof symbol?)
;;   Preserve the runtime emission order for current-load-relative-directory.
(define current-load-relative-directory-runtime-only-helper-names
  '($current-load-relative-directory))

;; parameter-helper-forms : hasheq? (listof symbol?) -> (listof datum?)
;;   Render the given parameter helper names from a helper index.
(define (parameter-helper-forms helper-index names)
  (for/list ([name (in-list names)])
    (core-runtime-helper-form helper-index name)))

;; compile-parameter-runtime-helper-forms : hasheq? -> (listof datum?)
;;   Render compile metadata parameter helpers in runtime assembly order.
(define (compile-parameter-runtime-helper-forms helper-index)
  (parameter-helper-forms helper-index compile-parameter-runtime-only-helper-names))

;; compile-parameter-core-runtime-helper-forms : hasheq? -> (listof datum?)
;;   Render compile metadata parameter helpers shared with core runtime.
(define (compile-parameter-core-runtime-helper-forms helper-index)
  (parameter-helper-forms helper-index compile-parameter-core-runtime-helper-names))

;; current-security-guard-runtime-helper-forms : hasheq? -> (listof datum?)
;;   Render current-security-guard in runtime assembly order.
(define (current-security-guard-runtime-helper-forms helper-index)
  (parameter-helper-forms helper-index current-security-guard-runtime-only-helper-names))

;; current-security-guard-core-runtime-helper-forms : hasheq? -> (listof datum?)
;;   Render current-security-guard helpers shared with core runtime.
(define (current-security-guard-core-runtime-helper-forms helper-index)
  (parameter-helper-forms helper-index current-security-guard-core-runtime-helper-names))

;; current-custodian-runtime-helper-forms : hasheq? -> (listof datum?)
;;   Render current-custodian in runtime assembly order.
(define (current-custodian-runtime-helper-forms helper-index)
  (parameter-helper-forms helper-index current-custodian-runtime-only-helper-names))

;; current-custodian-core-runtime-helper-forms : hasheq? -> (listof datum?)
;;   Render current-custodian helpers shared with core runtime.
(define (current-custodian-core-runtime-helper-forms helper-index)
  (parameter-helper-forms helper-index current-custodian-core-runtime-helper-names))

;; current-pseudo-random-generator-runtime-helper-forms : hasheq? -> (listof datum?)
;;   Render current-pseudo-random-generator in runtime assembly order.
(define (current-pseudo-random-generator-runtime-helper-forms helper-index)
  (parameter-helper-forms helper-index current-pseudo-random-generator-runtime-only-helper-names))

;; current-pseudo-random-generator-core-runtime-helper-forms : hasheq? -> (listof datum?)
;;   Render current-pseudo-random-generator helpers shared with core runtime.
(define (current-pseudo-random-generator-core-runtime-helper-forms helper-index)
  (parameter-helper-forms helper-index current-pseudo-random-generator-core-runtime-helper-names))

;; current-environment-variables-runtime-helper-forms : hasheq? -> (listof datum?)
;;   Render current-environment-variables in runtime assembly order.
(define (current-environment-variables-runtime-helper-forms helper-index)
  (parameter-helper-forms helper-index current-environment-variables-runtime-only-helper-names))

;; current-print-runtime-helper-forms : hasheq? -> (listof datum?)
;;   Render current-print in runtime assembly order.
(define (current-print-runtime-helper-forms helper-index)
  (parameter-helper-forms helper-index current-print-runtime-only-helper-names))

;; current-readtable-runtime-helper-forms : hasheq? -> (listof datum?)
;;   Render current-readtable in runtime assembly order.
(define (current-readtable-runtime-helper-forms helper-index)
  (parameter-helper-forms helper-index current-readtable-runtime-only-helper-names))

;; current-readtable-core-runtime-helper-forms : hasheq? -> (listof datum?)
;;   Render current-readtable helpers shared with core runtime.
(define (current-readtable-core-runtime-helper-forms helper-index)
  (parameter-helper-forms helper-index current-readtable-core-runtime-helper-names))

;; current-read-interaction-runtime-helper-forms : hasheq? -> (listof datum?)
;;   Render current-read-interaction in runtime assembly order.
(define (current-read-interaction-runtime-helper-forms helper-index)
  (parameter-helper-forms helper-index current-read-interaction-runtime-only-helper-names))

;; current-load-relative-directory-runtime-helper-forms : hasheq? -> (listof datum?)
;;   Render current-load-relative-directory in runtime assembly order.
(define (current-load-relative-directory-runtime-helper-forms helper-index)
  (parameter-helper-forms helper-index current-load-relative-directory-runtime-only-helper-names))

;; parameterization-runtime-helper-forms : hasheq? -> (listof datum?)
;;   Render parameterization predicate and accessor helpers in runtime assembly order.
(define (parameterization-runtime-helper-forms helper-index)
  (parameter-helper-forms helper-index parameterization-runtime-only-helper-names))

;; namespace-parameter-runtime-helper-forms : hasheq? -> (listof datum?)
;;   Render current-namespace parameter helpers in runtime assembly order.
(define (namespace-parameter-runtime-helper-forms helper-index)
  (parameter-helper-forms helper-index namespace-parameter-runtime-only-helper-names))

;; namespace-parameter-core-runtime-helper-forms : hasheq? -> (listof datum?)
;;   Render current-namespace parameter helpers shared with core runtime.
(define (namespace-parameter-core-runtime-helper-forms helper-index)
  (parameter-helper-forms helper-index namespace-parameter-core-runtime-helper-names))

;; parameterization-binding-runtime-helper-forms : hasheq? -> (listof datum?)
;;   Render parameterization binding helpers in runtime assembly order.
(define (parameterization-binding-runtime-helper-forms helper-index)
  (parameter-helper-forms helper-index parameterization-binding-runtime-only-helper-names))

;; parameterization-binding-core-runtime-helper-forms : hasheq? -> (listof datum?)
;;   Render promoted parameterization binding helpers in runtime assembly order.
(define (parameterization-binding-core-runtime-helper-forms helper-index)
  (parameter-helper-forms helper-index
                          parameterization-binding-promoted-runtime-helper-names))

;; parameterization-call-runtime-helper-forms : hasheq? -> (listof datum?)
;;   Render parameterization call and configuration helpers in runtime assembly order.
(define (parameterization-call-runtime-helper-forms helper-index)
  (parameter-helper-forms helper-index parameterization-call-runtime-only-helper-names))

;; parameter-width-runtime-helper-forms : hasheq? -> (listof datum?)
;;   Render printer width parameter helpers in runtime assembly order.
(define (parameter-width-runtime-helper-forms helper-index)
  (parameter-helper-forms helper-index parameter-width-runtime-only-helper-names))

;; parameter-width-core-runtime-helper-forms : hasheq? -> (listof datum?)
;;   Render printer width parameter helpers shared with core runtime.
(define (parameter-width-core-runtime-helper-forms helper-index)
  (parameter-helper-forms helper-index parameter-width-core-runtime-helper-names))

;; parameter-error-rendering-runtime-helper-forms : hasheq? -> (listof datum?)
;;   Render error rendering parameter helpers in runtime assembly order.
(define (parameter-error-rendering-runtime-helper-forms helper-index)
  (parameter-helper-forms helper-index parameter-error-rendering-runtime-only-helper-names))

;; parameter-error-rendering-core-runtime-helper-forms : hasheq? -> (listof datum?)
;;   Render error rendering parameter helpers shared with core runtime.
(define (parameter-error-rendering-core-runtime-helper-forms helper-index)
  (parameter-helper-forms helper-index parameter-error-rendering-core-runtime-helper-names))

;; parameter-directory-runtime-helper-forms : hasheq? -> (listof datum?)
;;   Render current directory parameter helpers in runtime assembly order.
(define (parameter-directory-runtime-helper-forms helper-index)
  (parameter-helper-forms helper-index parameter-directory-runtime-only-helper-names))

;; reader-printer-policy-parameter-helper-forms : hasheq? -> (listof datum?)
;;   Render generated reader and printer policy parameter helpers in runtime assembly order.
(define (reader-printer-policy-parameter-helper-forms helper-index)
  (parameter-helper-forms helper-index reader-printer-policy-parameter-helper-names))

;; reader-printer-policy-parameter-form : symbol? symbol? symbol? -> datum?
;;   Generate one boolean reader/printing policy parameter function.
(define (reader-printer-policy-parameter-form name global primitive)
  `(func ,name (type $Prim01)
         (param $v (ref eq)) ;; optional any/c; omitted for a read
         (result   (ref eq))

         (if (ref.eq (local.get $v) (global.get $missing))
             (then (return (call $parameter-value-or-global
                                 (global.get ,primitive)
                                 (global.get ,global)))))
         (local.set $v (call $coerce-boolean-parameter-value (local.get $v)))
         (if (i32.eqz (ref.eq (global.get $current-parameterization-value)
                              (global.get $false)))
             (then (return (call $extend-current-parameterization!
                                 (global.get ,primitive)
                                 (local.get $v)))))
         (global.set ,global (local.get $v))
         (global.get $void)))

;; reader-printer-policy-parameter-forms : (listof datum?)
;;   Generate the reader/printing policy parameter function forms.
(define reader-printer-policy-parameter-forms
  (append
   (list
    ;; reader-printer-policy-parameter?/i32 : any/c -> i32
    ;;   Recognize the registered policy procedures by identity.
    `(func $reader-printer-policy-parameter?/i32
           (param $v (ref eq))
           (result i32)
           (if (i32.eqz (ref.test (ref $PrimitiveProcedure) (local.get $v)))
               (then (return (i32.const 0))))
           ,@(for/list ([primitive (in-list reader-printer-policy-parameter-primitive-global-names)])
               `(if (ref.eq (local.get $v) (global.get ,primitive))
                    (then (return (i32.const 1)))))
           (i32.const 0))
    ;; coerce-boolean-parameter-value : any/c -> boolean?
    ;;   Store the Racket truth value on both direct and scoped assignments.
    '(func $coerce-boolean-parameter-value
           (param $v (ref eq))
           (result (ref eq))
           (if (result (ref eq))
               (ref.eq (local.get $v) (global.get $false))
               (then (global.get $false))
               (else (global.get $true)))))
   (for/list ([spec (in-list reader-printer-policy-parameter-specs)])
     (apply reader-printer-policy-parameter-form spec))))

;; parameter-runtime-helpers : (listof core-runtime-helper?)
;;   Enumerate parameterization helpers shared by core and monolithic runtime.
(define parameter-runtime-helpers
  (append
   (function-forms->runtime-helpers
    'parameter-runtime-only-helpers
    `(
     ;; current-parameterization : -> parameterization?
     ;;   Return the current poor-man parameterization overlay.
     (func $current-parameterization (type $Prim0)
           (result (ref eq))
           (global.get $current-parameterization-value))

     ;; parameterization? : any/c -> boolean?
     ;;   Recognize WebRacket's lightweight parameterization overlays.
     (func $parameterization? (type $Prim1)
           (param $v (ref eq))
           (result   (ref eq))
           (if (result (ref eq))
               (ref.test (ref $Parameterization) (local.get $v))
               (then (global.get $true))
               (else (global.get $false))))

     ;; parameter? : any/c -> boolean?
     ;;   Recognize built-in and Webify-created parameter procedures.
     (func $parameter? (type $Prim1)
           (param $v (ref eq)) ;; any/c
           (result   (ref eq))

           (if (ref.test (ref $WebifyParameter) (local.get $v))
               (then (return (global.get $true))))
           ,@(for/list ([name '(current-input-port current-output-port current-error-port)])
               `(if (ref.eq (local.get $v) (global.get ,(parameter-primitive-global name)))
                    (then (return (global.get $true)))))
           ,@(typed-parameter-identity-tests '$v (lambda (_) '(return (global.get $true))))
           (if (result (ref eq))
               (call $reader-printer-policy-parameter?/i32 (local.get $v))
               (then (global.get $true))
               (else (global.get $false))))

     ;; webify-make-parameter : any/c any/c symbol? symbol? -> parameter?
     ;;   Keep the default unguarded. Only assignments and dynamic bindings run the guard.
     (func $webify-make-parameter (type $Prim4)
           (param $initial (ref eq)) ;; default value
           (param $guard (ref eq))   ;; procedure or #f
           (param $name (ref eq))    ;; symbol
           (param $realm (ref eq))   ;; symbol
           (result (ref eq))
           (if (i32.eqz (ref.eq (local.get $guard) (global.get $false)))
               (then
                (if (i32.eqz (if (result i32) (ref.eq (call $procedure? (local.get $guard)) (global.get $true))
                                 (then (call $procedure-arity-includes?/checked/i32
                                             (ref.cast (ref $Procedure) (local.get $guard)) (i32.const 1)))
                                 (else (i32.const 0))))
                    (then (call $raise-argument-error1 (global.get $symbol:make-parameter)
                                (global.get $string:current-print:procedure-arity-1) (local.get $guard))
                          (unreachable)))))
           ,@(for/list ([field '($name $realm)])
               `(if (i32.eqz (ref.test (ref $Symbol) (local.get ,field)))
                    (then (call $raise-argument-error1 (global.get $symbol:make-parameter)
                                (global.get $string:symbol?) (local.get ,field))
                          (unreachable))))
           (struct.new $WebifyParameter
                       (i32.const 0) (local.get $name)
                       (struct.new $ProcedureInfo
                                   (array.new_fixed $I32Array 2 (i32.const 0) (i32.const 1))
                                   (local.get $realm) (ref.func $invoke-webify-parameter))
                       (local.get $initial) (local.get $guard)))

     ;; invoke-webify-parameter : parameter? args -> any/c
     ;;   Read or write the innermost active binding, falling back to the default.
     (func $invoke-webify-parameter (type $ProcedureInvoker)
           (param $proc (ref $Procedure)) ;; Webify parameter
           (param $args (ref $Args))      ;; zero or one argument
           (result (ref eq))
           (local $p (ref $WebifyParameter))
           (local $v (ref eq))
           (local.set $p (ref.cast (ref $WebifyParameter) (local.get $proc)))
           (if (i32.eqz (array.len (local.get $args)))
               (then (return_call $parameter-value-or-global
                                  (local.get $p) (struct.get $WebifyParameter $default (local.get $p)))))
           (if (i32.ne (array.len (local.get $args)) (i32.const 1))
               (then (call $raise-arity-mismatch/proc (local.get $p) (array.len (local.get $args)))
                     (unreachable)))
           (local.set $v (call $guard-parameter-binding (local.get $p)
                               (array.get $Args (local.get $args) (i32.const 0))))
           (if (i32.eqz (call $parameterization-set! (global.get $current-parameterization-value)
                              (local.get $p) (local.get $v)))
               (then (struct.set $WebifyParameter $default (local.get $p) (local.get $v))))
           (global.get $void))

     ;; reparameterize : any/c -> any/c
     ;;   Bootstrap identity for the extracted expander. The scoped
     ;;   installation operation is modeled by call-with-parameterization.
     (func $reparameterize (type $Prim1)
           (param $p (ref eq)) ;; parameterization
           (result   (ref eq))
           (local.get $p))

     ;; current-namespace : [namespace?] -> namespace?
     ;;   Built-in parameter for the active namespace. WebRacket uses a
     ;;   lightweight namespace for module/bootstrap code; parameterize
     ;;   works through the same poor-man parameterization overlay as the
     ;;   other built-in parameters.
     (func $current-namespace/get (type $Prim0)
           (result (ref eq))
           (call $parameter-value-or-global
                 (global.get $prim:current-namespace)
                 (global.get $current-namespace-value)))

     (func $current-namespace/set (type $Prim1)
           (param $v (ref eq)) ;; namespace?
           (result   (ref eq))
           ,@(parameter-setter-forms 'current-namespace '$current-namespace-value))

     (func $current-namespace (type $Prim01)
           (param $ns (ref eq)) ;; optional namespace?, default = current value
           (result    (ref eq))

           (if (ref.eq (local.get $ns) (global.get $missing))
               (then (return (call $current-namespace/get))))
           (call $current-namespace/set (local.get $ns)))

     ;; guard-directory-parameter : symbol? path-string? i32 -> (or/c path? #f)
     ;;   Normalize directory parameters, requiring a complete path for the loader.
     (func $guard-directory-parameter
           (param $who (ref eq)) ;; parameter name
           (param $v (ref eq)) ;; proposed path-string or #f
           (param $load-relative? i32) ;; 1 for the loader parameter, otherwise 0
           (result (ref eq))
           (local $path (ref $Path))
           (if (i32.and (local.get $load-relative?) (ref.eq (local.get $v) (global.get $false)))
               (then (return (local.get $v))))
           (local.set $path (call $path-string->path/checked (local.get $who) (local.get $v)))
           (if (local.get $load-relative?)
               (then
                (if (i32.eqz (call $path-bytes-absolute? (struct.get $Path $bytes (local.get $path))))
                    (then (call $raise-argument-error1
                                (local.get $who) (global.get $string:parameter-load-relative-directory)
                                (local.get $v))
                          (unreachable)))
                (return (local.get $path))))
           (call $path->directory-path
                 (call $path->complete-path (local.get $path) (global.get $missing))))

     ;; guard-parameter-binding : any/c any/c -> any/c
     ;;   Apply the same guard as the direct setter before installing a parameterization.
     (func $guard-parameter-binding
           (param $param (ref eq)) ;; parameter procedure
           (param $v (ref eq)) ;; proposed value
           (result (ref eq))
           (local $guard (ref eq))
           (local $proc (ref $Procedure))
           (if (ref.test (ref $WebifyParameter) (local.get $param))
               (then
                (local.set $guard (struct.get $WebifyParameter $guard
                                             (ref.cast (ref $WebifyParameter) (local.get $param))))
                (if (ref.eq (local.get $guard) (global.get $false))
                    (then (return (local.get $v))))
                (local.set $proc (ref.cast (ref $Procedure) (local.get $guard)))
                (return (call $expect-one-value
                              (call_ref $ProcedureInvoker (local.get $proc)
                                        (array.new_fixed $Args 1 (local.get $v))
                                        (struct.get $ProcedureInfo $invoke
                                                    (struct.get $Procedure $info (local.get $proc))))))))
           (if (call $reader-printer-policy-parameter?/i32 (local.get $param))
               (then (return (call $coerce-boolean-parameter-value (local.get $v)))))
           ,@(typed-parameter-identity-tests
              '$param (lambda (name) `(return (call ,(parameter-guard-name name) (local.get $v)))))
           (local.get $v))

     ;; build-parameterization-bindings : list? -> list?
     ;;   Guard values in order and reverse the pairs so the last binding takes precedence.
     (func $build-parameterization-bindings
           (param $args (ref eq)) ;; parameter/value rest list
           (result      (ref eq))
           (local $rest  (ref eq))
           (local $pair  (ref $Pair))
           (local $param (ref eq))
           (local $val   (ref eq))
           (local $out   (ref eq))

           (local.set $rest (local.get $args))
           (local.set $out  (global.get $null))
           (block $done
                  (loop $loop
                        (if (ref.eq (local.get $rest) (global.get $null))
                            (then (br $done)))
                        (if (i32.eqz (ref.test (ref $Pair) (local.get $rest)))
                            (then (call $raise-argument-error1
                                        (global.get $symbol:extend-parameterization)
                                        (global.get $string:list?)
                                        (local.get $args))
                                  (unreachable)))
                        (local.set $pair (ref.cast (ref $Pair) (local.get $rest)))
                        (local.set $param (struct.get $Pair $a (local.get $pair)))
                        (local.set $rest  (struct.get $Pair $d (local.get $pair)))
                        (if (i32.eqz (ref.test (ref $Pair) (local.get $rest)))
                            (then (call $raise-argument-error1
                                        (global.get $symbol:extend-parameterization)
                                        (global.get $string:list?)
                                        (local.get $args))
                                  (unreachable)))
                        (local.set $pair (ref.cast (ref $Pair) (local.get $rest)))
                        (local.set $val  (struct.get $Pair $a (local.get $pair)))
                        (local.set $rest (struct.get $Pair $d (local.get $pair)))
                        (local.set $val (call $guard-parameter-binding (local.get $param) (local.get $val)))
                        (local.set $out
                                   (struct.new $Pair
                                               (i32.const 0)
                                               (local.get $param)
                                               (struct.new $Pair
                                                           (i32.const 0)
                                                           (local.get $val)
                                                           (local.get $out))))
                        (br $loop)))
           (local.get $out))

     ;; extend-parameterization : any/c any/c ... -> parameterization?
     ;;   Build a lightweight overlay. The base parameterization is not
     ;;   mutated, and duplicate parameters are resolved by the later
     ;;   argument winning, matching Racket's parameterize behavior.
     (func $extend-parameterization (type $Prim>=1)
           (param $p    (ref eq)) ;; base parameterization or #f
           (param $args (ref eq)) ;; parameter/value rest list
           (result      (ref eq))
           (struct.new $Parameterization
                       (i32.const 0)
                       (local.get $p)
                       (call $build-parameterization-bindings
                             (local.get $args))))

     ;; $parameterization-ref : any/c any/c -> any/c
     ;;   Look up a parameter procedure in an overlay chain; returns
     ;;   $missing when no scoped binding exists.
     (func $parameterization-ref
           (param $paramz (ref eq)) ;; parameterization or #f
           (param $param  (ref eq)) ;; parameter procedure
           (result        (ref eq))
           (local $p        (ref eq))
           (local $bindings (ref eq))
           (local $pair     (ref $Pair))
           (local $key      (ref eq))
           (local $val      (ref eq))

           (local.set $p (local.get $paramz))
           (block $not-found
                  (loop $paramz-loop
                        (if (i32.eqz (ref.test (ref $Parameterization) (local.get $p)))
                            (then (br $not-found)))
                        (local.set $bindings
                                   (struct.get $Parameterization $bindings
                                               (ref.cast (ref $Parameterization)
                                                         (local.get $p))))
                        (block $bindings-done
                               (loop $bindings-loop
                                     (if (ref.eq (local.get $bindings) (global.get $null))
                                         (then (br $bindings-done)))
                                     (local.set $pair
                                                (ref.cast (ref $Pair) (local.get $bindings)))
                                     (local.set $key (struct.get $Pair $a (local.get $pair)))
                                     (local.set $bindings (struct.get $Pair $d (local.get $pair)))
                                     (local.set $pair
                                                (ref.cast (ref $Pair) (local.get $bindings)))
                                     (local.set $val (struct.get $Pair $a (local.get $pair)))
                                     (local.set $bindings (struct.get $Pair $d (local.get $pair)))
                                     (if (ref.eq (local.get $key) (local.get $param))
                                         (then (return (local.get $val))))
                                     (br $bindings-loop)))
                        (local.set $p
                                   (struct.get $Parameterization $base
                                               (ref.cast (ref $Parameterization)
                                                         (local.get $p))))
                        (br $paramz-loop)))
           (global.get $missing))

     ;; $parameter-value-or-global : procedure? any/c -> any/c
     ;;   Read a parameter from the current overlay, falling back to its
     ;;   global default cell.
     (func $parameter-value-or-global
           (param $param  (ref eq)) ;; parameter procedure
           (param $global (ref eq)) ;; fallback global value
           (result        (ref eq))
           (local $v (ref eq))
           (local.set $v
                      (call $parameterization-ref
                            (global.get $current-parameterization-value)
                            (local.get $param)))
           (if (result (ref eq))
               (ref.eq (local.get $v) (global.get $missing))
               (then (local.get $global))
               (else (local.get $v))))

     ;; $parameterization-set! : any/c any/c any/c -> i32
     ;;   Mutate the first scoped binding for param in paramz. Returns 1
     ;;   when an existing scoped binding was updated, otherwise 0.
     (func $parameterization-set!
           (param $paramz (ref eq)) ;; parameterization or #f
           (param $param  (ref eq)) ;; parameter procedure
           (param $val    (ref eq)) ;; new value
           (result        i32)
           (local $p        (ref eq))
           (local $bindings (ref eq))
           (local $pair     (ref $Pair))
           (local $val-pair (ref $Pair))
           (local $key      (ref eq))

           (local.set $p (local.get $paramz))
           (block $not-found
                  (loop $paramz-loop
                        (if (i32.eqz (ref.test (ref $Parameterization) (local.get $p)))
                            (then (br $not-found)))
                        (local.set $bindings
                                   (struct.get $Parameterization $bindings
                                               (ref.cast (ref $Parameterization)
                                                         (local.get $p))))
                        (block $bindings-done
                               (loop $bindings-loop
                                     (if (ref.eq (local.get $bindings) (global.get $null))
                                         (then (br $bindings-done)))
                                     (local.set $pair
                                                (ref.cast (ref $Pair) (local.get $bindings)))
                                     (local.set $key (struct.get $Pair $a (local.get $pair)))
                                     (local.set $bindings (struct.get $Pair $d (local.get $pair)))
                                     (local.set $val-pair
                                                (ref.cast (ref $Pair) (local.get $bindings)))
                                     (local.set $bindings
                                                (struct.get $Pair $d (local.get $val-pair)))
                                     (if (ref.eq (local.get $key) (local.get $param))
                                         (then
                                          (struct.set $Pair $a
                                                      (local.get $val-pair)
                                                      (local.get $val))
                                          (return (i32.const 1))))
                                     (br $bindings-loop)))
                        (local.set $p
                                   (struct.get $Parameterization $base
                                               (ref.cast (ref $Parameterization)
                                                         (local.get $p))))
                        (br $paramz-loop)))
           (i32.const 0))

     ;; $set-parameter-value-or-global! : procedure? any/c global-index -> void?
     ;;   Mutating a parameter inside a scoped overlay shadows that overlay;
     ;;   without an overlay, callers update the global cell themselves.
     (func $extend-current-parameterization!
           (param $param (ref eq)) ;; parameter procedure
           (param $val   (ref eq)) ;; new value
           (result       (ref eq))
           (if (call $parameterization-set!
                     (global.get $current-parameterization-value)
                     (local.get $param)
                     (local.get $val))
               (then (return (global.get $void))))
           (global.set $current-parameterization-value
                       (struct.new $Parameterization
                                   (i32.const 0)
                                   (global.get $current-parameterization-value)
                                   (struct.new $Pair
                                               (i32.const 0)
                                               (local.get $param)
                                               (struct.new $Pair
                                                           (i32.const 0)
                                                           (local.get $val)
                                                           (global.get $null)))))
           (global.get $void))

     ;; call-with-parameterization : parameterization? (-> any/c) -> any/c
     ;;   Install a poor-man parameterization while thunk runs. This is the
     ;;   dynamic-scoping half that the with-continuation-mark erasure lacks.
     (func $call-with-parameterization (type $Prim2)
           (param $paramz-raw (ref eq)) ;; parameterization?
           (param $thunk-raw  (ref eq)) ;; procedure?
           (result            (ref eq))

           (local $thunk   (ref $Procedure))
           (local $inv     (ref $ProcedureInvoker))
           (local $args    (ref $Args))
           (local $old     (ref eq))
           (local $res     (ref eq))
           (local $exn-val (ref eq))
           (local $thunk-name (ref eq))
           (local $thunk-debug-id (ref eq))

           (if (i32.eqz (ref.test (ref $Parameterization) (local.get $paramz-raw)))
               (then (call $raise-argument-error1
                           (global.get $symbol:call-with-parameterization)
                           (global.get $string:parameterization?)
                           (local.get $paramz-raw))
                     (unreachable)))
           (if (ref.eq (call $procedure? (local.get $thunk-raw))
                         (global.get $false))
               (then (call $raise-argument-error:procedure-expected/who
                           (global.get $symbol:call-with-parameterization)
                           (local.get $thunk-raw))
                     (unreachable)))
           (local.set $thunk (ref.cast (ref $Procedure) (local.get $thunk-raw)))
           (if (i32.eqz (call $procedure-arity-includes?/checked/i32 (local.get $thunk) (i32.const 0)))
               (then (call $raise-argument-error1
                           (global.get $symbol:call-with-parameterization)
                           (global.get $string:procedure-arity-0)
                           (local.get $thunk-raw))
                     (unreachable)))
           (local.set $inv   (struct.get $ProcedureInfo $invoke (struct.get $Procedure $info (local.get $thunk))))
           (local.set $args  (array.new $Args (global.get $null) (i32.const 0)))
           (if (i32.gt_u (global.get $debug-invoke-budget) (i32.const 0))
               (then
                (if (i32.le_u (global.get $debug-label102683-count) (i32.const 12))
                    (then
                     (local.set $thunk-name
                                (struct.get $Procedure $name (local.get $thunk)))
                     (local.set $thunk-debug-id (global.get $false))
                     (if (ref.test (ref $Closure) (local.get $thunk-raw))
                         (then
                          (local.set $thunk-debug-id
                                     (struct.get $Closure $debug-id
                                                 (ref.cast (ref $Closure)
                                                           (local.get $thunk-raw))))))
                     (drop (call $js-log
                                 (global.get $symbol:call-with-parameterization-primitive-entry)))
                     (drop (call $js-log
                                 (call $cons
                                       (call $cons (global.get $symbol:arg1-name)
                                             (call $cons (local.get $thunk-name)
                                                   (global.get $null)))
                                       (global.get $null))))
                     (drop (call $js-log
                                 (call $cons
                                       (call $cons (global.get $symbol:arg1-debug-id)
                                             (call $cons (local.get $thunk-debug-id)
                                                   (global.get $null)))
                                       (global.get $null))))))))
           (local.set $old   (global.get $current-parameterization-value))
           (global.set $current-parameterization-value (local.get $paramz-raw))
           (local.set $res
                      (block $done (result (ref eq))
                             (block $handler-block (result (ref eq))
                                    (try_table (result (ref eq))
                                               (catch $exn $handler-block)
                                               (call_ref $ProcedureInvoker
                                                         (local.get $thunk)
                                                         (local.get $args)
                                                         (local.get $inv))
                                               (br $done)))
                             (local.set $exn-val)
                             (global.set $current-parameterization-value
                                         (local.get $old))
                             (throw $exn (local.get $exn-val))
                             (unreachable)))
           (global.set $current-parameterization-value (local.get $old))
           (local.get $res))

     ;; cache-configuration : (integer-in 0 7) (-> any/c) -> any/c
     ;;   Small #%paramz cache used by racket/private/config during
     ;;   expander startup. Racket CS records these once per place; WebRacket
     ;;   keeps an eight-slot cache, enough for the current configuration
     ;;   slots 0, 1, 3, and 4.
     (func $cache-configuration (type $Prim2)
           (param $index-raw (ref eq)) ;; (integer-in 0 7)
           (param $thunk-raw (ref eq)) ;; procedure?
           (result           (ref eq))
           (local $raw   i32)
           (local $index i32)
           (local $cache (ref $Array))
           (local $thunk (ref $Procedure))
           (local $cached (ref eq))
           (local $invoke (ref $ProcedureInvoker))

           (if (i32.eqz (ref.test (ref i31) (local.get $index-raw)))
               (then (call $raise-argument-error1
                           (global.get $symbol:cache-configuration)
                           (global.get $string:cache-configuration-index)
                           (local.get $index-raw))
                     (unreachable)))
           (local.set $raw (i31.get_s (ref.cast (ref i31) (local.get $index-raw))))
           (if (i32.ne (i32.and (local.get $raw) (i32.const 1)) (i32.const 0))
               (then (call $raise-argument-error1
                           (global.get $symbol:cache-configuration)
                           (global.get $string:cache-configuration-index)
                           (local.get $index-raw))
                     (unreachable)))
           (local.set $index (i32.shr_s (local.get $raw) (i32.const 1)))
           (if (i32.gt_u (local.get $index) (i32.const 7))
               (then (call $raise-argument-error1
                           (global.get $symbol:cache-configuration)
                           (global.get $string:cache-configuration-index)
                           (local.get $index-raw))
                     (unreachable)))
           (if (ref.eq (call $procedure? (local.get $thunk-raw))
                         (global.get $false))
               (then (call $raise-argument-error:procedure-expected/who
                           (global.get $symbol:cache-configuration)
                           (local.get $thunk-raw))
                     (unreachable)))
           (local.set $thunk (ref.cast (ref $Procedure) (local.get $thunk-raw)))
           (if (i32.eqz (ref.test (ref $Array)
                                   (global.get $cache-configuration-values)))
               (then
                (global.set $cache-configuration-values
                            (array.new $Array
                                       (global.get $missing)
                                       (i32.const 8)))))
           (local.set $cache
                      (ref.cast (ref $Array)
                                (global.get $cache-configuration-values)))
           (local.set $cached (array.get $Array (local.get $cache) (local.get $index)))
           (if (i32.eqz (ref.eq (local.get $cached) (global.get $missing)))
               (then (return (local.get $cached))))
           (local.set $invoke (struct.get $ProcedureInfo $invoke (struct.get $Procedure $info (local.get $thunk))))
           (local.set $cached
                      (call_ref $ProcedureInvoker
                                (local.get $thunk)
                                (array.new $Args
                                           (global.get $null)
                                           (i32.const 0))
                                (local.get $invoke)))
           (array.set $Array (local.get $cache) (local.get $index) (local.get $cached))
           (local.get $cached))

     ;; current-compile-target-machine : [(or/c symbol? #f)] -> any/c
     ;;   Use the WebRacket target until a machine symbol or #f has been set.
     (func $current-compile-target-machine/get (type $Prim0)
           (result (ref eq))
           (local $v (ref eq))
           (local.set $v
                      (call $parameter-value-or-global
                            (global.get $prim:current-compile-target-machine)
                            (global.get $current-compile-target-machine-value)))
           (if (result (ref eq))
               (ref.eq (local.get $v) (global.get $missing))
               (then (global.get $symbol:webracket))
               (else (local.get $v))))

     (func $current-compile-target-machine/set (type $Prim1)
           (param $v (ref eq)) ;; machine symbol or #f
           (result   (ref eq))
           ,@(parameter-setter-forms 'current-compile-target-machine '$current-compile-target-machine-value))

     (func $current-compile-target-machine (type $Prim01)
           (param $v (ref eq)) ;; optional target machine value
           (result   (ref eq))

           (if (ref.eq (local.get $v) (global.get $missing))
               (then (return (call $current-compile-target-machine/get))))
           (call $current-compile-target-machine/set (local.get $v)))

     ;; current-compile-realm : [symbol?] -> symbol?
     ;;   Bootstrap parameter for expander compilation. Racket uses this
     ;;   realm to annotate generated procedures and module code; WebRacket
     ;;   defaults to 'racket and supports parameterize-style overrides.
     (func $current-compile-realm/get (type $Prim0)
           (result (ref eq))
           (local $v (ref eq))

           (local.set $v
                      (call $parameterization-ref
                            (global.get $current-parameterization-value)
                            (global.get $prim:current-compile-realm)))
           (if (result (ref eq))
               (ref.eq (local.get $v) (global.get $missing))
               (then
                (if (result (ref eq))
                    (ref.eq (global.get $current-compile-realm-value)
                            (global.get $false))
                    (then (global.get $symbol:racket))
                    (else (global.get $current-compile-realm-value))))
               (else (local.get $v))))

     (func $current-compile-realm/set (type $Prim1)
           (param $v (ref eq)) ;; realm symbol
           (result   (ref eq))
           ,@(parameter-setter-forms 'current-compile-realm '$current-compile-realm-value))

     (func $current-compile-realm (type $Prim01)
           (param $v (ref eq)) ;; optional realm symbol, default 'racket
           (result   (ref eq))

           (if (ref.eq (local.get $v) (global.get $missing))
               (then (return (call $current-compile-realm/get))))
           (call $current-compile-realm/set (local.get $v)))

     ;; default-current-print : any/c -> void?
     ;;   Suppress void results and log other values through the bootstrap bridge.
     (func $default-current-print (type $Prim1)
           (param $v (ref eq)) ;; any/c
           (result (ref eq))
           (if (ref.eq (local.get $v) (global.get $void))
               (then (return (global.get $void))))
           (drop (call $js-log (local.get $v)))
           (global.get $void))))
   (function-forms->runtime-helpers
    'typed-parameter-guards
    (map typed-parameter-guard-form typed-parameter-specs))
   (function-forms->runtime-helpers
    'typed-parameter-accessors
    (for/list ([spec (in-list typed-parameter-specs)]
               #:unless (memq (car spec) '(current-namespace current-compile-realm current-compile-target-machine
                                          current-thread-group current-logger)))
      (typed-parameter-form spec)))
   (function-forms->runtime-helpers
    'reader-printer-policy-parameter-forms
    reader-printer-policy-parameter-forms)))

;; parameter-core-runtime-helpers : (listof core-runtime-helper?)
;;   Enumerate parameterization helpers available in the standalone core runtime.
(define parameter-core-runtime-helpers
  (select-runtime-helpers parameter-runtime-helpers
                          (append parameterization-binding-promoted-runtime-helper-names
                                  current-pseudo-random-generator-core-runtime-helper-names
                                  compile-parameter-core-runtime-helper-names
                                  current-security-guard-core-runtime-helper-names
                                  current-custodian-core-runtime-helper-names
                                  current-print-core-runtime-helper-names
                                  current-readtable-core-runtime-helper-names
                                  namespace-parameter-core-runtime-helper-names
                                  parameter-width-core-runtime-helper-names
                                  parameter-error-rendering-core-runtime-helper-names)))

;; parameter-runtime-only-helpers : (listof core-runtime-helper?)
;;   Enumerate parameterization helpers used only by the monolithic runtime.
(define parameter-runtime-only-helpers
  (remove-runtime-helpers parameter-runtime-helpers
                          (append parameterization-binding-promoted-runtime-helper-names
                                  current-pseudo-random-generator-core-runtime-helper-names
                                  compile-parameter-core-runtime-helper-names
                                  current-security-guard-core-runtime-helper-names
                                  current-custodian-core-runtime-helper-names
                                  current-print-core-runtime-helper-names
                                  current-readtable-core-runtime-helper-names
                                  namespace-parameter-core-runtime-helper-names
                                  parameter-width-core-runtime-helper-names
                                  parameter-error-rendering-core-runtime-helper-names)))

(module+ test
  (require rackunit)

  ;; form-name : datum? -> symbol?
  ;;   Return the function name from a rendered helper form.
  (define (form-name form)
    (second form))

  (define parameter-helper-index
    (make-core-runtime-helper-index
     (append parameter-core-runtime-helpers
             parameter-runtime-only-helpers)))

  (check-equal?
   (map form-name (compile-parameter-runtime-helper-forms parameter-helper-index))
   compile-parameter-runtime-only-helper-names)

  (check-equal?
   (map form-name (current-security-guard-runtime-helper-forms parameter-helper-index))
   current-security-guard-runtime-only-helper-names)

  (check-equal?
   (map form-name (current-custodian-runtime-helper-forms parameter-helper-index))
   current-custodian-runtime-only-helper-names)

  (check-equal?
   (map form-name (current-pseudo-random-generator-runtime-helper-forms parameter-helper-index))
   current-pseudo-random-generator-runtime-only-helper-names)

  (check-equal?
   (map form-name (current-environment-variables-runtime-helper-forms parameter-helper-index))
   current-environment-variables-runtime-only-helper-names)

  (check-equal?
   (map form-name (current-print-runtime-helper-forms parameter-helper-index))
   current-print-runtime-only-helper-names)

  (check-equal?
   (map form-name (current-readtable-runtime-helper-forms parameter-helper-index))
   current-readtable-runtime-only-helper-names)

  (check-equal?
   (map form-name (current-read-interaction-runtime-helper-forms parameter-helper-index))
   current-read-interaction-runtime-only-helper-names)

  (check-equal?
   (map form-name (current-load-relative-directory-runtime-helper-forms parameter-helper-index))
   current-load-relative-directory-runtime-only-helper-names)

  (check-equal?
   (map form-name (parameterization-runtime-helper-forms parameter-helper-index))
   parameterization-runtime-only-helper-names)

  (check-equal?
   (map form-name (namespace-parameter-runtime-helper-forms parameter-helper-index))
   namespace-parameter-runtime-only-helper-names)

  (check-equal?
   (map form-name (parameterization-binding-runtime-helper-forms parameter-helper-index))
   parameterization-binding-runtime-only-helper-names)

  (define parameter-core-helper-index
    (make-core-runtime-helper-index parameter-core-runtime-helpers))

  (check-equal?
   (map form-name (compile-parameter-core-runtime-helper-forms
                   parameter-core-helper-index))
   compile-parameter-core-runtime-helper-names)

  (check-equal?
   (map form-name (current-security-guard-core-runtime-helper-forms
                   parameter-core-helper-index))
   current-security-guard-core-runtime-helper-names)

  (check-equal?
   (map form-name (current-custodian-core-runtime-helper-forms
                   parameter-core-helper-index))
   current-custodian-core-runtime-helper-names)

  (check-equal?
   (map form-name (current-pseudo-random-generator-core-runtime-helper-forms
                   parameter-core-helper-index))
   current-pseudo-random-generator-core-runtime-helper-names)

  (check-equal?
   (map form-name (current-readtable-core-runtime-helper-forms
                   parameter-core-helper-index))
   current-readtable-core-runtime-helper-names)

  (check-equal?
   (map form-name (namespace-parameter-core-runtime-helper-forms
                   parameter-core-helper-index))
   namespace-parameter-core-runtime-helper-names)

  (check-equal?
   (map form-name (parameter-width-core-runtime-helper-forms
                   parameter-core-helper-index))
   parameter-width-core-runtime-helper-names)

  (check-equal?
   (map form-name (parameter-error-rendering-core-runtime-helper-forms
                   parameter-core-helper-index))
   parameter-error-rendering-core-runtime-helper-names)

  (check-equal?
   (map form-name (parameterization-binding-core-runtime-helper-forms
                   parameter-core-helper-index))
   parameterization-binding-promoted-runtime-helper-names)

  (check-equal?
   (map form-name (parameterization-call-runtime-helper-forms parameter-helper-index))
   parameterization-call-runtime-only-helper-names)

  (check-equal?
   (map form-name (reader-printer-policy-parameter-helper-forms parameter-helper-index))
   reader-printer-policy-parameter-helper-names)

  (check-equal?
   (map form-name (parameter-width-runtime-helper-forms parameter-helper-index))
   parameter-width-runtime-only-helper-names)

  (check-equal?
   (map form-name (parameter-error-rendering-runtime-helper-forms parameter-helper-index))
   parameter-error-rendering-runtime-only-helper-names)

  (check-equal?
   (map form-name (parameter-directory-runtime-helper-forms parameter-helper-index))
   parameter-directory-runtime-only-helper-names)

  (check-equal?
   environment-parameter-global-names
   '($current-environment-variables-value))

  (check-equal?
   print-read-parameter-global-names
   '($current-print-value
     $current-read-interaction-value))

  (check-equal?
   error-rendering-handler-global-names
   '($error-value->string-handler-value
     $error-syntax->string-handler-value
     $error-syntax->name-handler-value
     $error-module-path->string-handler-value))

  (check-equal?
   compile-parameter-global-names
   '($current-compile-target-machine-value
     $current-compile-realm-value))

  (for ([name (in-list '($prim:current-input-port
                         $prim:current-output-port
                         $prim:current-error-port
                         $prim:js-log
                         $prim:current-print
                         $prim:current-read-interaction
                         $prim:error-value->string-handler
                         $prim:error-syntax->string-handler
                         $prim:error-module-path->string-handler))])
    (check-not-false
     (member name promoted-parameter-primitive-global-names)))

  (check-not-false
   (member '$print-as-expression-value
           reader-printer-policy-parameter-global-names))
  (check-not-false
   (member '$print-mpair-curly-braces-value
           reader-printer-policy-parameter-global-names))
  (check-not-false
   (member '$current-readtable-value
           reader-printer-policy-parameter-global-names))
  (check-not-false
   (member '$prim:print-as-expression
           reader-printer-policy-parameter-primitive-global-names))
  (check-not-false
   (member '$prim:print-mpair-curly-braces
           reader-printer-policy-parameter-primitive-global-names))
  (check-equal?
   (length reader-printer-policy-parameter-primitive-global-names)
   (length reader-printer-policy-parameter-specs))

  (check-equal?
   parameterization-global-names
   '($current-parameterization-value
     $break-enabled-key
     $exception-handler-key
     $parameterization-key
     $cache-configuration-values)))
