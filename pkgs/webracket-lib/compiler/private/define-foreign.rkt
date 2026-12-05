#lang racket/base
(provide ffi-file->foreigns
         ffi-file->foreign-docs
         foreigns-deduplicate
         foreign->import
         foreign->primitive
         ffi-import-name
         ffi-wrapper-name
         ffi-global-name
         foreigns->primitive-names)
;;;
;;; Foreign Function Interface
;;;

;; The actual declarations of foreign functions are placed
;; in external files, such as "dom.ffi" (for the functions
;; that manipulate the DOM).
;;
;; An .ffi file contains declarations of the form:

;;   (define-foreign racket-name
;;     #:module "document"
;;     #:name   "create-text-node"
;;     (-> (string) (extern/raw)))       ; params → result
;;
;;   (define-foreign set-attribute!
;;     #:module "document"
;;     #:name   "set-attribute!"
;;     (-> (extern string string) void))

;; Calling 
;;     (ffi-file->foreigns "dom.ffi")
;; will validate all declarations, and return a list
;; of `foreign` structures.

#;(struct foreign (racket-name    ; the Racket primitive, we are defining
                   module-name    ; name of imported module
                   host-name      ; name in the imported module
                   argument-types ; list of argument types
                   result-types   ; list of result types
                   ) #:transparent)

;; The main interface for the compiler is:

(define (ffi-file->foreigns file-path)
  (define forms (read-forms-from-file file-path))
  (for-each validate-form forms)
  (for/list ([form forms])
    (define-values (racket-name mod name type doc mdn)
      (define-foreign-parts form))
    (void doc mdn)
    (foreign (syntax-e racket-name)
             (syntax-e mod)
             (syntax-e name)
             (argument-types type)
             (result-types type))))

(define (ffi-file->foreign-docs file-path)
  (define forms (read-forms-from-file file-path))
  (for-each validate-form forms)
  (for/list ([form forms])
    (define-values (racket-name mod name type doc mdn)
      (define-foreign-parts form))
    (foreign-doc
     (foreign (syntax-e racket-name)
              (syntax-e mod)
              (syntax-e name)
              (argument-types type)
              (result-types type))
     (and doc (syntax-e doc))
     (and mdn (syntax-e mdn)))))

;; The types are as follows:

;; Type language (initial)
;;   string        — Racket string, marshaled as FASL → linear memory.
;;   string/symbol - accepts string or symbol as argument - a string is sent via fasl
;;   string/nullish — result-only; JS null/undefined map to #f, strings map to Racket strings.
;;   value         — arbitrary Racket value, marshaled as FASL → linear memory.
;;   extern/raw    — $External wrapper around externref.
;;   extern        — externref; JS null maps to #f, others to $External.
;;   extern/null   — alias for `extern` (JS null maps to #f).
;;   extern/undefined — externref; JS undefined maps to #f, others to $External.
;;   extern/nullish — externref; JS null/undefined map to #f, others to $External.
;;   i32           — fixnum → i32 ;   signed
;;   u32           — fixnum → u32 ; unsigned
;;   f64           — flonum → f64 (checked)
;;   boolean       - #f/#t  → i32  (0/1)

;; Using `void` instead of (<result-type> ...) is equivalent to ().



;; The following are the parts needed for `ffi-file->foreigns`.

(require (for-syntax racket/base)
         (only-in racket/list append* drop-right last take)
         (only-in racket/path path-only)
         racket/runtime-path
         "structs.rkt")

(module+ test
  (require rackunit))


; read-forms-from-file : file-path -> list-of-syntax
;   Read all forms, expanding `include-ffi` recursively.
(define (read-forms-from-file file-path)
  (define (read-forms-from-file* path seen)
    (define canonical (simplify-path (path->complete-path path)))
    (when (member canonical seen)
      (error 'read-forms-from-file
             "cyclic include-ffi reference: ~a"
             path))
    (define source-name canonical)
    (with-input-from-file canonical
      (λ ()
        (for*/list ([form (in-port (λ (in) (read-syntax source-name in)))]
                    [expanded (in-list (expand-ffi-form form canonical (cons canonical seen)))])
          expanded))))

  (define (expand-ffi-form form current-path seen)
    (define maybe-list (syntax->list form))
    (cond
      [(and maybe-list
            (pair? maybe-list)
            (eq? (syntax-e (car maybe-list)) 'include-ffi))
       (unless (= (length maybe-list) 2)
         (raise-syntax-error 'include-ffi
                             "expected `(include-ffi path)`"
                             form))
       (define include-path-stx (cadr maybe-list))
       (unless (string? (syntax-e include-path-stx))
         (raise-syntax-error 'include-ffi
                             "expected a string path"
                             form include-path-stx))
       (define include-path
         (let ([p (syntax-e include-path-stx)])
           (if (path? p) p (string->path p))))
       (define resolved
         (build-path (or (path-only current-path) current-path)
                     include-path))
       (read-forms-from-file* resolved seen)]
      [else
       (list form)]))

  (read-forms-from-file* file-path '()))


;; We use `syntax-case*` with the comparison function `literal=?`
;; to avoid problems with bindings for `string`, `void` etc.

(define (literal=? x y)
  (eq? (syntax-e x) (syntax-e y)))

;; define-foreign-parts : syntax? ->
;;   values racket-name-stx mod-stx name-stx type-stx maybe-doc-stx maybe-mdn-stx
;; Supports optional keyword/value metadata pairs before the final type:
;;   #:module <string> (required)
;;   #:name   <string> (required)
;;   #:doc    <string> (optional)
;;   #:mdn    <string> (optional)
(define (define-foreign-parts form)
  (define who 'define-foreign)
  (define xs (syntax->list form))
  (unless (and xs (>= (length xs) 5))
    (raise-syntax-error who "malformed define-foreign form" form))
  (define head (car xs))
  (unless (eq? (syntax-e head) 'define-foreign)
    (raise-syntax-error who "expected a define-foreign form" form head))
  (define racket-name (cadr xs))
  (define tail (cddr xs))
  (unless (pair? tail)
    (raise-syntax-error who "missing type in define-foreign form" form))
  (define type (last tail))
  (define opts (drop-right tail 1))

  (define mod #f)
  (define name #f)
  (define doc #f)
  (define mdn #f)

  (let loop ([ys opts])
    (unless (null? ys)
      (unless (pair? (cdr ys))
        (raise-syntax-error who "missing value for keyword option" form (car ys)))
      (define k (syntax-e (car ys)))
      (define v (cadr ys))
      (case k
        [(#:module) (set! mod v)]
        [(#:name)   (set! name v)]
        [(#:doc)    (set! doc v)]
        [(#:mdn)    (set! mdn v)]
        [else
         (raise-syntax-error who
                             "unknown option in define-foreign; expected #:module, #:name, #:doc, or #:mdn"
                             form (car ys))])
      (loop (cddr ys))))

  (unless mod
    (raise-syntax-error who "missing required option #:module" form))
  (unless name
    (raise-syntax-error who "missing required option #:name" form))
  (values racket-name mod name type doc mdn))

(define (validate-base-argument-type who form type)
  (syntax-case* type (boolean string string/symbol value extern extern/raw i32 u32 f64) literal=?
    [boolean       #t]
    [string        #t]
    [string/symbol #t]
    [value         #t]
    [extern        #t]
    [extern/raw    #t]
    [i32           #t]
    [u32           #t]
    [f64           #t]
    [_
     (raise-syntax-error who "expected an argument type, got: "
                         form type)]))

(define (validate-base-result-type who form type)
  (syntax-case* type (boolean string string/nullish value extern extern/raw extern/null extern/undefined extern/nullish i32 u32 f64) literal=?
    [boolean        #t]
    [string         #t]
    [string/nullish #t]
    [value          #t]
    [extern         #t]
    [extern/raw     #t]
    [extern/null    #t]
    [extern/undefined #t]
    [extern/nullish #t]
    [i32            #t]
    [u32            #t]
    [f64            #t]
    [void           #t]  ; synonym for ()
    [_
     (raise-syntax-error who "expected a result type, got: "
                         form type)]))

(define (validate-argument-types who form types)
  (syntax-case types ()
    [(arg-type ...) (for ([arg-type (syntax->list #'(arg-type ...))])
                      (validate-base-argument-type who form arg-type))]
    [_ (raise-syntax-error who "expected a list of argument types, got: "
                           form types)]))

(define (validate-result-types who form types)
  (syntax-case types ()
    [(arg-type ...) (for ([arg-type (syntax->list #'(arg-type ...))])
                      (validate-base-result-type who form arg-type))]
    [_ (raise-syntax-error who "expected a list of result types, got: "
                           form types)]))
                                                

(define (validate-form form)
  (define who 'define-foreign)
  (define-values (racket-name mod name type doc mdn)
    (define-foreign-parts form))
  (unless (identifier? racket-name)
    (raise-syntax-error who
                        "expected a symbol for the racket name"
                        form racket-name))
  (unless (string? (syntax-e mod))
    (raise-syntax-error who
                        "expected a string for the module name"
                        form mod))
  (unless (string? (syntax-e name))
    (raise-syntax-error who
                        "expected a string for the host name"
                        form name))
  (when doc
    (unless (string? (syntax-e doc))
      (raise-syntax-error who
                          "expected a string for #:doc"
                          form doc)))
  (when mdn
    (unless (string? (syntax-e mdn))
      (raise-syntax-error who
                          "expected a string for #:mdn"
                          form mdn)))
  (syntax-case type (->)
    [(-> arg-types void) ; void is the same as ()
     (let ()
       (validate-argument-types who form #'arg-types))]
    [(-> arg-types result-types)
     (let ()
       (validate-argument-types who form #'arg-types)
       (validate-result-types   who form #'result-types))]
    [_
     (raise-syntax-error who
                         (string-append
                          "expected a type specification of the form "
                          "(-> (<argument-type> ...) (<result-type> ...))")
                         form type)])
  #t)

;; Note: After validation we can assume the form has the correct form.

(define (argument-types type)
  (syntax-case* type (define-foreign -> void) literal=?
    [(-> arg-types result-types)
     (syntax->datum #'arg-types)]))

(define (result-types type)
  (syntax-case* type (define-foreign -> void) literal=?
    [(-> arg-types result-types)
     (let ()
       (define out (syntax->datum #'result-types))
       (if (eq? out 'void)
           '()
           out))]))

;; foreigns-deduplicate : symbol? (listof foreign?) -> (listof foreign?)
;;   Remove duplicate foreign declarations by Racket primitive name while
;;   preserving the first occurrence. Repeated identical declarations are
;;   allowed; conflicting redeclarations are rejected.
(define (foreigns-deduplicate who foreigns)
  (define seen (make-hasheq))
  (for/list ([f (in-list foreigns)]
             #:unless
             (let ([name (foreign-racket-name f)])
               (define prev (hash-ref seen name #f))
               (cond
                 [(not prev)
                  (hash-set! seen name f)
                  #f]
                 [(equal? prev f)
                  #t]
                 [else
                  (error who
                         "conflicting duplicate foreign declaration for ~a: ~a vs ~a"
                         name prev f)])))
    f))

(module+ test
  (define-runtime-path standard-ffi "../ffi/standard.ffi")
  (define-runtime-path array-ffi "../ffi/array.ffi")

  (define standard+array-foreigns
    (append (ffi-file->foreigns standard-ffi)
            (ffi-file->foreigns array-ffi)))

  (define deduped-standard+array
    (foreigns-deduplicate 'test standard+array-foreigns))

  (check-equal?
   (length
    (filter (λ (f) (eq? (foreign-racket-name f) 'js-undefined))
            deduped-standard+array))
   1)

  (check-true
   (< (length deduped-standard+array)
      (length standard+array-foreigns)))

  (check-exn
   exn:fail?
   (λ ()
     (foreigns-deduplicate
      'test
      (list (foreign 'dup "m1" "name" '(value) '(value))
            (foreign 'dup "m2" "name" '(value) '(value)))))))

;;;
;;; Generate Code for the WebAssembly runtime
;;;

(require racket/match
         racket/format
         racket/string
         (only-in "primitives-db.rkt" primitive-db primitive-info-name)
         (only-in "wasm-utils.rkt" $ prim:))

(define core-primitive-names
  (for/hasheq ([entry (in-list primitive-db)])
    (values (primitive-info-name entry) #t)))
(define ffi-primitive-prefix "ffi:primitive:")

;; ffi-wasm-stem : symbol? -> symbol?
;;   Keep FFI aliases distinct from core primitives and from other FFI aliases.
(define (ffi-wasm-stem name)
  (define text (symbol->string name))
  (if (or (hash-has-key? core-primitive-names name)
          (string-prefix? text ffi-primitive-prefix))
      (string->symbol (string-append ffi-primitive-prefix text))
      name))

;; ffi-wrapper-name : symbol? -> symbol?
;;   Name the Wasm function that converts arguments and calls a host import.
(define (ffi-wrapper-name name)
  ($ (ffi-wasm-stem name)))

;; ffi-global-name : symbol? -> symbol?
;;   Name the Wasm global storing the first-class foreign procedure.
(define (ffi-global-name name)
  ($ (prim: (ffi-wasm-stem name))))

;; ffi-import-name : foreign? -> symbol?
;;   Keep the Wasm import ID paired with the wrapper's ID.
(define (ffi-import-name f)
  (string->symbol (~a (ffi-wrapper-name (foreign-racket-name f)) "/imported")))

;; Import Declarations

(define (foreign->import f)
  (match f
    [(foreign racket-name module-name host-name argument-types result-types)
     (define $racket-name/imported (ffi-import-name f))
     `(func ,$racket-name/imported
            (import ,module-name ,host-name)
            ,@(argument-types->wasm-import-parameters argument-types)
            ,@(result-types->wasm-import-results      result-types))]))

(define (argument-types->wasm-import-parameters argument-types)
  (for/list ([t argument-types])
    `(param ,(argument-type->wasm-import-parameter t))))

(define (argument-type->wasm-import-parameter type)
  (case type
    [(boolean)       'i32]         ; 0 or 1 
    [(string)        'i32]         ; index into linear memory
    [(string/symbol) 'i32]         ; index into linear memory
    [(value)         'i32]         ; index into linear memory
    [(extern)        'externref]
    [(extern/raw)    'externref]
    [(extern/null)   'externref]
    [(extern/undefined) 'externref]
    [(extern/nullish) 'externref]
    [(i32)           'i32]
    [(u32)           'i32]
    [(f64)           'f64]
    [else
     (error 'argument-type->wasm-import-parameter
            "expected type, got: ~a"
            type)]))


(define (result-types->wasm-import-results result-types)
  (map result-type->wasm-import-result result-types))

(define (result-type->wasm-import-value-type type)
  (case type
    [(boolean) 'i32]
    [(string)  'externref]   ; raw JS string, converted in the wrapper
    [(string/nullish) 'externref]
    [(value)   'i32]         ; index into linear memory
    [(extern)  'externref]
    [(extern/raw) 'externref]
    [(extern/null) 'externref]
    [(extern/undefined) 'externref]
    [(extern/nullish) 'externref]
    [(i32)     'i32]
    [(u32)     'i32]
    [(f64)     'f64]
    [else
     (error 'result-type->wasm-import-value-type
            "expected type, got: ~a"
            type)]))

(define (result-type->wasm-import-result type)
  `(result ,(result-type->wasm-import-value-type type)))


;; Primitive wrapper for the imported function

(define (argument-type->wasm-primitive-expected type)
  (case type
    [(boolean)       '(ref eq)]         ; any non-false value counts as true
    [(string)        '(ref $String)]    ; index into linear memory
    [(string/symbol) '(ref eq)]         ; index into linear memory
    [(value)         '(ref eq)]         ; index into linear memory
    [(extern)        '(ref $External)]
    [(extern/raw)    '(ref $External)]
    [(i32)           '(ref i31)]
    [(u32)           '(ref i31)]
    [(f64)           '(ref $Flonum)]
    [else
     (error argument-type->wasm-primitive-expected
            "expected type, got: ~a"
            type)]))


(define (foreign->primitive f)
  (match f
    [(foreign racket-name module-name host-name argument-types result-types)
     (define $racket-name          (ffi-wrapper-name racket-name))
     (define $racket-name/imported (ffi-import-name f))
     (define wide-ffi-wrapper?     (> (length argument-types) 6))
     (define $prim-type
       (if wide-ffi-wrapper?
           '$Prim>=0
           (string->symbol (~a "$Prim" (length argument-types)))))

     (define (fasl-needed? t) (member t '(string string/symbol string/nullish value)))
     (define fasl-needed-for-arguments? (ormap fasl-needed? argument-types))
     (define fasl-needed-for-results?   (ormap fasl-needed? result-types))

     ;; Wide wrappers receive one rest-list parameter and then declare two
     ;; helper locals before the generated argument/import locals.
     (define local-start-index (if wide-ffi-wrapper? 3 (length argument-types)))
     (define (param-index  argument-index)
       (if wide-ffi-wrapper? (local-index argument-index) argument-index))
     (define (local-index  argument-index) (+      local-start-index  argument-index))
     (define (import-index argument-index) (+ local-start-index
                                              (length argument-types)
                                              argument-index))
     (define (argument-ref argument-index)
       (define raw `(local.get ,(param-index argument-index)))
       (if wide-ffi-wrapper?
           `(ref.as_non_null ,raw)
           raw))
     
     `(func ,$racket-name
            (type ,$prim-type)
            ;; Arguments
            ,@(if wide-ffi-wrapper?
                  '((param $rest (ref eq)))
                  (for/list ([t argument-types])  `(param (ref eq))))

            ;; Result
            (result (ref eq))              ;; todo - just one return value for now

            ;; Locals
            ,@(if wide-ffi-wrapper?
                  '((local $ffi-argc i32)
                    (local $ffi-rest-cursor (ref eq)))
                  '())
            
            ;;   - each argument will be type checked and converted
            ;;     they are stored in (local-index i)
            ,@(for/list ([t argument-types])
                (define expected
                  (if wide-ffi-wrapper?
                      '(ref null eq)
                      (argument-type->wasm-primitive-expected t)))
                `(local ,expected))
            ;;   - the types needed for the /imported function
            ;;     they are stored in import-index
            ,@(for/list ([t argument-types])
                (define converted (argument-type->wasm-import-parameter t))
                `(local ,converted))

            ;; The indices of the above locals are fixed, so named locals
            ;; need to come below.
            
            ;;  - if fasl is needed for arguments, produce helper locals here
            ,@(if fasl-needed-for-arguments?
                  `((local $fasl-index i32)           ;; current write ptr in linear memory
                    (local $bs         (ref eq))      ;; temp for returned bytes-as-(ref eq)
                    (local $b          (ref $Bytes))  ;; casted bytes
                    (local $len        i32))          ;; length just copied
                  '())
            ;; - a local to hold the results (only if one is expected)
            ,@(match result-types
                [(list t)
                 `((local $results ,(result-type->wasm-import-value-type t)))]
                [_ '()])
            ;; - a local to hold host exceptions caught from foreign imports
            (local $ffi-host externref)

            ,@(if wide-ffi-wrapper?
                  `((local.set $ffi-rest-cursor (local.get $rest))
                    (local.set $ffi-argc (i32.const 0))
                    (block $ffi-count-done
                      (loop $ffi-count-loop
                        (if (ref.eq (local.get $ffi-rest-cursor) (global.get $null))
                            (then (br $ffi-count-done)))
                        (if (i32.eqz (ref.test (ref $Pair) (local.get $ffi-rest-cursor)))
                            (then (call $raise-unexpected-argument (local.get $ffi-rest-cursor))
                                  (unreachable)))
                        (local.set $ffi-argc
                                   (i32.add (local.get $ffi-argc) (i32.const 1)))
                        (local.set $ffi-rest-cursor
                                   (struct.get $Pair $d
                                               (ref.cast (ref $Pair)
                                                         (local.get $ffi-rest-cursor))))
                        (br $ffi-count-loop)))
                    (if (i32.ne (local.get $ffi-argc)
                                (i32.const ,(length argument-types)))
                        (then
                         (call $primitive-invoke:raise-arity-error
                               (ref.cast (ref $PrimitiveProcedure)
                                         (global.get ,(ffi-global-name racket-name)))
                               (local.get $ffi-argc))
                         (unreachable)))
                    (local.set $ffi-rest-cursor (local.get $rest))
                    ,@(for/list ([t argument-types] [i (in-naturals)])
                        `(block
                          (local.set ,(local-index i)
                                     (struct.get $Pair $a
                                                 (ref.cast (ref $Pair)
                                                           (local.get $ffi-rest-cursor))))
                          (local.set $ffi-rest-cursor
                                     (struct.get $Pair $d
                                                 (ref.cast (ref $Pair)
                                                           (local.get $ffi-rest-cursor)))))))
                  '())
            
            ;; 0. Type check - fail early
            ,@(for/list ([t argument-types] [i (in-naturals)])
                (define test
                  (match t                    
                    ['string/symbol `(i32.or (ref.test (ref $String) (local.get ,(param-index i)))
                                             (ref.test (ref $Symbol) ,(argument-ref i)))]
                    ; Any non-false value counts as true. So we can accept any value as argument.
                    ['boolean       `(i32.const 1)] ; any value is accepted

                    [_              (define expected (argument-type->wasm-primitive-expected t))
                                    `(ref.test ,expected ,(argument-ref i))]))
                `(if (i32.eqz ,test)
                     ; TODO  Call a more specific error function that includes the type.
                     (then (call $raise-unexpected-argument ,(argument-ref i))
                           (unreachable))))

            ;; 1. Extract the values from the parameters and store them in the locals.
            ;;    I.e. extract (param-index i) and store into (local-index i)            
            ,@(for/list ([t argument-types] [i (in-naturals)])
                (match t
                  ['i32 ; signed
                   `(local.set ,(local-index i)
                               (ref.cast (ref i31) ,(argument-ref i)))]
                  ['u32 ; unsigned
                   `(local.set ,(local-index i)
                               (ref.cast (ref i31) ,(argument-ref i)))]
                  ['f64
                   `(local.set ,(local-index i)
                               (ref.cast (ref $Flonum)
                                         ,(argument-ref i)))]
                  ['boolean
                   `(local.set ,(local-index i) ,(argument-ref i))]
                  ['string
                   `(local.set ,(local-index i)
                               (ref.cast (ref $String)
                                         ,(argument-ref i)))]
                  ['string/symbol
                   `(local.set ,(local-index i)
                               (if (result (ref $String))
                                   (ref.test (ref $Symbol) ,(argument-ref i))
                                   (then (ref.cast (ref $String) (call $symbol->string
                                                                       ,(argument-ref i))))
                                   (else (ref.cast (ref $String) ,(argument-ref i)))))]
                  ['value
                   `(local.set ,(local-index i) ,(argument-ref i))]
                  ['extern
                   `(local.set ,(local-index i) (ref.cast (ref $External) ,(argument-ref i)))]
                  [_
                   `(local.set ,(local-index i) ,(argument-ref i))]))
            
            ;; 2. Convert the expected values into types for the /imported function
            ;;    I.e. convert (local-index i) and store into (import-index i)
            ;;    The types `value` and `string` converts into indiced returned by the fasl.
            ,@(if fasl-needed-for-arguments?
                  `((local.set $fasl-index (i32.const 0))) ;; start of FASL area
                  '())
            
            ,@(for/list ([t argument-types] [i (in-naturals)])
                (match t
                  ['i32
                   ;; pass-through primitives
                   `(local.set ,(import-index i)
                               (i32.shr_s (i31.get_s
                                           (ref.cast (ref i31)
                                                     ,(argument-ref i)))
                                          (i32.const 1)))]
                  ['u32
                   ;; pass-through primitives
                   `(local.set ,(import-index i)
                               (i32.shr_u (i31.get_u
                                           (ref.cast (ref i31)
                                                     ,(argument-ref i)))
                                          (i32.const 1)))]
                  ['f64
                   `(local.set ,(import-index i)
                               (struct.get $Flonum $v
                                           (ref.cast (ref $Flonum)
                                                     ,(argument-ref i))))]
                  ['boolean                    
                   `(local.set ,(import-index i)
                               (if (result i32)
                                   (ref.eq ,(argument-ref i) (global.get $false))
                                   (then (i32.const 0))
                                   (else (i32.const 1))))]

                  [(or 'string 'string/symbol)
                   ;; 1) FASL-encode directly to a bytes object (port = #f)
                   ;; 2) Copy bytes to linear memory at $fasl-index
                   ;; 3) Store old $fasl-index as the import argument
                   ;; 4) Advance $fasl-index by the length
                   `(block
                     (local.set ,(import-index i) (local.get $fasl-index))
                     (local.set $bs  (call $s-exp->fasl (local.get ,(local-index i))
                                           (global.get $false)))
                     (local.set $b   (ref.cast (ref $Bytes) (local.get $bs)))
                     (local.set $len (call $copy-bytes-to-memory (local.get $b)
                                           (local.get $fasl-index)))
                     (local.set $fasl-index
                                (i32.add (local.get $fasl-index) (local.get $len))))]
                  ['value
                   `(block
                     (local.set ,(import-index i) (local.get $fasl-index))
                     (local.set $bs  (call $s-exp->fasl ,(argument-ref i)
                                           (global.get $false)))
                     (local.set $b   (ref.cast (ref $Bytes) (local.get $bs)))
                     (local.set $len (call $copy-bytes-to-memory (local.get $b)
                                           (local.get $fasl-index)))
                     (local.set $fasl-index
                                (i32.add (local.get $fasl-index) (local.get $len))))]
                  ['extern
                   `(local.set ,(import-index i)
                               (struct.get $External $v
                                           (ref.cast (ref $External)
                                                     ,(argument-ref i))))]                   
                  [_
                   `(local.set ,(import-index i) ,(argument-ref i))]))
            
            ;; 3) call the host function
            ,(case (length result-types)
               [(0)
                `(block $ffi-call-ok
                        (local.set $ffi-host
                                   (block $ffi-call-catch (result externref)
                                          (try_table
                                           (result externref)
                                           (catch $ffi-host-exn $ffi-call-catch)
                                           (call ,$racket-name/imported
                                                 ,@(for/list ([i (in-range (length argument-types))])
                                                     `(local.get ,(import-index i))))
                                           (br $ffi-call-ok))))
                        (call $raise-ffi-host-exception
                              (local.get $ffi-host))
                        (unreachable))]
               [else
                `(block $ffi-call-ok
                        (local.set $ffi-host
                                   (block $ffi-call-catch (result externref)
                                          (try_table
                                           (result externref)
                                           (catch $ffi-host-exn $ffi-call-catch)
                                           (local.set $results
                                                      (call ,$racket-name/imported
                                                            ,@(for/list ([i (in-range (length argument-types))])
                                                                `(local.get ,(import-index i)))))
                                           (br $ffi-call-ok))))
                        (call $raise-ffi-host-exception
                              (local.get $ffi-host))
                        (unreachable))])
                     
            ;; 4) Convert the result
            ,(match result-types
               [(list 'i32) ; to fixnum
                `(return
                  (ref.i31 (i32.shl (local.get $results) (i32.const 1))))]
               [(list 'u32) ; to exact fixnum when possible, otherwise flonum
                `(return
                  (if (result (ref eq))
                      (i32.le_u (local.get $results) (i32.const #x1fffffff))
                      (then (ref.i31 (i32.shl (local.get $results) (i32.const 1))))
                      (else (struct.new $Flonum
                                        (i32.const 0)
                                        (f64.convert_i32_u (local.get $results))))))]
               [(list 'f64) ; to flonum
                `(return
                  (struct.new $Flonum (i32.const 0) (local.get $results)))]
               [(list 'boolean) ; either 0 or 1 as an i32
                `(return
                  (if (result (ref eq))
                      (local.get $results)
                      (then (global.get $true))
                      (else (global.get $false))))]                  
               [(list 'string) ; a string is returned as an index into linear memory
                `(return
                  (call $linear-memory->string
                        (call $js-external-string->string
                              (ref.as_non_null (local.get $results)))))]
               [(list 'string/nullish)
                `(return
                  (if (result (ref eq))
                      (call $js-external-nullish? (local.get $results))
                      (then (global.get $false))
                      (else
                       (call $linear-memory->string
                             (call $js-external-string->string
                                   (ref.as_non_null (local.get $results)))))))]
               [(list 'value) ; a value is returned as an index into linear memory
                `(return
                  (call $linear-memory->value (local.get $results)))]
               [(list 'extern/raw) ; wrap externref in our External box
                `(return
                  (struct.new $External
                              (i32.const 0)              ;; $hash = 0 (lazy)
                              (local.get $results)))]    ;; externref payload
               [(list 'extern) ; JS null => #f, otherwise wrap externref
                `(return
                  (if (result (ref eq))
                      (ref.is_null (local.get $results))
                      (then (global.get $false))
                      (else (struct.new $External
                                        (i32.const 0)      ;; $hash = 0 (lazy)
                                        (local.get $results)))))]
               [(list 'extern/null) ; JS null => #f, otherwise wrap externref
                `(return
                  (if (result (ref eq))
                      (ref.is_null (local.get $results))
                      (then (global.get $false))
                      (else (struct.new $External
                                        (i32.const 0)      ;; $hash = 0 (lazy)
                                        (local.get $results)))))]
               [(list 'extern/undefined) ; JS undefined => #f, otherwise wrap externref
                `(return
                  (if (result (ref eq))
                      (call $js-external-undefined? (local.get $results))
                      (then (global.get $false))
                      (else (struct.new $External
                                        (i32.const 0)      ;; $hash = 0 (lazy)
                                        (local.get $results)))))]
               [(list 'extern/nullish) ; JS null or undefined => #f, otherwise wrap externref
                `(return
                  (if (result (ref eq))
                      (call $js-external-nullish? (local.get $results))
                      (then (global.get $false))
                      (else (struct.new $External
                                        (i32.const 0)      ;; $hash = 0 (lazy)
                                        (local.get $results)))))]
               [_
                `(return (global.get $void))]))]))

;;;
;;;
;;;

; foreigns->primitive-names : list of `foreign` -> list of symbols
(define (foreigns->primitive-names fs)
  (map foreign-racket-name fs))

(module+ test
  (define (collect-local-set-indices wat)
    (let loop ([x wat])
      (cond
        [(and (pair? x) (eq? (car x) 'local.set) (integer? (cadr x)))
         (cons (cadr x) (append* (map loop (cddr x))))]
        [(pair? x)
         (append* (map loop x))]
        [else '()])))

  (define wide-ffi-primitive
    (foreign->primitive
     (foreign 'test-wide "m" "h"
              '(extern f64 f64 f64 f64 f64 i32)
              '())))

  (define u32-result-primitive
    (foreign->primitive
     (foreign 'test-u32 "m" "h" '() '(u32))))

  (define (contains-subform? wat needle)
    (let loop ([x wat])
      (cond
        [(equal? x needle) #t]
        [(pair? x) (ormap loop x)]
        [else #f])))

  (check-equal?
   (take (collect-local-set-indices wide-ffi-primitive) 7)
   '(3 4 5 6 7 8 9))

  (check-true
   (for/and ([idx (in-list '(10 11 12 13 14 15 16))])
     (and (member idx (collect-local-set-indices wide-ffi-primitive))
          #t)))

  (check-true
   (contains-subform?
    u32-result-primitive
    '(i32.le_u (local.get $results) (i32.const 536870911))))

  (check-true
   (contains-subform?
    u32-result-primitive
    '(struct.new $Flonum
                 (i32.const 0)
                 (f64.convert_i32_u (local.get $results))))))

;;;
;;; TEST
;;;

;; (require racket/pretty)

;; (define fs (ffi-file->foreigns "dom.ffi"))
;; 'IMPORTS
;; (pretty-print (map foreign->import fs))
;; 'PRIMITIVES
;; (pretty-print (map foreign->primitive fs))
