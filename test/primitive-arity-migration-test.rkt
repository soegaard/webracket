#lang racket

(require (only-in "support/primitive-reflection-reference.rkt"
                  enable-primitive-reflection-reference!))
(enable-primitive-reflection-reference!)

(require rackunit
         (prefix-in typed: racket/base)
         "support/constructor-call-cases.rkt"
         (only-in "support/typed-comparison-cases.rkt" typed-comparison-alias)
         (only-in "support/typed-count-cases.rkt" typed-count-primitives)
         (only-in "support/primitive-arithmetic-cases.rkt" arithmetic-primitives)
         (only-in "support/primitive-pair-list-cases.rkt" pair-list-primitives)
         (only-in "support/primitive-list-call-cases.rkt" list-call-primitives)
         (only-in "support/primitive-comparison-call-cases.rkt" comparison-primitives)
         (only-in "support/primitive-collection-cases.rkt" collection-primitives)
         (only-in "support/primitive-mutability-predicate-cases.rkt" mutability-predicate-primitives)
         (only-in "support/primitive-hash-cases.rkt" hash-operation-primitives)
         (only-in "support/primitive-unicode-cases.rkt" unicode-primitives)
         (only-in "support/primitive-numeric-predicate-cases.rkt" numeric-predicate-primitives)
         (only-in "support/primitive-numeric-operation-cases.rkt" numeric-operation-primitives)
         (only-in "support/primitive-elementary-math-cases.rkt" elementary-math-primitives)
         (only-in "support/primitive-fixnum-cases.rkt" fixnum-primitives)
         (only-in "support/primitive-flonum-cases.rkt" flonum-primitives)
         (only-in "support/primitive-text-cases.rkt" text-primitives)
         (only-in "support/primitive-port-cases.rkt" port-primitives)
         (only-in "support/primitive-bulk-port-cases.rkt" bulk-port-primitives)
         (only-in "support/primitive-path-cases.rkt" path-primitives)
         (only-in "support/primitive-treelist-cases.rkt" treelist-primitives)
         (only-in "support/primitive-vector-operation-cases.rkt" vector-operation-primitives)
         (only-in "../pkgs/webracket/primitives.rkt" [make-treelist renamed-make-treelist])
         (only-in racket/treelist [make-treelist native-make-treelist])
         (only-in "support/primitive-pair-selector-cases.rkt" pair-selector-primitives)
         (only-in "support/primitive-hash-traversal-cases.rkt" hash-traversal-arities hash-traversal-primitives)
         (only-in "support/primitive-exception-cases.rkt" exception-arities exception-primitives)
         (only-in "support/primitive-source-location-cases.rkt" source-location-arities source-location-primitives)
         (only-in "support/primitive-structure-cases.rkt" structure-arities structure-primitives)
         (only-in "support/primitive-procedure-cases.rkt" procedure-arities procedure-primitives)
         (only-in "support/primitive-date-time-cases.rkt" date-time-arities date-time-primitives)
         (only-in "support/primitive-boolean-parameter-cases.rkt" boolean-parameter-primitives)
         (only-in "support/primitive-dynamic-parameter-cases.rkt" dynamic-parameter-names)
         (only-in "support/primitive-runtime-resource-cases.rkt" runtime-resource-names runtime-resource-arities)
         (only-in "support/primitive-synchronization-cases.rkt" synchronization-names synchronization-arities)
         (only-in webracket/function [identity provider-identity] [compose provider-compose])
         "support/unary-predicate-cases.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-arity.rkt"
         "support/primitive-arity-catalog.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-semantics.rkt"
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-ffi-foreigns current-provider-owned-primitive-aliases)
         (only-in "../pkgs/webracket-lib/compiler/private/structs.rkt" foreign)
         (prefix-in compiler: (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                                      comp compiler-primitive? primitive-arity primitive-arity/legacy reset-ffi-primitives
                                      primitives ffi-primitives ffi-primitive?
                                      internal-treelist-debug-shape-symbol internal-immutable-hash-debug-shape-symbol
                                      internal-immutable-hamt-packed-bits-symbol internal-immutable-hash-root-metadata-symbol
                                      simplify-primitive-identifier primitive-direct-call-args)))

(module foreign-provider racket/base
  (provide not-id)
  (define (not x y) (list x y))
  (define not-id #'not))
(require (submod "." foreign-provider)
         (only-in racket/base [not renamed-not] [values renamed-values] [vector->values renamed-vector->values]
                  [print-box renamed-print-box] [read-accept-box native-read-accept-box]
                  [sync/timeout renamed-sync-timeout])
         (only-in "../pkgs/webracket/primitives.rkt"
                  [apply renamed-apply] [identity renamed-identity]
                  [make-date* renamed-make-date*] [seconds->date renamed-seconds->date]
                  [read-case-sensitive renamed-read-case-sensitive] [read-accept-box renamed-read-accept-box]
                  [hash->list renamed-hash->list] [hash-iterate-key+value renamed-hash-iterate-key+value]
                  [make-exn:fail:read:eof renamed-make-read-eof] [exn-message renamed-exn-message]
                  [make-exn:fail:filesystem:missing-module renamed-make-filesystem-missing]
                  [exn:fail:filesystem:missing-module? renamed-filesystem-missing?]
                  [exn:fail:filesystem:missing-module-path renamed-filesystem-missing-path]
                  [make-exn:fail:syntax:missing-module renamed-make-syntax-missing]
                  [make-srcloc renamed-make-srcloc] [datum->syntax renamed-datum-to-syntax]
                  [syntax-srclocs renamed-syntax-srclocs]))

(define arities (make-primitive-arity-table primitive-semantics-table))

;; without-facts : primitive-semantics? -> primitive-semantics?
;;   Remove every non-arity claim, leaving the positional call shapes untouched.
(define (without-facts entry)
  (struct-copy primitive-semantics entry
    [predicate 'unknown] [rewrites '()] [lowering 'unknown] [notes '()]
    [signatures
     (for/list ([signature (in-list (primitive-semantics-signatures entry))])
       (struct-copy primitive-signature signature
         [results 'unknown] [requirements '()]
         [behavior (primitive-behavior 'unknown 'unknown 'unknown 'unknown 'never)]))]))

(test-case "only the approved argument arities cross the adapter boundary"
  (define expected
    (append '(not fixnum? vector-ref make-vector box values call-with-values current-output-port)
            (map constructor-example-name constructor-examples)
            unary-predicate-names typed-count-primitives arithmetic-primitives pair-list-primitives list-call-primitives
            comparison-primitives collection-primitives pair-selector-primitives mutability-predicate-primitives
            hash-operation-primitives unicode-primitives numeric-predicate-primitives numeric-operation-primitives
            elementary-math-primitives fixnum-primitives flonum-primitives text-primitives
            port-primitives bulk-port-primitives path-primitives treelist-primitives vector-operation-primitives
            hash-traversal-primitives exception-primitives source-location-primitives structure-primitives
            procedure-primitives date-time-primitives boolean-parameter-primitives dynamic-parameter-names
            '(current-parameterization parameter? parameterization? call-with-parameterization)
            runtime-resource-names synchronization-names primitive-arity-only-names))
  (check-equal? (hash-count arities) (+ 795 (length primitive-arity-only-names)))
  (check-equal? (sort (hash-keys arities) symbol<? #:key cadr)
                (sort (map (lambda (name) (list 'core name)) expected) symbol<? #:key cadr))
  (check-true (immutable? arities))
  (check-equal? (make-primitive-arity-table
                (build-primitive-semantics-table (map without-facts primitive-semantics-entries))) arities)
  (define extra (parse-primitive-semantics 'future
                  '([binding (core future)] [signatures [() -> unknown]])))
  (check-equal? (make-primitive-arity-table
                (build-primitive-semantics-table (cons extra primitive-semantics-entries))) arities)
  (check-exn #rx"missing approved declaration"
             (lambda () (make-primitive-arity-table (hash-remove primitive-semantics-table '(core not))))))

(test-case "all approved arities match the independent legacy answers"
  (for ([name (in-list primitive-arity-pilot-names)])
    (define legacy (compiler:primitive-arity/legacy name))
    (define key (list 'core name))
    (define declared (hash-ref arities key))
    (if (memq name primitive-direct-only-arity-names)
        (check-false legacy (symbol->string name))
        (check-equal? declared legacy (symbol->string name)))
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-arity-mode mode])
        (define expected (if (eq? mode 'metadata) declared legacy))
        (check-equal? (primitive-arity-ref key (lambda () legacy)) expected)
        (check-equal? (compiler:primitive-arity name) expected)))
    (parameterize ([current-primitive-arity-mode 'metadata])
      (check-equal? (primitive-arity-ref key (lambda () (error 'legacy "unexpected lookup"))) declared))
    (printf "arity ~s: legacy ~s, metadata ~s\n" name legacy declared)))

(test-case "WebRacket treelist arities follow the core binding through renaming"
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-arity-mode mode])
      (check-equal? (compiler:primitive-arity #'renamed-make-treelist) '(1 2))
      (check-false (compiler:primitive-arity #'native-make-treelist))
      (parameterize ([current-provider-owned-primitive-aliases (seteq 'make-treelist)])
        (check-false (compiler:primitive-arity #'renamed-make-treelist))))))

(test-case "renamed vector->values retains its optional positional arity"
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-arity-mode mode])
      (check-equal? (compiler:primitive-arity #'renamed-vector->values) '(1 2 3))
      (parameterize ([current-provider-owned-primitive-aliases (seteq 'vector->values)])
        (check-false (compiler:primitive-arity #'renamed-vector->values))))))

(test-case "hash traversal arities agree with the baseline and follow renamed bindings"
  (for ([spec (in-list hash-traversal-arities)])
    (check-equal? (hash-ref arities (list 'core (car spec))) (cdr spec) (~a (car spec))))
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-arity-mode mode])
      (check-equal? (compiler:primitive-arity #'renamed-hash->list) '(1 2))
      (check-equal? (compiler:primitive-arity #'renamed-hash-iterate-key+value) '(2 3))
      (parameterize ([current-provider-owned-primitive-aliases (seteq 'hash->list)])
        (check-false (compiler:primitive-arity #'renamed-hash->list))))))

(test-case "exception arities agree with the baseline and follow renamed bindings"
  (for ([spec (in-list exception-arities)])
    (define name (car spec))
    (check-true (compiler:compiler-primitive? name) (~a name))
    (check-equal? (hash-ref arities (list 'core name)) (cdr spec) (~a name)))
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-arity-mode mode])
      (check-equal? (compiler:primitive-arity #'renamed-make-read-eof) 3)
      (check-equal? (compiler:primitive-arity #'renamed-exn-message) 1)
      (check-equal? (compiler:primitive-arity #'renamed-make-filesystem-missing) 3)
      (check-equal? (compiler:primitive-arity #'renamed-filesystem-missing?) 1)
      (check-equal? (compiler:primitive-arity #'renamed-filesystem-missing-path) 1)
      (check-equal? (compiler:primitive-arity #'renamed-make-syntax-missing) 4)
      (parameterize ([current-provider-owned-primitive-aliases
                      (seteq 'make-exn:fail:read:eof 'make-exn:fail:syntax:missing-module)])
        (check-false (compiler:primitive-arity #'renamed-make-read-eof))
        (check-false (compiler:primitive-arity #'renamed-make-syntax-missing))))))

(test-case "source-location and syntax arities follow core binding identity"
  (for ([spec (in-list source-location-arities)])
    (define name (car spec))
    (check-true (compiler:compiler-primitive? name) (~a name))
    (check-equal? (hash-ref arities (list 'core name)) (cdr spec) (~a name)))
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-arity-mode mode])
      (check-equal? (compiler:primitive-arity #'renamed-make-srcloc) 5)
      (check-equal? (compiler:primitive-arity #'renamed-datum-to-syntax) '(2 3 4 5))
      (check-equal? (compiler:primitive-arity #'renamed-syntax-srclocs) 1)
      (parameterize ([current-provider-owned-primitive-aliases (seteq 'datum->syntax)])
        (check-false (compiler:primitive-arity #'renamed-datum-to-syntax))))))

(test-case "structure factory arities follow the canonical binding"
  (for ([spec (in-list structure-arities)])
    (define name (car spec))
    (check-true (compiler:compiler-primitive? name) (~a name))
    (check-equal? (hash-ref arities (list 'core name)) (cdr spec) (~a name)))
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-arity-mode mode])
      (check-equal? (compiler:primitive-arity #'typed:make-struct-type) '(4 5 6 7 8 9 10 11))
      (check-equal? (compiler:primitive-arity #'typed:make-struct-type-property) '(1 2 3 4 5 6 7))
      (check-equal? (compiler:primitive-arity #'typed:make-struct-field-accessor) '(2 3 4 5))
      (parameterize ([current-provider-owned-primitive-aliases (seteq 'make-struct-type)])
        (check-false (compiler:primitive-arity #'typed:make-struct-type))))))

(test-case "procedure arities follow the core binding through renaming"
  (for ([spec (in-list procedure-arities)])
    (check-equal? (hash-ref arities (list 'core (car spec))) (cdr spec) (~a (car spec))))
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-arity-mode mode])
      (check-equal? (compiler:primitive-arity #'renamed-apply) (arity-at-least 2))
      (check-equal? (compiler:primitive-arity #'renamed-identity) 1)
      (check-false (compiler:primitive-arity #'provider-identity))
      (check-false (compiler:primitive-arity #'provider-compose)))))

(test-case "date and time arities match the calling convention through renamed imports"
  (for ([spec (in-list date-time-arities)])
    (check-equal? (hash-ref arities (list 'core (car spec))) (cdr spec) (~a (car spec))))
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-arity-mode mode])
      (check-equal? (compiler:primitive-arity #'renamed-make-date*) 12)
      (check-equal? (compiler:primitive-arity #'renamed-seconds->date) '(1 2)))))

(test-case "boolean policy arities apply to core identities and respect reader provider ownership"
  (for ([name (in-list boolean-parameter-primitives)])
    (check-equal? (hash-ref arities (list 'core name)) '(0 1) (~a name)))
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-arity-mode mode])
      (check-equal? (compiler:primitive-arity #'renamed-print-box) '(0 1))
      (check-equal? (compiler:primitive-arity #'renamed-read-case-sensitive) '(0 1))
      (check-equal? (compiler:primitive-arity #'renamed-read-accept-box) '(0 1))
      (check-false (compiler:primitive-arity #'native-read-accept-box))
      (parameterize ([current-provider-owned-primitive-aliases (seteq 'read-accept-box)])
        (check-false (compiler:primitive-arity #'renamed-read-accept-box))))))

(test-case "typed parameter arities agree with legacy and exclude provider-owned aliases"
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-arity-mode mode])
      (check-equal? (compiler:primitive-arity #'typed:current-print) '(0 1))
      (check-equal? (compiler:primitive-arity 'current-parameterization) 0)
      (check-equal? (compiler:primitive-arity #'typed:parameter?) 1)
      (check-equal? (compiler:primitive-arity 'call-with-parameterization) 2)
      (check-false (let ([current-print void])
                     (compiler:primitive-arity (quote-syntax current-print #:local))))
      (parameterize ([current-provider-owned-primitive-aliases (seteq 'current-readtable)])
        (check-false (compiler:primitive-arity #'typed:current-readtable))))))

(test-case "metadata is authoritative; comparison rejects a structurally valid wrong arity"
  (define wrong (parse-primitive-semantics 'not
                  '([binding (core not)] [signatures [([x any] [y any]) -> unknown]])))
  (define changed (make-primitive-arity-table (hash-set primitive-semantics-table '(core not) wrong)))
  (parameterize ([current-primitive-arity-mode 'compare])
    (check-exn #rx"arity disagreement.*core not.*legacy 1, metadata 2"
               (lambda () (primitive-arity-ref '(core not) (lambda () 1) #:arities changed)))
    (check-exn #rx"arity disagreement.*core boxed.*legacy #f, metadata 2"
               (lambda () (primitive-arity-ref '(core boxed) (lambda () #f)
                                               #:arities (hash-set arities '(core boxed) 2)))))
  (parameterize ([current-primitive-arity-mode 'metadata])
    (check-equal? (primitive-arity-ref '(core not) (lambda () (error 'legacy "unexpected lookup"))) 1)
    (check-equal? (primitive-arity-ref '(core not) (lambda () (error 'legacy "unexpected lookup")) #:arities changed) 2))
  (parameterize ([current-primitive-arity-mode 'legacy])
    (check-equal? (primitive-arity-ref '(core not) (lambda () 1) #:arities changed) 1))
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-arity-mode mode])
      (for ([key '(not (provider elsewhere not) (core future) (lexical not))])
        (check-eq? (primitive-arity-ref key (lambda () 'fallback)) 'fallback))))
  (check-exn exn:fail:contract? (lambda () (current-primitive-arity-mode 'typo))))

(test-case "runtime resource arities use verified core bindings"
  (for ([entry (in-list runtime-resource-arities)])
    (check-equal? (hash-ref arities (list 'core (car entry))) (cdr entry)))
  (define reference #'make-thread-cell)
  (check-equal? (compiler:primitive-arity reference) '(1 2))
  (check-false (let ([make-thread-cell void])
                 (compiler:primitive-arity (quote-syntax make-thread-cell #:local))))
  (parameterize ([current-provider-owned-primitive-aliases (seteq 'make-thread-cell)])
    (check-false (compiler:primitive-arity reference))))

(test-case "synchronization arities use verified core bindings"
  (for ([entry (in-list synchronization-arities)])
    (check-equal? (hash-ref arities (list 'core (car entry))) (cdr entry)))
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-arity-mode mode])
      (check-equal? (compiler:primitive-arity #'renamed-sync-timeout) (arity-at-least 1))))
  (check-false (let ([sync/timeout void])
                 (compiler:primitive-arity (quote-syntax sync/timeout #:local)))))

(test-case "renaming preserves ownership, while lexical and foreign bindings do not acquire core arities"
  ;; key : identifier? -> (or/c list? #f)
  ;;   Resolve a source reference against the compiler's canonical bindings.
  (define (key id) (primitive-arity-binding-key id compiler:simplify-primitive-identifier))
  (check-equal? (key #'renamed-not) '(core not))
  (check-equal? (key #'renamed-values) '(core values))
  (check-equal? (compiler:primitive-arity #'renamed-not) 1)
  (check-equal? (compiler:primitive-arity #'renamed-values) (arity-at-least 0))
  (check-false (key not-id))
  (check-false (compiler:primitive-arity not-id))
  (define lexical (let ([not (lambda () 'local)]) (quote-syntax not #:local)))
  (for ([id (list lexical (datum->syntax #f 'not))])
    (check-false (key id))
    (check-false (compiler:primitive-arity id)))
  (check-false (key 'not))
  (parameterize ([current-provider-owned-primitive-aliases (seteq 'not)])
    (check-false (compiler:primitive-arity #'renamed-not)))
  (check-equal? (compiler:primitive-arity #'renamed-not) 1))

(test-case "typed, arithmetic, and pair/list arities apply to verified renamed bindings"
  (for ([name (in-list (append typed-count-primitives arithmetic-primitives pair-list-primitives))])
    (define alias (datum->syntax #'renamed-not (typed-comparison-alias name)))
    (define old (compiler:primitive-arity/legacy name))
    (check-equal? (primitive-arity-binding-key alias compiler:simplify-primitive-identifier) (list 'core name))
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-arity-mode mode])
        (check-equal? (compiler:primitive-arity alias) old)
        (parameterize ([current-provider-owned-primitive-aliases (seteq name)])
          (check-false (compiler:primitive-arity alias)))))))

(test-case "FFI overrides and parse resets cannot reuse cached core arities"
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-arity-mode mode])
      (check-equal? (compiler:primitive-arity 'not) 1)
      (dynamic-wind
        void
        (lambda ()
          (for ([n '(2 3)])
            (parameterize ([current-ffi-foreigns
                            (list (foreign 'not "probe" "foreignNot" (make-list n 'value) '(value)))])
              (compiler:reset-ffi-primitives)
              (check-equal? (compiler:primitive-arity 'not) n)
              (check-false (compiler:primitive-arity #'renamed-not)))))
        compiler:reset-ffi-primitives)
      (check-equal? (compiler:primitive-arity 'not) 1)))
  (for ([name '(+ string-ref void)])
    (check-equal? (compiler:primitive-arity name) (compiler:primitive-arity/legacy name))))

(test-case "FFI-only names leave the registry when the declarations change"
  (define core-names compiler:primitives)
  (define foreign-names '(ffi-reset-first ffi-reset-second))
  (dynamic-wind
    void
    (lambda ()
      (for ([name (in-list foreign-names)])
        (parameterize ([current-ffi-foreigns
                        (list (foreign 'not "probe" "foreignNot" '(value value) '(value))
                              (foreign name "probe" "foreignOnly" '(value) '(value)))])
          (compiler:reset-ffi-primitives)
          (check-equal? compiler:primitives (cons name core-names))
          (check-equal? compiler:ffi-primitives (list name 'not))
          (for ([candidate (in-list foreign-names)])
            (check-equal? (compiler:compiler-primitive? candidate) (eq? candidate name))
            (check-equal? (compiler:ffi-primitive? candidate) (eq? candidate name))))))
    compiler:reset-ffi-primitives)
  (check-equal? compiler:primitives core-names)
  (check-equal? compiler:ffi-primitives '())
  (check-true (compiler:compiler-primitive? 'not))
  (check-false (compiler:ffi-primitive? 'not))
  (for ([name (in-list foreign-names)])
    (check-false (compiler:compiler-primitive? name))
    (check-false (compiler:ffi-primitive? name))))

(test-case "optional direct-call padding remains unchanged in every mode"
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-arity-mode mode])
      (check-equal? (compiler:primitive-direct-call-args 'make-vector '(n)) '(n (global.get $missing)))
      (check-equal? (compiler:primitive-direct-call-args 'make-vector '(n fill)) '(n fill))
      (check-equal? (compiler:primitive-direct-call-args 'current-output-port '()) '((global.get $missing)))
      (check-equal? (compiler:primitive-direct-call-args 'current-output-port '(port)) '(port)))))

(test-case "a direct-only helper reports a source error for the wrong argument count"
  (check-exn #rx"wrong number of arguments: string-take"
             (lambda () (compiler:comp (datum->syntax #f '(string-take "abcd"))))))

(test-case "unsafe direct calls retain their ABI-specific argument minimums"
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-arity-mode mode])
      (check-exn #rx"too few arguments: unsafe-fx<"
                 (lambda () (compiler:comp (datum->syntax #f '(unsafe-fx< 1)))))
      (check-exn #rx"too few arguments: unsafe-fxand"
                 (lambda () (compiler:comp (datum->syntax #f '(unsafe-fxand))))))))

(test-case "internal diagnostics retain their explicit arities in every mode"
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-arity-mode mode])
      (for ([name (in-list (list compiler:internal-treelist-debug-shape-symbol
                                 compiler:internal-immutable-hash-debug-shape-symbol
                                 compiler:internal-immutable-hamt-packed-bits-symbol
                                 compiler:internal-immutable-hash-root-metadata-symbol))]
            [arity '(1 1 2 1)])
        (check-equal? (compiler:primitive-arity name) arity)))))
