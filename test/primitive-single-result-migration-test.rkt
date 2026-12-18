#lang racket

(require (only-in "support/primitive-reflection-reference.rkt"
                  enable-primitive-reflection-reference!))
(enable-primitive-reflection-reference!)

(require rackunit
         (prefix-in typed: racket/base)
         (only-in webracket/primitives string-find [string-find renamed-string-find])
         "support/constructor-call-cases.rkt"
         (only-in "support/typed-comparison-cases.rkt" typed-comparison-alias)
         (only-in "support/typed-count-cases.rkt" typed-count-primitives)
         (only-in "support/primitive-arithmetic-cases.rkt" arithmetic-primitives)
         (only-in "support/primitive-pair-list-cases.rkt" pair-list-primitives)
         (only-in "support/primitive-list-call-cases.rkt" list-call-primitives list-call-result-refinements)
         (only-in "support/primitive-comparison-call-cases.rkt" comparison-primitives comparison-result-refinements)
         (only-in "support/primitive-collection-cases.rkt" collection-primitives collection-result-refinements)
         (only-in "support/primitive-mutability-predicate-cases.rkt" mutability-predicate-primitives)
         (only-in "support/primitive-hash-cases.rkt"
                  hash-operation-primitives hash-lookup-primitives hash-single-result-refinements)
         (only-in "support/primitive-unicode-cases.rkt" unicode-primitives)
         (only-in "support/primitive-numeric-predicate-cases.rkt"
                  numeric-predicate-primitives numeric-predicate-refinements)
         (only-in "support/primitive-numeric-operation-cases.rkt"
                  numeric-operation-primitives numeric-operation-multiple-results numeric-operation-single-refinements)
         (only-in "support/primitive-elementary-math-cases.rkt"
                  elementary-math-primitives elementary-math-single-refinements)
         (only-in "support/primitive-fixnum-cases.rkt" fixnum-primitives fixnum-single-refinements)
         (only-in "support/primitive-flonum-cases.rkt" flonum-primitives flonum-single-refinements)
         (only-in "support/primitive-text-cases.rkt" text-primitives text-single-refinements)
         (only-in "support/primitive-port-cases.rkt" port-primitives port-single-refinements)
         (only-in "support/primitive-bulk-port-cases.rkt" bulk-port-primitives bulk-port-single-refinements)
         (only-in "support/primitive-path-cases.rkt" path-arities path-primitives path-single-refinements)
         (only-in "support/primitive-treelist-cases.rkt" treelist-arities treelist-primitives)
         (only-in "support/primitive-vector-operation-cases.rkt"
                  vector-operation-arities vector-operation-primitives vector-operation-multiple-results
                  vector-operation-single-refinements)
         (only-in "support/primitive-hash-traversal-cases.rkt"
                  hash-traversal-arities hash-traversal-primitives hash-traversal-single-refinements)
         (only-in "support/primitive-exception-cases.rkt"
                  exception-arities exception-primitives exception-single-refinements)
         (only-in "support/primitive-source-location-cases.rkt"
                  source-location-primitives source-location-single-refinements)
         (only-in "support/primitive-structure-cases.rkt"
                  structure-primitives structure-single-refinements structure-multiple-results)
         (only-in "support/primitive-procedure-cases.rkt"
                  procedure-single-primitives procedure-single-refinements)
         (only-in "support/primitive-date-time-cases.rkt" date-time-primitives date-time-single-refinements)
         (only-in "support/primitive-boolean-parameter-cases.rkt"
                  boolean-parameter-primitives boolean-parameter-single-refinements)
         (only-in "support/primitive-dynamic-parameter-cases.rkt"
                  dynamic-parameter-names dynamic-parameter-single-refinements)
         (only-in "support/primitive-runtime-resource-cases.rkt"
                  runtime-resource-names runtime-resource-single-refinements)
         (only-in "support/primitive-synchronization-cases.rkt"
                  synchronization-names synchronization-single-refinements synchronization-variable-results)
         (only-in "../pkgs/webracket/primitives.rkt"
                  [treelist-ref renamed-treelist-ref] [treelist-split-at renamed-treelist-split-at]
                  [hash->list renamed-hash->list] [hash-iterate-key+value renamed-hash-iterate-key+value]
                  [make-exn:fail:read:eof renamed-make-read-eof]
                  [make-exn:fail:syntax:missing-module renamed-make-syntax-missing]
                  [datum->syntax renamed-datum-to-syntax])
         (only-in "support/primitive-pair-selector-cases.rkt" pair-selector-primitives)
         "support/unary-predicate-cases.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-single-result.rkt"
         "support/primitive-arity-catalog.rkt"
         (only-in "../pkgs/webracket-lib/compiler/private/primitive-inventory.rkt" core-primitive-registration-names)
         "../pkgs/webracket-lib/compiler/private/primitive-semantics.rkt"
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-ffi-foreigns current-provider-owned-primitive-aliases
                  current-debug-allocations? current-debug-procedures?)
         (only-in "../pkgs/webracket-lib/compiler/private/structs.rkt" foreign variable)
         (prefix-in compiler: (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                                      comp single-valued-primitive? single-valued-primitive?/legacy
                                      reset-ffi-primitives simplify-primitive-identifier
                                      parse unexpand simplify-LFE unparse-all unparse-LFE reset-counter!))
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand))

(module foreign-provider racket/base
  (provide not-id symbol-id path-id vector-element-id reverse-id string-find-id)
  (define (not x) (values x x))
  (define (string->symbol x) (values x x))
  (define (path->string x) (values x x))
  (define (vector*-ref v i) (values v i))
  (define (reverse x) (values x x))
  (define (string-find s needle) (values s needle))
  (define not-id #'not)
  (define symbol-id #'string->symbol)
  (define path-id #'path->string)
  (define vector-element-id #'vector*-ref)
  (define reverse-id #'reverse)
  (define string-find-id #'string-find))
(require (submod "." foreign-provider)
         (only-in racket/base [not renamed-not] [fixnum? renamed-fixnum?]
                  [make-vector renamed-make-vector] [box renamed-box]
                  [current-output-port renamed-port] [vector-ref renamed-vector-ref]
                  [path->string renamed-path->string] [split-path renamed-split-path]
                  [vector*-ref renamed-vector*-ref] [vector->values renamed-vector->values]
                  [reverse renamed-reverse]))

(define results (make-primitive-single-result-table primitive-semantics-table))

(define reviewed-refusal-names
  '(call-with-values print-values hash-iterate-key+value module-path-index-split
    make-impersonator-property make-struct-type make-struct-type-property partition
    port-next-location quotient/remainder split-at split-at-right split-path treelist-split-at
    unsafe-immutable-hash-iterate-key+value values vector->values vector-split-at vector-split-at-right))

;; Exclude the entries whose runtime behavior was reviewed separately.
(define reviewed-positional-names
  (remove* (append primitive-repaired-dispatch-arity-names primitive-direct-only-arity-names)
           reviewed-primitive-behavior-names))

(define reviewed-positional-agreements
  (for/list ([name (in-list reviewed-positional-names)]
             #:do [(define entry (primitive-semantics-ref primitive-semantics-table (list 'core name)))]
             #:when (and (compiler:single-valued-primitive?/legacy name)
                         (for/and ([signature (in-list (primitive-semantics-signatures entry))])
                           (match (primitive-signature-results signature)
                             [(list 'values _) #t]
                             [_ #f]))))
    name))

(define reviewed-positional-refinements '(reverse string-find))
(define unsafe-core-refinements
  '(unsafe-vector-ref unsafe-vector*-ref unsafe-struct? unsafe-sealed-struct?))
(define reviewed-reflection-fallback-proofs
  '(continuation-prompt-available? error floating-point-bytes->real fx-/wraparound
    instance-set-variable-value! make-inspector raise raise-argument-error
    raise-argument-error* raise-arguments-error unsafe-fl/ unsafe-flmax unsafe-flmin
    unsafe-fx-/wraparound unsafe-fx< unsafe-fx<= unsafe-fx= unsafe-fx> unsafe-fx>=
    unsafe-fxand unsafe-fxior unsafe-fxxor))
(define exact-typed-results (remq 'string->symbol typed-count-primitives))
(define treelist-single-refinements (remq 'treelist-split-at treelist-primitives))

;; without-behavior : primitive-semantics? -> primitive-semantics?
;;   Remove non-result facts to ensure they cannot grant permission in this adapter.
(define (without-behavior entry)
  (struct-copy primitive-semantics entry
    [predicate 'unknown] [rewrites '()] [lowering 'unknown] [notes '()]
    [signatures
     (for/list ([signature (in-list (primitive-semantics-signatures entry))])
       (struct-copy primitive-signature signature
         [requirements '()]
         [behavior (primitive-behavior 'unknown 'unknown 'unknown 'unknown 'never)]))]))

(test-case "the projection contains only reviewed proofs and refusals"
  (define expected
    (append '(not fixnum? make-vector box boxed unboxed current-output-port vector-ref)
            unsafe-core-refinements
            (map constructor-example-name constructor-examples)
            unary-predicate-names typed-count-primitives arithmetic-primitives pair-list-primitives list-call-primitives
            comparison-primitives collection-primitives pair-selector-primitives mutability-predicate-primitives
            (remove* hash-lookup-primitives hash-operation-primitives)
            (remq 'char-grapheme-step unicode-primitives) numeric-predicate-primitives
            (remove* numeric-operation-multiple-results numeric-operation-primitives)
            elementary-math-primitives fixnum-primitives flonum-primitives text-primitives
            (remq 'port-next-location port-primitives) bulk-port-primitives
            (remq 'split-path path-primitives) treelist-single-refinements
            (remove* vector-operation-multiple-results vector-operation-primitives)
            (remq 'hash-iterate-key+value hash-traversal-primitives)
            exception-primitives source-location-primitives
            (remove* (map car structure-multiple-results) structure-primitives)
            procedure-single-primitives date-time-primitives boolean-parameter-primitives
            dynamic-parameter-names '(current-parameterization parameter? parameterization?)
            runtime-resource-names
            (remove* synchronization-variable-results synchronization-names)
            reviewed-positional-agreements reviewed-positional-refinements
            reviewed-reflection-fallback-proofs))
  (check-equal? (length reviewed-positional-agreements) 139)
  (check-equal? (hash-count results) (+ (length expected) (length reviewed-refusal-names)))
  (check-equal? (sort (hash-keys results) symbol<? #:key cadr)
                (sort (map (lambda (name) (list 'core name)) (append expected reviewed-refusal-names))
                      symbol<? #:key cadr))
  (check-true (immutable? results))
  (for ([name (in-list expected)])
    (check-true (hash-ref results (list 'core name)) (~a name)))
  (check-equal? (make-primitive-single-result-table
                (build-primitive-semantics-table (map without-behavior primitive-semantics-entries))) results)
  (define extra (parse-primitive-semantics 'future
                  '([binding (core future)] [signatures [() -> (values any)]])))
  (check-equal? (make-primitive-single-result-table
                (build-primitive-semantics-table (cons extra primitive-semantics-entries))) results)
  (check-exn #rx"missing approved declaration"
             (lambda () (make-primitive-single-result-table (hash-remove primitive-semantics-table '(core not))))))

(test-case "reviewed positional entries require explicit approval for a new proof"
  (for ([name (in-list reviewed-positional-names)]
        #:unless (or (memq name reviewed-positional-agreements)
                     (memq name reviewed-positional-refinements)
                     (memq name unsafe-core-refinements)
                     (memq name reviewed-reflection-fallback-proofs)
                     (memq name reviewed-refusal-names)))
    (define key (list 'core name))
    (define legacy (compiler:single-valued-primitive?/legacy name))
    (check-false (hash-has-key? results key) (~a name))
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-single-result-mode mode])
        (check-equal? (compiler:single-valued-primitive? name) legacy (~a name))))))

(test-case "reviewed normal-result facts agree with the independent legacy answers"
  (for ([name (in-list primitive-single-result-pilot-names)]
        #:unless (memq name (append '(boxed unboxed vector-ref string->symbol)
                                    reviewed-positional-refinements unsafe-core-refinements
                                    list-call-result-refinements
                                    comparison-result-refinements collection-result-refinements
                                    hash-single-result-refinements numeric-predicate-refinements
                                    numeric-operation-single-refinements elementary-math-single-refinements
                                    fixnum-single-refinements flonum-single-refinements text-single-refinements
                                    port-single-refinements bulk-port-single-refinements path-single-refinements
                                    treelist-single-refinements vector-operation-single-refinements
                                    hash-traversal-single-refinements exception-single-refinements
                                    source-location-single-refinements structure-single-refinements
                                    procedure-single-refinements date-time-single-refinements
                                    boolean-parameter-single-refinements dynamic-parameter-single-refinements
                                    runtime-resource-single-refinements synchronization-single-refinements)))
    (define legacy (compiler:single-valued-primitive?/legacy name))
    (check-true legacy)
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-single-result-mode mode])
        (check-equal? (primitive-single-result-ref (list 'core name) (lambda () legacy)) legacy)
        (check-equal? (compiler:single-valued-primitive? name) legacy)))
    (parameterize ([current-primitive-single-result-mode 'metadata])
      (check-true (primitive-single-result-ref (list 'core name) (lambda () (error 'legacy "unexpected reflection")))))
    (printf "single-result agreement ~s: legacy ~s, metadata ~s\n" name legacy (hash-ref results (list 'core name)))))

(test-case "unsafe core vector reads and structure predicates return one value and respect provider ownership"
  (for ([name (in-list unsafe-core-refinements)])
    (check-false (compiler:single-valued-primitive?/legacy name))
    (parameterize ([current-primitive-single-result-mode 'compare])
      (check-false (primitive-single-result-ref (list 'core name) (lambda () #f))))
    (parameterize ([current-primitive-single-result-mode 'metadata])
      (check-true (compiler:single-valued-primitive? name))
      (parameterize ([current-provider-owned-primitive-aliases (seteq name)])
        (check-false (compiler:single-valued-primitive? name))))))

(test-case "compiler box proofs apply only to the internal helpers"
  (for ([name '(boxed unboxed)])
    (check-false (compiler:single-valued-primitive?/legacy name))
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-single-result-mode mode])
        (check-equal? (compiler:single-valued-primitive? name) (eq? mode 'metadata))))
    (parameterize ([current-provider-owned-primitive-aliases (seteq name)])
      (check-false (compiler:single-valued-primitive? name))))
  (let ([boxed values] [unboxed values])
    (check-false (compiler:single-valued-primitive? (quote-syntax boxed #:local)))
    (check-false (compiler:single-valued-primitive? (quote-syntax unboxed #:local)))))

(test-case "Wasm keeps shared compiler box operations and omits their result checks"
  (define source #'(lambda (arg) (let ([x 0]) (set! x (+ x arg)) (cons x (lambda () x)))))
  (for ([mode '(legacy metadata)])
    (define seen (mutable-seteq))
    ;; inspect : datum? -> void?
    ;;   Check each store independently of the generated variable names.
    (define (inspect form)
      (match form
        [`(block (local.set ,x (call ,(and op (or '$boxed '$unboxed)) ,_)) ,rest ...)
         (set-add! seen op)
         (check-equal? rest (if (eq? mode 'legacy)
                                `((local.set ,x (call $expect-one-value (local.get ,x))))
                                '()))]
        [(? list?) (for-each inspect form)]
        [_ (void)]))
    (parameterize ([current-primitive-single-result-mode mode])
      (inspect (compiler:comp source)))
    (check-true (set=? seen (seteq '$boxed '$unboxed)))))

(test-case "runtime resource refinements only establish one normal result"
  (for ([name (in-list runtime-resource-single-refinements)])
    (check-false (compiler:single-valued-primitive?/legacy name))
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-single-result-mode mode])
        (check-equal? (compiler:single-valued-primitive? name) (eq? mode 'metadata))))))

(test-case "synchronization result proofs allow arbitrary callback results"
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-single-result-mode mode])
      (for ([name (in-list synchronization-single-refinements)])
        (check-equal? (compiler:single-valued-primitive? name) (eq? mode 'metadata)))
      (for ([name (in-list synchronization-variable-results)])
        (check-false (compiler:single-valued-primitive? name))))))

(test-case "false, unknown, conditional, and partial-signature claims cannot become proofs"
  (for ([result '((values) (values any any) unknown never (same-values xs) (values #:rest any))])
    (define wrong (parse-primitive-semantics 'not
                    `([binding (core not)] [signatures [(#:rest [xs any]) -> ,result]])))
    (define changed (make-primitive-single-result-table (hash-set primitive-semantics-table '(core not) wrong)))
    (check-false (hash-ref changed '(core not)))
    (parameterize ([current-primitive-single-result-mode 'compare])
      (check-exn #rx"result disagreement.*core not.*legacy #t, metadata #f"
                 (lambda () (primitive-single-result-ref '(core not) (lambda () #t) #:results changed))))
    (parameterize ([current-primitive-single-result-mode 'metadata])
      (check-false (primitive-single-result-ref '(core not) (lambda () (error 'legacy "unexpected fallback")) #:results changed)))
    (parameterize ([current-primitive-single-result-mode 'legacy])
      (check-true (primitive-single-result-ref '(core not) (lambda () #t) #:results changed))))
  (define partial (parse-primitive-semantics 'current-output-port
                    '([binding (core current-output-port)]
                      [signatures [() -> (values output-port)] [([port output-port]) -> unknown]])))
  (check-false (hash-ref (make-primitive-single-result-table
                         (hash-set primitive-semantics-table '(core current-output-port) partial))
                        '(core current-output-port)))
  (parameterize ([current-primitive-single-result-mode 'metadata])
    (check-true (primitive-single-result-ref '(core not) (lambda () (error 'legacy "unexpected reflection")))))
  (check-exn exn:fail:contract? (lambda () (current-primitive-single-result-mode 'typo))))

(test-case "renaming preserves identity; lexical, foreign and unbound references stay conservative"
  (for ([id (list #'renamed-not #'renamed-fixnum? #'renamed-make-vector #'renamed-box #'renamed-port #'renamed-vector-ref)]
        [name '(not fixnum? make-vector box current-output-port vector-ref)])
    (check-equal? (primitive-single-result-binding-key id compiler:simplify-primitive-identifier) (list 'core name))
    ;; The existing vector-ref refinement is visible only in metadata mode.
    (parameterize ([current-primitive-single-result-mode 'metadata])
      (check-true (compiler:single-valued-primitive? id))
      (check-true (compiler:single-valued-primitive? (variable id)))))
  (define lexical (let ([not (lambda (x) (values x x))]) (quote-syntax not #:local)))
  (for ([id (list not-id lexical (datum->syntax #f 'not))])
    (check-false (primitive-single-result-binding-key id compiler:simplify-primitive-identifier))
    (check-false (compiler:single-valued-primitive? id))
    (check-false (compiler:single-valued-primitive? (variable id))))
  (check-false (primitive-single-result-binding-key 'not compiler:simplify-primitive-identifier)))

(test-case "FFI overrides, provider aliases and parse resets cannot inherit a cached proof"
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-single-result-mode mode])
      (check-true (compiler:single-valued-primitive? 'not))
      (parameterize ([current-provider-owned-primitive-aliases (seteq 'not)])
        (check-false (compiler:single-valued-primitive? 'not))
        (check-false (compiler:single-valued-primitive? #'renamed-not)))
      (dynamic-wind
        void
        (lambda ()
          (for ([types '((value) ())])
            (parameterize ([current-ffi-foreigns (list (foreign 'not "probe" "foreignNot" '(value) types))])
              (compiler:reset-ffi-primitives)
              (check-false (compiler:single-valued-primitive? 'not))
              (check-false (compiler:single-valued-primitive? #'renamed-not)))))
        compiler:reset-ffi-primitives)
      (check-true (compiler:single-valued-primitive? 'not)))))

(test-case "reviewed refusals use metadata and preserve existing single-value checks"
  (for ([name (in-list reviewed-refusal-names)])
    (define key (list 'core name))
    (check-false (hash-ref results key) (~a name))
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-single-result-mode mode])
        (check-false (compiler:single-valued-primitive? name) (~a name))))
    (parameterize ([current-primitive-single-result-mode 'metadata])
      (check-false (primitive-single-result-ref key (lambda () (error 'legacy "unexpected reflection")))
                   (~a name))))
  (check-equal? (primitive-single-result-binding-key #'renamed-vector->values compiler:simplify-primitive-identifier)
                '(core vector->values))
  (define wrong (parse-primitive-semantics 'values
                  '([binding (core values)] [signatures [(#:rest [xs any]) -> (values any)]])))
  (check-exn #rx"unexpected single result.*core values"
             (lambda () (make-primitive-single-result-table (hash-set primitive-semantics-table '(core values) wrong)))))

(test-case "unreviewed primitives match the conservative reference answer"
  (define undecided
    (filter (lambda (name) (not (hash-has-key? results (list 'core name)))) core-primitive-registration-names))
  (check-equal? (length undecided) 483)
  (for ([name (in-list undecided)])
    (check-false (compiler:single-valued-primitive?/legacy name) (~a name)))
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-single-result-mode mode])
      (for ([name (in-list undecided)])
        (check-false (compiler:single-valued-primitive? name) (~a name)))
      (for ([key '(not (provider elsewhere not) (core apply) (core future))])
        (define called? #f)
        (check-false (primitive-single-result-ref key (lambda () (set! called? #t) #f)))
        (check-equal? called? (not (eq? mode 'metadata))))))
  (check-false (compiler:single-valued-primitive? #f)))

(test-case "legacy, comparison and metadata produce the same simplified expressions"
  (for ([stx (list #'(lambda (x) (let ([r (not x)]) r))
                   #'(lambda (x) (let ([r (fixnum? x)]) r))
                   #'(lambda (n) (let ([r (make-vector n)]) r))
                   #'(lambda (x) (let ([r (box x)]) r))
                   #'(let ([r (current-output-port)]) r)
                   #'(lambda (p) (let ([r (current-output-port p)]) r))
                   #'(let ([r (box (values))]) r)
                   #'(let ([r (not (values 1 2))]) r)
                   #'(lambda (producer consumer) (let ([r (call-with-values producer consumer)]) r))
                   #'(lambda (box) (let ([r (box 7)]) r)))])
    (define input (compiler:parse (compiler:unexpand (topexpand stx))))
    (define outputs
      (for/list ([mode '(legacy compare metadata)])
        (parameterize ([current-primitive-single-result-mode mode])
          (compiler:unparse-all (compiler:unparse-LFE (compiler:simplify-LFE input))))))
    (check-equal? (cadr outputs) (car outputs) (~s (syntax->datum stx)))
    (check-equal? (caddr outputs) (car outputs) (~s (syntax->datum stx)))))

;; typed-result-ir : syntax? symbol? -> datum?
;;   Observe one simplifier pass with the selected result policy and stable counters.
(define (typed-result-ir source mode)
  (parameterize ([current-primitive-single-result-mode mode])
    (compiler:reset-counter!)
    (define expr (compiler:parse (compiler:unexpand (topexpand source))))
    (compiler:unparse-all (compiler:unparse-LFE (compiler:simplify-LFE expr)))))

(test-case "path result proofs forward the call and retain multiple-value and binding checks"
  (check-equal? (length path-single-refinements) 14)
  (for ([name (in-list path-single-refinements)])
    (define arity (cdr (assq name path-arities)))
    (define args  (take '(p q) (if (list? arity) (car arity) arity)))
    (define label (~a name))
    (define source (datum->syntax #f `(lambda ,args (let ([result (,name ,@args)]) result))))
    (define previous (typed-result-ir source 'legacy))
    (check-not-false (memq 'let-values (flatten previous)) label)
    (check-equal? (typed-result-ir source 'compare) previous label)
    (check-equal? (typed-result-ir source 'metadata) `(#%expression (λ ,args (,name ,@args))) label)
    (check-false (compiler:single-valued-primitive?/legacy name) label)
    (parameterize ([current-primitive-single-result-mode 'metadata])
      (check-true (primitive-single-result-ref (list 'core name)
                    (lambda () (error 'legacy "unexpected reflection"))) label)))
  (define multi #'(lambda (p) (let ([part (split-path p)]) part)))
  (define previous (typed-result-ir multi 'legacy))
  (check-not-false (memq 'let-values (flatten previous)))
  (for ([mode '(legacy compare metadata)])
    (check-equal? (typed-result-ir multi mode) previous)
    (parameterize ([current-primitive-single-result-mode mode])
      (check-false (compiler:single-valued-primitive? #'renamed-split-path))
      (check-false (compiler:single-valued-primitive? path-id))
      (check-equal? (compiler:single-valued-primitive? #'renamed-path->string) (eq? mode 'metadata))
      (parameterize ([current-provider-owned-primitive-aliases (seteq 'path->string)])
        (check-false (compiler:single-valued-primitive? #'renamed-path->string))))))

(test-case "treelist proofs forward every one-result call and keep the split-at value check"
  (check-equal? (length treelist-single-refinements) 34)
  (for ([name (in-list treelist-single-refinements)])
    (define arity (cdr (assq name treelist-arities)))
    (define argc
      (cond [(arity-at-least? arity) (arity-at-least-value arity)]
            [(list? arity) (car arity)]
            [else arity]))
    (define args (take '(tl i x) argc))
    (define label (~a name))
    (define source (datum->syntax #f `(lambda ,args (let ([result (,name ,@args)]) result))))
    (define previous (typed-result-ir source 'legacy))
    (check-not-false (memq 'let-values (flatten previous)) label)
    (check-equal? (typed-result-ir source 'compare) previous label)
    (check-equal? (typed-result-ir source 'metadata) `(#%expression (λ ,args (,name ,@args))) label)
    (parameterize ([current-primitive-single-result-mode 'metadata])
      (check-true (primitive-single-result-ref (list 'core name)
                    (lambda () (error 'legacy "unexpected reflection"))) label)))
  (define multi (datum->syntax #f '(lambda (tl i) (let ([part (treelist-split-at tl i)]) part))))
  (define previous (typed-result-ir multi 'legacy))
  (check-not-false (memq 'let-values (flatten previous)))
  (for ([mode '(legacy compare metadata)])
    (check-equal? (typed-result-ir multi mode) previous)
    (parameterize ([current-primitive-single-result-mode mode])
      (check-false (compiler:single-valued-primitive? #'renamed-treelist-split-at))
      (check-equal? (compiler:single-valued-primitive? #'renamed-treelist-ref) (eq? mode 'metadata))
      (parameterize ([current-provider-owned-primitive-aliases (seteq 'treelist-ref)])
        (check-false (compiler:single-valued-primitive? #'renamed-treelist-ref))))))

(test-case "vector operation proofs preserve single-value checks for split and slice results"
  (check-equal? (length vector-operation-single-refinements) 19)
  (for ([name (in-list vector-operation-single-refinements)])
    (define arity (cdr (assq name vector-operation-arities)))
    (define argc
      (cond [(arity-at-least? arity) (arity-at-least-value arity)]
            [(list? arity) (car arity)]
            [else arity]))
    (define args (take '(v i x) argc))
    (define label (~a name))
    (define source (datum->syntax #f `(lambda ,args (let ([result (,name ,@args)]) result))))
    (define previous (typed-result-ir source 'legacy))
    (check-not-false (memq 'let-values (flatten previous)) label)
    (check-equal? (typed-result-ir source 'compare) previous label)
    (check-equal? (typed-result-ir source 'metadata) `(#%expression (λ ,args (,name ,@args))) label))
  (for ([name (in-list vector-operation-multiple-results)])
    (define source (datum->syntax #f `(lambda (v i) (let ([result (,name v i)]) result))))
    (define previous (typed-result-ir source 'legacy))
    (check-not-false (memq 'let-values (flatten previous)) (~a name))
    (for ([mode '(compare metadata)])
      (check-equal? (typed-result-ir source mode) previous (~a name))))
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-single-result-mode mode])
      (check-false (compiler:single-valued-primitive? #'renamed-vector->values))
      (check-false (compiler:single-valued-primitive? vector-element-id))
      (check-equal? (compiler:single-valued-primitive? #'renamed-vector*-ref) (eq? mode 'metadata))
      (parameterize ([current-provider-owned-primitive-aliases (seteq 'vector*-ref)])
        (check-false (compiler:single-valued-primitive? #'renamed-vector*-ref))))))

(test-case "hash traversal proofs only remove a single-value check for one-result calls"
  (check-equal? (length hash-traversal-single-refinements) 19)
  (for ([name (in-list hash-traversal-single-refinements)])
    (define arity (cdr (assq name hash-traversal-arities)))
    (define args (take '(table key proc fallback) (if (list? arity) (car arity) arity)))
    (define label (~a name))
    (define source (datum->syntax #f `(lambda ,args (let ([result (,name ,@args)]) result))))
    (define previous (typed-result-ir source 'legacy))
    (check-not-false (memq 'let-values (flatten previous)) label)
    (check-equal? (typed-result-ir source 'compare) previous label)
    (check-equal? (typed-result-ir source 'metadata) `(#%expression (λ ,args (,name ,@args))) label))
  (define multi #'(lambda (h p) (let ([v (hash-iterate-key+value h p)]) v)))
  (define previous (typed-result-ir multi 'legacy))
  (check-not-false (memq 'let-values (flatten previous)))
  (for ([mode '(legacy compare metadata)])
    (check-equal? (typed-result-ir multi mode) previous)
    (parameterize ([current-primitive-single-result-mode mode])
      (check-false (compiler:single-valued-primitive? #'renamed-hash-iterate-key+value))
      (check-equal? (compiler:single-valued-primitive? #'renamed-hash->list) (eq? mode 'metadata))
      (parameterize ([current-provider-owned-primitive-aliases (seteq 'hash->list)])
        (check-false (compiler:single-valued-primitive? #'renamed-hash->list))))))

(test-case "exception normal-result refinements retain checked calls"
  (check-equal? (length exception-single-refinements) 61)
  (for ([name (in-list exception-single-refinements)])
    (check-false (compiler:single-valued-primitive?/legacy name) (~a name))
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-single-result-mode mode])
        (check-equal? (compiler:single-valued-primitive? name) (eq? mode 'metadata) (~a name)))))
  (for ([name '(make-exn exn-message make-exn:fail:read:eof exn:fail:read-srclocs
                make-exn:fail:user exn:fail:filesystem:missing-module-path make-exn:fail:syntax:missing-module)])
    (define args (take '(value marks detail path) (cdr (assq name exception-arities))))
    (define source (datum->syntax #f `(lambda ,args (let ([result (,name ,@args)]) result))))
    (define previous (typed-result-ir source 'legacy))
    (check-not-false (memq 'let-values (flatten previous)) (~a name))
    (check-equal? (typed-result-ir source 'compare) previous (~a name))
    (check-equal? (typed-result-ir source 'metadata) `(#%expression (λ ,args (,name ,@args))) (~a name)))
  (parameterize ([current-primitive-single-result-mode 'metadata])
    (check-true (compiler:single-valued-primitive? #'renamed-make-read-eof))
    (check-true (compiler:single-valued-primitive? #'renamed-make-syntax-missing))
    (parameterize ([current-provider-owned-primitive-aliases
                    (seteq 'make-exn:fail:read:eof 'make-exn:fail:syntax:missing-module)])
      (check-false (compiler:single-valued-primitive? #'renamed-make-read-eof))
      (check-false (compiler:single-valued-primitive? #'renamed-make-syntax-missing)))))

(test-case "source-location and syntax result proofs retain the runtime calls"
  (check-equal? (length source-location-single-refinements) 22)
  (for ([name (in-list source-location-single-refinements)])
    (check-false (compiler:single-valued-primitive?/legacy name) (~a name))
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-single-result-mode mode])
        (check-equal? (compiler:single-valued-primitive? name) (eq? mode 'metadata) (~a name)))))
  (for ([name '(srcloc->string syntax-e datum->syntax)] [args '((loc) (stx) (context datum loc props ignored))])
    (define source (datum->syntax #f `(lambda ,args (let ([result (,name ,@args)]) result))))
    (define previous (typed-result-ir source 'legacy))
    (check-not-false (memq 'let-values (flatten previous)) (~a name))
    (check-equal? (typed-result-ir source 'compare) previous (~a name))
    (check-equal? (typed-result-ir source 'metadata) `(#%expression (λ ,args (,name ,@args))) (~a name)))
  (parameterize ([current-primitive-single-result-mode 'metadata])
    (check-true (compiler:single-valued-primitive? #'renamed-datum-to-syntax))
    (parameterize ([current-provider-owned-primitive-aliases (seteq 'datum->syntax)])
      (check-false (compiler:single-valued-primitive? #'renamed-datum-to-syntax)))))

(test-case "structure simplification retains calls and their value counts"
  (for ([name (in-list structure-single-refinements)])
    (check-false (compiler:single-valued-primitive?/legacy name) (~a name))
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-single-result-mode mode])
        (check-equal? (compiler:single-valued-primitive? name) (eq? mode 'metadata) (~a name)))))
  (for* ([name (in-list (map car structure-multiple-results))] [mode '(legacy compare metadata)])
    (parameterize ([current-primitive-single-result-mode mode])
      (check-false (compiler:single-valued-primitive? name) (~a name))))
  (for ([name '(prefab-key? prefab-struct-key procedure-struct-type?)])
    (define source (datum->syntax #f `(lambda (x) (let ([result (,name x)]) result))))
    (define previous (typed-result-ir source 'legacy))
    (check-not-false (memq 'let-values (flatten previous)) (~a name))
    (check-equal? (typed-result-ir source 'compare) previous (~a name))
    (check-equal? (typed-result-ir source 'metadata) `(#%expression (λ (x) (,name x))) (~a name))))

(test-case "procedure result proofs retain calls and apply keeps its result check"
  (for ([name (in-list procedure-single-refinements)])
    (check-false (compiler:single-valued-primitive?/legacy name) (~a name))
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-single-result-mode mode])
        (check-equal? (compiler:single-valued-primitive? name) (eq? mode 'metadata) (~a name)))))
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-single-result-mode mode])
      (check-false (compiler:single-valued-primitive? 'apply))))
  (define source #'(lambda (proc) (let ([value (procedure-arity-mask proc)]) value)))
  (define previous (typed-result-ir source 'legacy))
  (check-not-false (memq 'let-values (flatten previous)))
  (check-equal? (typed-result-ir source 'compare) previous)
  (check-equal? (typed-result-ir source 'metadata) '(#%expression (λ (proc) (procedure-arity-mask proc))))
  (for ([mode '(legacy compare metadata)])
    (check-not-false
     (memq 'let-values (flatten (typed-result-ir
                                 #'(lambda (proc args) (let ([value (apply proc args)]) value)) mode))))))

(test-case "reviewed date and clock refinements preserve the call and remove the result check"
  (for ([name (in-list date-time-single-refinements)])
    (check-false (compiler:single-valued-primitive?/legacy name) (~a name))
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-single-result-mode mode])
        (check-equal? (compiler:single-valued-primitive? name) (eq? mode 'metadata) (~a name)))))
  (define source #'(lambda (record) (let ([result (date*-nanosecond record)]) result)))
  (define previous (typed-result-ir source 'legacy))
  (check-not-false (memq 'let-values (flatten previous)))
  (check-equal? (typed-result-ir source 'compare) previous)
  (check-equal? (typed-result-ir source 'metadata) '(#%expression (λ (record) (date*-nanosecond record)))))

(test-case "boolean policy proofs keep the read or write and remove only its result check"
  (for ([name (in-list boolean-parameter-single-refinements)])
    (check-false (compiler:single-valued-primitive?/legacy name) (~a name))
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-single-result-mode mode])
        (check-equal? (compiler:single-valued-primitive? name) (eq? mode 'metadata) (~a name)))))
  (define source (datum->syntax #f '(lambda (x) (let ([result (read-case-sensitive x)]) result))))
  (define previous (typed-result-ir source 'legacy))
  (check-not-false (memq 'let-values (flatten previous)))
  (check-equal? (typed-result-ir source 'compare) previous)
  (check-equal? (typed-result-ir source 'metadata) '(#%expression (λ (x) (read-case-sensitive x)))))

(test-case "parameterization proofs refine only fixed-count calls"
  (for ([name (in-list dynamic-parameter-single-refinements)])
    (check-false (compiler:single-valued-primitive?/legacy name) (~a name))
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-single-result-mode mode])
        (check-equal? (compiler:single-valued-primitive? name) (eq? mode 'metadata) (~a name)))))
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-single-result-mode mode])
      (check-false (compiler:single-valued-primitive? 'call-with-parameterization))))
  (define source (datum->syntax #f '(lambda () (let ([result (current-parameterization)]) result))))
  (define previous (typed-result-ir source 'legacy))
  (check-not-false (memq 'let-values (flatten previous)))
  (check-equal? (typed-result-ir source 'compare) previous)
  (check-equal? (typed-result-ir source 'metadata) '(#%expression (λ () (current-parameterization)))))

(test-case "typed single-result proofs match the old trivial-let rewrites"
  (check-equal? (length exact-typed-results) 8)
  (for ([name (in-list exact-typed-results)])
    (define args (if (eq? name 'string-ref) '(s i) '(s)))
    (define datum `(lambda ,args (let ([x (,name ,@args)]) x)))
    (define source (datum->syntax #'renamed-not datum))
    (define alias (datum->syntax #'renamed-not (typed-comparison-alias name)))
    (check-equal? (primitive-single-result-binding-key alias compiler:simplify-primitive-identifier) (list 'core name))
    (for ([debug? '(#f #t)])
      (parameterize ([current-debug-allocations? debug?] [current-debug-procedures? debug?])
        (define previous (typed-result-ir source 'legacy))
        (check-equal? previous `(#%expression (λ ,args (,name ,@args))))
        (for ([mode '(compare metadata)])
          (check-equal? (typed-result-ir source mode) previous))))
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-single-result-mode mode])
        (check-true (compiler:single-valued-primitive? alias))
        (parameterize ([current-provider-owned-primitive-aliases (seteq name)])
          (check-false (compiler:single-valued-primitive? alias))))))
  (printf "typed single result: ~a exact IR comparisons at both debug settings\n" (length exact-typed-results)))

(test-case "arithmetic and pair/list single-result proofs apply to verified renamed bindings"
  (for ([name (in-list (append arithmetic-primitives pair-list-primitives))])
    (define alias (datum->syntax #'renamed-not (typed-comparison-alias name)))
    (check-equal? (primitive-single-result-binding-key alias compiler:simplify-primitive-identifier) (list 'core name))
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-single-result-mode mode])
        (check-true (compiler:single-valued-primitive? alias))
        (parameterize ([current-provider-owned-primitive-aliases (seteq name)])
          (check-false (compiler:single-valued-primitive? alias)))))))

(test-case "string->symbol has one normal result and retains its entire call"
  (define key '(core string->symbol))
  (define repro #'(lambda (s) (let ([x (string->symbol s)]) x)))
  (check-false (compiler:single-valued-primitive?/legacy 'string->symbol))
  (check-equal? (primitive-single-result-binding-key #'typed:string->symbol compiler:simplify-primitive-identifier) key)
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-single-result-mode mode])
      (check-equal? (compiler:single-valued-primitive? 'string->symbol) (eq? mode 'metadata))
      (check-equal? (compiler:single-valued-primitive? #'typed:string->symbol) (eq? mode 'metadata))
      (check-false (compiler:single-valued-primitive? symbol-id))))
  (parameterize ([current-primitive-single-result-mode 'metadata])
    (check-true (primitive-single-result-ref key (lambda () (error 'legacy "unexpected reflection")))))
  (for ([debug? '(#f #t)])
    (parameterize ([current-debug-allocations? debug?] [current-debug-procedures? debug?])
      (define before (typed-result-ir repro 'legacy))
      (define after (typed-result-ir repro 'metadata))
      (check-equal? before '(#%expression (λ (s) (let-values ([(x) (string->symbol s)]) x))))
      (check-equal? (typed-result-ir repro 'compare) before)
      (check-equal? after '(#%expression (λ (s) (string->symbol s))))
      (unless debug?
        (printf "string->symbol legacy IR: ~s\nstring->symbol metadata IR: ~s\n" before after)))))

(test-case "the string->symbol proof preserves operand value counts and excludes other bindings"
  (for ([source (list #'(let ([x (string->symbol (values))]) x)
                      #'(let ([x (string->symbol (values "a" "b"))]) x)
                      #'(lambda (f) (let ([x (string->symbol (f))]) x))
                      #'(lambda (string->symbol s) (let ([x (string->symbol s)]) x)))])
    (define before (typed-result-ir source 'legacy))
    (check-not-false (memq 'let-values (flatten before)))
    (check-equal? (typed-result-ir source 'compare) before)
    (check-equal? (typed-result-ir source 'metadata) before))
  (parameterize ([current-primitive-single-result-mode 'metadata])
    (parameterize ([current-provider-owned-primitive-aliases (seteq 'string->symbol)])
      (check-false (compiler:single-valued-primitive? 'string->symbol))
      (check-false (compiler:single-valued-primitive? #'typed:string->symbol)))
    (dynamic-wind
      void
      (lambda ()
        (parameterize ([current-ffi-foreigns (list (foreign 'string->symbol "probe" "foreignSymbol" '(value) '(value value)))])
          (compiler:reset-ffi-primitives)
          (check-false (compiler:single-valued-primitive? 'string->symbol))
          (check-false (compiler:single-valued-primitive? #'typed:string->symbol))))
      compiler:reset-ffi-primitives)
    (check-true (compiler:single-valued-primitive? 'string->symbol))))

(test-case "reverse and string-find forward their calls out of trivial lets"
  (for ([name (in-list reviewed-positional-refinements)]
        [id (in-list (list #'renamed-reverse #'renamed-string-find))]
        [source (in-list (list #'(lambda (xs) (let ([x (reverse xs)]) x))
                               #'(lambda (s needle) (let ([x (string-find s needle)]) x))))]
        [legacy-ir (in-list '((#%expression (λ (xs) (let-values ([(x) (reverse xs)]) x)))
                              (#%expression (λ (s needle) (let-values ([(x) (string-find s needle)]) x)))))]
        [metadata-ir (in-list '((#%expression (λ (xs) (reverse xs)))
                                (#%expression (λ (s needle) (string-find s needle)))))])
    (define key (list 'core name))
    (check-false (compiler:single-valued-primitive?/legacy name))
    (check-equal? (primitive-single-result-binding-key id compiler:simplify-primitive-identifier) key)
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-single-result-mode mode])
        (check-equal? (compiler:single-valued-primitive? name) (eq? mode 'metadata))
        (check-equal? (compiler:single-valued-primitive? id) (eq? mode 'metadata))
        (check-equal? (typed-result-ir source mode) (if (eq? mode 'metadata) metadata-ir legacy-ir))))
    (parameterize ([current-primitive-single-result-mode 'compare])
      (check-exn #rx"result disagreement"
                 (lambda () (primitive-single-result-ref key (lambda () #t) #:results (hash key #f)))))
    (printf "~a legacy IR: ~s\n~a metadata IR: ~s\n" name legacy-ir name metadata-ir)))

(test-case "the new proofs preserve binding ownership"
  (parameterize ([current-primitive-single-result-mode 'metadata])
    (for ([name (in-list reviewed-positional-refinements)]
          [id (in-list (list #'renamed-reverse #'renamed-string-find))]
          [foreign-id (in-list (list reverse-id string-find-id))]
          [arguments (in-list '((value) (value value)))])
      (check-false (compiler:single-valued-primitive? foreign-id))
      (parameterize ([current-provider-owned-primitive-aliases (seteq name)])
        (check-false (compiler:single-valued-primitive? name))
        (check-false (compiler:single-valued-primitive? id)))
      (dynamic-wind
        void
        (lambda ()
          (parameterize ([current-ffi-foreigns (list (foreign name "probe" "foreignCall" arguments '(value value)))])
            (compiler:reset-ffi-primitives)
            (check-false (compiler:single-valued-primitive? name))
            (check-false (compiler:single-valued-primitive? id))))
        compiler:reset-ffi-primitives)
      (check-true (compiler:single-valued-primitive? id)))))
