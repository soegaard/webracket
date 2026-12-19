#lang racket

;; A review aid, not an optimizer or a proof of effect absence. Full transitive
;; helper inventories include invalid-input/error paths and indirect-call gaps.
(require json rackunit racket/runtime-path
         "support/primitive-padded-call-catalog.rkt"
         (only-in "support/primitive-positional-predicate-cases.rkt" positional-predicate-names)
         (only-in "support/primitive-fold-cases.rkt"
                  literal-type-fold-names numeric-fold-names unary-fold-names unary-fold-evaluator-name)
         (only-in "support/primitive-remaining-fold-cases.rkt"
                  remaining-fold-resource-predicates remaining-fold-stencil-policies)
         (only-in "support/primitive-arithmetic-cases.rkt" arithmetic-primitives)
         (only-in "support/primitive-pair-list-cases.rkt" pair-list-primitives)
         (only-in "support/primitive-list-call-cases.rkt" list-call-primitives)
         (only-in "support/primitive-comparison-call-cases.rkt"
                  comparison-primitives ordered-comparison-primitives)
         (only-in "support/primitive-collection-cases.rkt" collection-primitives)
         (only-in "support/primitive-mutability-predicate-cases.rkt" mutability-predicate-primitives hash-kind-predicates)
         (only-in "support/primitive-hash-cases.rkt" hash-operation-arities hash-operation-primitives)
         (only-in "support/primitive-unicode-cases.rkt" unicode-primitive-arities unicode-primitives)
         (only-in "support/primitive-numeric-predicate-cases.rkt"
                  numeric-predicate-arities numeric-predicate-primitives)
         (only-in "support/primitive-numeric-operation-cases.rkt"
                  numeric-operation-arities numeric-operation-primitives numeric-operation-multiple-results)
         (only-in "support/primitive-elementary-math-cases.rkt"
                  elementary-math-arities elementary-math-primitives elementary-math-boolean-primitives)
         (only-in "support/primitive-fixnum-cases.rkt"
                  fixnum-arities fixnum-primitives fixnum-boolean-primitives)
         (only-in "support/primitive-flonum-cases.rkt"
                  flonum-arities flonum-primitives flonum-boolean-primitives)
         (only-in "support/primitive-text-cases.rkt" text-arities text-primitives text-boolean-primitives)
         (only-in "support/primitive-port-cases.rkt" port-arities port-primitives port-boolean-primitives)
         (only-in "support/primitive-bulk-port-cases.rkt"
                  bulk-port-arities bulk-port-primitives bulk-port-boolean-primitives)
         (only-in "support/primitive-path-cases.rkt" path-arities path-primitives path-boolean-primitives)
         (only-in "support/primitive-treelist-cases.rkt"
                  treelist-arities treelist-primitives treelist-boolean-primitives)
         (only-in "support/primitive-vector-operation-cases.rkt"
                  vector-operation-arities vector-operation-primitives vector-operation-multiple-results
                  vector-operation-single-refinements)
         (only-in "support/primitive-hash-traversal-cases.rkt"
                  hash-traversal-arities hash-traversal-primitives hash-traversal-boolean-primitives
                  hash-traversal-single-refinements)
         (only-in "support/primitive-exception-cases.rkt"
                  exception-arities exception-primitives exception-boolean-primitives exception-single-refinements)
         (only-in "support/primitive-source-location-cases.rkt"
                  source-location-arities source-location-primitives
                  source-location-boolean-primitives source-location-single-refinements)
         (only-in "support/primitive-structure-cases.rkt"
                  structure-arities structure-primitives structure-boolean-primitives structure-single-refinements
                  structure-multiple-results)
         (only-in "support/primitive-procedure-cases.rkt"
                  procedure-arities procedure-primitives procedure-boolean-primitives procedure-single-refinements)
         (only-in "support/primitive-date-time-cases.rkt"
                  date-time-arities date-time-primitives date-time-boolean-primitives date-time-single-refinements)
         (only-in "support/primitive-boolean-parameter-cases.rkt"
                  boolean-parameter-primitives boolean-parameter-single-refinements boolean-parameter-reader-provider-names)
         (only-in "support/primitive-dynamic-parameter-cases.rkt"
                  dynamic-parameter-primitives dynamic-parameter-names dynamic-parameter-single-refinements)
         (only-in "support/primitive-runtime-resource-cases.rkt"
                  runtime-resource-groups runtime-resource-names runtime-resource-single-refinements)
         (only-in "support/primitive-synchronization-cases.rkt"
                  synchronization-groups synchronization-names synchronization-variable-results
                  synchronization-single-refinements)
         (only-in "../pkgs/webracket/primitives.rkt"
                  [make-treelist host-make-treelist] [treelist->list host-treelist->list]
                  [hash-keys-subset? host-hash-keys-subset?])
         (only-in "support/primitive-pair-selector-cases.rkt" pair-selector-primitives)
         "support/unary-predicate-cases.rkt"
         "support/primitive-arity-catalog.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-semantics.rkt"
         (only-in "../pkgs/webracket-lib/compiler/private/primitive-arity.rkt" current-primitive-arity-mode)
         (only-in "../pkgs/webracket-lib/compiler/private/primitive-inventory.rkt"
                  core-primitive-registration-names core-primitive-procedure-object?)
         "support/primitive-reflection-reference.rkt"
         (only-in "../pkgs/webracket-lib/compiler/private/immediates.rkt" immediate-rep)
         "../pkgs/webracket-lib/compiler/runtime-wasm/core-helper.rkt"
         "../pkgs/webracket-lib/compiler/runtime-wasm/runtime-helper-index.rkt"
         (only-in "../pkgs/webracket-lib/compiler/runtime-wasm/shared-types.rkt" generate-shared-types)
         (only-in "../pkgs/webracket-lib/compiler/runtime-wasm/runtime-primitives.rkt"
                  runtime-described-primitives runtime-primitive-initializer-bindings
                  runtime-primitive-initializer-forms)
         (only-in "../pkgs/webracket-lib/compiler/runtime-wasm/core/ffi.rkt"
                  unsafe-ffi-runtime-only-helper-forms)
         (only-in "../pkgs/webracket-lib/compiler/runtime-wasm/core/linklets.rkt"
                  linklet-runtime-only-helper-forms linklet-primitive-table-runtime-only-helper-forms)
         (only-in "../pkgs/webracket-lib/compiler/runtime-wasm/core/procedures.rkt"
                  primitive-arity->shape procedure-primitive-invoker-forms)
         (only-in "../pkgs/webracket-lib/compiler/webify/read-provider.rkt" webify-read-public-alias-symbols)
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-debug-allocations? current-debug-procedures? current-ffi-foreigns)
         (only-in "../pkgs/webracket-lib/compiler/private/structs.rkt" foreign)
         (prefix-in old: (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                                 primitives primitive-arity/legacy primitive-inline-spec-ref
                                 primitive-inline-spec-covers-arity? primitive-inline-spec-accepted-counts
                                 primitive-inline-spec-kind
                                 primitive-inline-spec-min primitive-inline-spec-max
                                 single-valued-primitive?/legacy boolean-valued-primitive? foldable?/legacy
                                 discardable-primitive-call?/legacy simplify-primitive-identifier)))

(enable-primitive-reflection-reference!)

(module foreign-provider racket/base
  (provide not-id)
  (define (not value) 'foreign)
  (define not-id #'not))
(require (submod "." foreign-provider)
         (only-in racket/base [not renamed-not] [values renamed-values]))

(define-runtime-path repo "..")
(define work (make-temporary-file "primitive-semantics-evidence-~a" 'directory (build-path repo "local")))
(define roots
  (append
   '((not . $not) (fixnum? . $fixnum?) (vector-ref . $vector-ref)
                (make-vector . $make-vector) (box . $box) (values . $values)
                (call-with-values . $call-with-values) (current-output-port . $current-output-port)
                (box-immutable . $box-immutable) (vector . $vector)
                (vector-immutable . $vector-immutable) (vector->immutable-vector . $vector->immutable-vector)
                (string . $string) (make-string . $make-string) (string-copy . $string-copy)
                (string->immutable-string . $string->immutable-string) (string-append-immutable . $string-append-immutable)
                (symbol->immutable-string . $symbol->immutable-string) (keyword->immutable-string . $keyword->immutable-string)
                (bytes . $bytes) (make-bytes . $make-bytes) (bytes->immutable-bytes . $bytes->immutable-bytes)
                (char-upcase . $char-upcase) (char-downcase . $char-downcase)
                (char-foldcase . $char-foldcase) (char-titlecase . $char-titlecase)
                (integer->char . $integer->char) (char->integer . $char->integer)
                (string-ref . $string-ref) (string-append . $string-append) (string->symbol . $string->symbol))
   (for/list ([name (in-list (append unary-predicate-names arithmetic-primitives
                                    pair-list-primitives list-call-primitives comparison-primitives
                                    collection-primitives pair-selector-primitives mutability-predicate-primitives
                                    hash-operation-primitives unicode-primitives numeric-predicate-primitives
                                    numeric-operation-primitives elementary-math-primitives fixnum-primitives
                                    flonum-primitives text-primitives port-primitives bulk-port-primitives
                                    path-primitives treelist-primitives vector-operation-primitives
                                    hash-traversal-primitives exception-primitives source-location-primitives
                                    structure-primitives procedure-primitives date-time-primitives
                                    boolean-parameter-primitives dynamic-parameter-primitives
                                    runtime-resource-names synchronization-names))])
     (cons name (string->symbol (format "$~a" name))))))
(define forms (make-hasheq))

(define generated-functions
  (parameterize ([current-debug-allocations? #f] [current-debug-procedures? #f])
    (for/hasheq ([form (in-list (append (linklet-runtime-only-helper-forms '())
                                      (linklet-primitive-table-runtime-only-helper-forms '() '())
                                      (unsafe-ffi-runtime-only-helper-forms '())))]
                 #:when (eq? (car form) 'func))
      (values (cadr form) form))))

;; helper-form : symbol? -> datum?
;;   Render the actual runtime implementation with optional debug probes disabled.
(define (helper-form name)
  (hash-ref! forms name
    (lambda ()
      (hash-ref generated-functions name
        (lambda ()
          (parameterize ([current-debug-allocations? #f] [current-debug-procedures? #f])
            (core-runtime-helper->form (core-runtime-helper-ref runtime-helper-index name))))))))

;; instructions : datum? (listof symbol?) -> list?
;;   Collect matching folded Wasm instructions, including nested operands.
(define (instructions form operators)
  (cond [(pair? form)
         (append (if (memq (car form) operators) (list form) '())
                 (instructions (car form) operators) (instructions (cdr form) operators))]
        [else '()]))

;; helper-inventory : symbol? -> hash?
;;   Follow direct calls once, explicitly retaining unresolved and indirect edges.
(define (helper-inventory root)
  (define seen (make-hasheq))
  (define unresolved (mutable-seteq))
  (let walk ([pending (list root)])
    (unless (null? pending)
      (define name (car pending))
      (cond
        [(hash-has-key? seen name) (walk (cdr pending))]
        [(not (or (hash-has-key? runtime-helper-index name)
                  (hash-has-key? generated-functions name)))
         (set-add! unresolved name)
         (walk (cdr pending))]
        [else
         (define form (helper-form name))
         (hash-set! seen name form)
         (walk (append (map cadr (instructions form '(call return_call))) (cdr pending)))])))
  (hasheq 'root (~a root)
          'helpers (map ~a (sort (hash-keys seen) symbol<?))
          'unresolved (map ~a (sort (set->list unresolved) symbol<?))
          'indirectCallHelpers
          (for/list ([name (in-list (sort (hash-keys seen) symbol<?))]
                     #:when (pair? (instructions (hash-ref seen name) '(call_ref return_call_ref call_indirect return_call_indirect))))
            (~a name))
          'rootDirectCalls (map ~a (remove-duplicates (map cadr (instructions (helper-form root) '(call return_call)))))
          'rootAllocations (map ~s (instructions (helper-form root) '(struct.new array.new array.new_default array.new_fixed)))))

(define inventories (for/hasheq ([entry (in-list roots)]) (values (car entry) (helper-inventory (cdr entry)))))

;; allocation-contradictions : (listof primitive-semantics?) -> list?
;;   Reject 'none' when a reviewed successful path contains an actual allocation.
;; These witnesses are source-reviewed paths, not whole error-handler closures.
(define (allocation-contradictions entries)
  (define witnesses
    '((box . $box) (box-immutable . $box-immutable) (vector . $vector) (values . $values)
      (make-vector . $make-vector/checked)
      (vector-immutable . $vector-immutable) (vector->immutable-vector . $vector->immutable-vector)
      (string . $string) (make-string . $make-string/checked) (string-copy . $string-copy)
      (string->immutable-string . $string->immutable-string) (string-append-immutable . $string-append-immutable)
      (string-append . $string-append/who) (string->symbol . $string->symbol/checked)
      (symbol->immutable-string . $symbol->immutable-string) (keyword->immutable-string . $keyword->immutable-string/checked)
      (bytes . $bytes) (make-bytes . $make-bytes) (bytes->immutable-bytes . $bytes->immutable-bytes)))
  (for*/list ([entry (in-list entries)]
              [witness (in-value (assq (primitive-semantics-name entry) witnesses))]
              #:when witness
              [signature (in-list (primitive-semantics-signatures entry))]
              #:when (and (eq? (primitive-behavior-allocation (primitive-signature-behavior signature)) 'none)
                          (pair? (instructions (helper-form (cdr witness))
                                               '(struct.new array.new array.new_default array.new_fixed)))))
    (primitive-semantics-name entry)))

;; verified-test-key : identifier? -> (or/c pair? #f)
;;   Test binding identity before looking up metadata; never infer it from spelling.
(define (verified-test-key id)
  (and (identifier-binding id)
       (for/first ([entry (in-list primitive-semantics-entries)]
                    #:do [(define canonical (old:simplify-primitive-identifier (primitive-semantics-name entry)))]
                    #:when (and canonical (free-identifier=? id canonical)))
         (primitive-semantics-binding entry))))

(test-case "real renamed, foreign, lexical, and unbound identifiers"
  (check-equal? (syntax-e #'renamed-not) 'renamed-not)
  (check-equal? (verified-test-key #'renamed-not) '(core not))
  (check-equal? (verified-test-key #'renamed-values) '(core values))
  (check-equal? (syntax-e not-id) 'not)
  (check-not-false (identifier-binding not-id))
  (check-false (verified-test-key not-id))
  (define lexical (let ([not #f]) (quote-syntax not #:local)))
  (check-equal? (identifier-binding lexical) 'lexical)
  (check-false (verified-test-key lexical))
  (check-false (verified-test-key (datum->syntax #f 'not)))
  (check-equal? (primitive-semantics-name
                (primitive-semantics-ref primitive-semantics-table (verified-test-key #'renamed-not))) 'not))

(test-case "positive runtime allocation evidence rejects false no-allocation claims"
  (check-equal? (allocation-contradictions primitive-semantics-entries) '())
  (for ([name '(box box-immutable vector values make-vector vector-immutable vector->immutable-vector
                string make-string string-copy string->immutable-string string-append-immutable
                string-append string->symbol
                symbol->immutable-string keyword->immutable-string bytes make-bytes bytes->immutable-bytes)])
    (define original (primitive-semantics-ref primitive-semantics-table `(core ,name)))
    ;; Reparse a minimal false declaration: schema validation must succeed.
    (define mutant
      (parse-primitive-semantics name
        `([binding (core ,name)] [signatures [([x any]) -> (values any)]] [allocation none])))
    (check-not-false (member name (allocation-contradictions (list mutant))))
    (check-not-false original)))

(define classifications
  (hasheq 'not '(agreement)
          'fixnum? '(target-specific-evaluator conservative-discard-whitelist)
          'vector-ref '(separate-heap-read-fact conservative-reflected-result-count algebraic-rewrites-not-migrated)
          'make-vector '(separate-size-requirement conservative-resource-facts)
          'box '(freshness-and-mutability-refinement conservative-resource-facts)
          'box-immutable '(immutable-result conservative-resource-facts)
          'vector '(variadic-mutable-result conservative-resource-facts)
          'vector-immutable '(variadic-immutable-result conservative-resource-facts)
          'vector->immutable-vector '(immutable-result may-return-input heap-read)
          'string '(variadic-mutable-result char-validation)
          'make-string '(mutable-result target-length-requirement conservative-resource-facts)
          'string-copy '(mutable-result heap-read)
          'string->immutable-string '(immutable-result may-return-input heap-read legacy-pure-versus-copy-allocation)
          'string-append-immutable '(variadic-immutable-result heap-read conservative-resource-facts)
          'symbol->immutable-string '(immutable-result may-reuse-name heap-read)
          'keyword->immutable-string '(immutable-result may-reuse-name heap-read)
          'bytes '(variadic-mutable-result byte-validation)
          'make-bytes '(mutable-result target-length-requirement conservative-resource-facts)
          'bytes->immutable-bytes '(immutable-result may-return-input heap-read)
          'char-upcase '(character-result host-unicode-helper)
          'char-downcase '(character-result host-unicode-helper)
          'char-foldcase '(character-result host-unicode-helper)
          'char-titlecase '(character-result host-unicode-helper)
          'integer->char '(character-result unicode-scalar-check)
          'char->integer '(fixnum-result character-tag-check)
          'string-ref '(character-result heap-read index-and-bounds-checks)
          'string-append '(string-result heap-read conditional-allocation)
          'string->symbol '(symbol-result symbol-table-read-and-write conditional-allocation)
          'values '(legacy-pure-versus-temporary-allocation conditional-result-count algebraic-rewrites-not-migrated)
          'call-with-values '(unknown-callback-behavior)
          'current-output-port '(case-specific-effects conservative-resource-facts)))

;; signature-evidence : primitive-signature? -> hash?
;;   Serialize the declared call restrictions and runtime facts for inspection.
(define (signature-evidence signature)
  (define behavior (primitive-signature-behavior signature))
  (hasheq 'arity (~s (primitive-signature-arity signature))
          'arguments (~s (primitive-signature-arguments signature))
          'rest (~s (primitive-signature-rest signature))
          'requirements (~s (primitive-signature-requirements signature))
          'results (~s (primitive-signature-results signature))
          'effects (~s (primitive-behavior-effects behavior))
          'allocation (~s (primitive-behavior-allocation behavior))
          'raises (~s (primitive-behavior-raises behavior))
          'termination (~s (primitive-behavior-termination behavior))
          'fold (~s (primitive-behavior-fold behavior))))

;; comparison-row : primitive-semantics? -> hash?
;;   Record live old tables alongside descriptive facts without equating their meanings.
(define (comparison-row entry)
  (define name (primitive-semantics-name entry))
  (define reflected (primitive->description name))
  (define inline (old:primitive-inline-spec-ref name))
  (hasheq
   'name (~a name)
   'classification (map ~a (cond [(memq name unary-predicate-names) '(unrestricted-unary-predicate)]
                                 [(memq name arithmetic-primitives) '(arithmetic-result conservative-resource-facts)]
                                 [(memq name pair-list-primitives) '(single-normal-result pair-list-contracts)]
                                 [(memq name list-call-primitives) '(single-normal-result list-call-contracts)]
                                 [(memq name comparison-primitives) '(boolean-result comparison-contracts)]
                                 [(memq name collection-primitives) '(single-normal-result collection-contracts)]
                                 [(memq name mutability-predicate-primitives) '(boolean-result collection-contracts)]
                                 [(memq name hash-operation-primitives) '(hash-call-shape hash-contracts)]
                                 [(memq name unicode-primitives) '(unicode-call-shape unicode-contracts)]
                                 [(memq name numeric-predicate-primitives) '(boolean-result numeric-predicate-contracts)]
                                 [(memq name numeric-operation-primitives) '(numeric-call-shape numeric-result-count)]
                                 [(memq name elementary-math-primitives) '(numeric-call-shape normal-result)]
                                 [(memq name fixnum-primitives) '(fixnum-call-shape target-range)]
                                 [(memq name flonum-primitives) '(flonum-call-shape normal-result)]
                                 [(memq name text-primitives) '(text-call-shape normal-result)]
                                 [(memq name port-primitives) '(port-call-shape normal-result)]
                                 [(memq name bulk-port-primitives) '(bulk-port-call-shape normal-result)]
                                 [(memq name path-primitives) '(path-call-shape normal-result)]
                                 [(memq name treelist-primitives) '(treelist-call-shape normal-result)]
                                 [(memq name vector-operation-primitives) '(vector-call-shape normal-result)]
                                 [(memq name hash-traversal-primitives) '(hash-traversal-call-shape normal-result)]
                                 [(memq name exception-primitives) '(exception-call-shape normal-result)]
                                 [(memq name source-location-primitives) '(arity normal-result)]
                                 [(memq name structure-primitives) '(structure-call-shape normal-result)]
                                 [(memq name procedure-primitives) '(procedure-call-shape normal-result)]
                                 [(memq name date-time-primitives) '(date-time-call-shape normal-result)]
                                 [(memq name boolean-parameter-primitives) '(parameter-call-shape normal-result)]
                                 [(memq name dynamic-parameter-primitives) '(parameter-call-shape normal-result)]
                                 [(memq name runtime-resource-names) '(arity normal-result)]
                                 [(memq name synchronization-names) '(synchronization-call-shape normal-result)]
                                 [(memq name pair-selector-primitives) '(single-normal-result pair-selector-contracts)]
                                 [else (hash-ref classifications name)]))
   'oldEffectiveArity (~s (old:primitive-arity/legacy name))
   'declaredArity (~s (primitive-semantics-arity entry))
   'oldSingleValued (and (old:single-valued-primitive?/legacy name) #t)
   'hostResultArity (~s (primitive-description-result-arity reflected))
   'oldFoldable (and (old:foldable?/legacy name) #t)
   'oldDiscardableAtCounts0To3 (for/list ([n (in-range 4)]) (and (old:discardable-primitive-call?/legacy name n) #t))
   'inlineShape (if inline (list (~a (old:primitive-inline-spec-kind inline))
                                (old:primitive-inline-spec-min inline) (old:primitive-inline-spec-max inline)) #f)
   'declaredLowering (~a (primitive-semantics-lowering entry))
   'signatures (map signature-evidence (primitive-semantics-signatures entry))))

(define arity-only-names (list->seteq primitive-arity-only-names))
(define typed-entries
  (filter (lambda (entry) (not (set-member? arity-only-names (primitive-semantics-name entry))))
          primitive-semantics-entries))
(define comparison (map comparison-row typed-entries))
(test-case "comparison with existing arity, results, folding and lowering tables"
  (for ([entry (in-list typed-entries)] [row (in-list comparison)])
    (define name (primitive-semantics-name entry))
    (check-equal? (hash-ref row 'oldEffectiveArity) (hash-ref row 'declaredArity) (~a name))
    (check-eq? (primitive-semantics-lowering entry) name)
    ;; Reflection can be more conservative than a reviewed target implementation
    ;; (notably vector-ref on Racket CS). A legacy #f is not a contrary claim.
    (when (hash-ref row 'oldSingleValued)
      (for ([signature (in-list (primitive-semantics-signatures entry))])
        (define arity (primitive-signature-arity signature))
        ;; Result queries take an actual operand count, not an arity descriptor.
        (define counts
          (if (arity-at-least? arity)
              (map (lambda (offset) (+ (arity-at-least-value arity) offset)) '(0 1 6))
              (list arity)))
        (for ([argc (in-list counts)])
          (check-equal? (primitive-signature-result-arity signature argc) 1 (~a name)))))
    (check-equal? (hash-ref row 'oldFoldable)
                  (and (memq name '(not fixnum? boolean? char? null? pair? string? bytes? symbol? procedure? identity
                                               date? date*? vector? box? number? real? rational? integer? + - * /
                                               boolean=? string=? symbol=? = < <= > >= zero?
                                               complex? flonum? positive? negative? exact? inexact? treelist?
                                               string<? string<=? string>? string>=? eq? eqv? equal?
                                               thread-group? custodian? custodian-box? security-guard? will-executor?)) #t) (~a name))
    (define inline (old:primitive-inline-spec-ref name))
    (when inline (check-true (old:primitive-inline-spec-covers-arity? inline (primitive-semantics-arity entry))))))

(test-case "the arity-only catalog matches first-class and inline calling conventions"
  (for* ([group (in-list primitive-arity-only-groups)] [name (in-list (cddr group))])
    (define label (symbol->string name))
    (define entry (primitive-semantics-ref primitive-semantics-table (list 'core name)))
    (define arity (primitive-semantics-arity entry))
    (define type (cadr group))
    (define wasm-name (string->symbol (format "$~a" name)))
    (define function (helper-form wasm-name))
    (check-eq? (car function) 'func label)
    (check-equal? (assoc 'type (filter pair? (cddr function))) (list 'type type) label)
    (check-equal? arity (old:primitive-arity/legacy name) label)
    (define invoker (first (procedure-primitive-invoker-forms (list (primitive-arity->shape name arity)))))
    (check-not-false (member type (map cadr (instructions invoker '(call_ref return_call_ref)))) label)
    (define inline (old:primitive-inline-spec-ref name))
    (when inline
      (check-true (old:primitive-inline-spec-covers-arity? inline arity) label))))

(test-case "direct-only arities agree with the helper parameters and optional padding"
  (check-equal? (length primitive-direct-only-arity-names) 19)
  (check-equal? (runtime-described-primitives primitive-direct-only-arity-names) '())
  (for* ([group (in-list primitive-direct-only-arity-groups)] [name (in-list (cddr group))])
    (define label (symbol->string name))
    (define entry (primitive-semantics-ref primitive-semantics-table (list 'core name)))
    (define arity (primitive-semantics-arity entry))
    (define function (helper-form (string->symbol (format "$~a" name))))
    (define fields (filter pair? (cddr function)))
    (define parameter-count (count (lambda (item) (eq? (car item) 'param)) fields))
    (define inline (old:primitive-inline-spec-ref name))
    (check-eq? (car function) 'func label)
    (check-equal? (assoc 'type fields) (list 'type (cadr group)) label)
    (check-false (old:primitive-arity/legacy name) label)
    (if inline
        (let ([counts (old:primitive-inline-spec-accepted-counts inline)])
          (check-equal? counts (if (list? arity) arity (list arity)) label)
          (check-equal? (last counts) parameter-count label))
        (check-equal? arity parameter-count label))))

(test-case "all 28 repaired Wasm entry points agree with their first-class invokers"
  (check-equal? (length primitive-repaired-dispatch-arity-names) 28)
  (for* ([group (in-list primitive-repaired-dispatch-arity-groups)] [name (in-list (cddr group))])
    (define label (symbol->string name))
    (define entry (primitive-semantics-ref primitive-semantics-table (list 'core name)))
    (define arity (primitive-semantics-arity entry))
    (define type (cadr group))
    (define function (helper-form (string->symbol (format "$~a" name))))
    (define shape (primitive-arity->shape name arity))
    (check-eq? (car function) 'func label)
    (check-equal? (assoc 'type (filter pair? (cddr function))) (list 'type type) label)
    (check-equal? arity (old:primitive-arity/legacy name) label)
    (check-not-false shape label)
    (define invoker (first (procedure-primitive-invoker-forms (list shape))))
    (check-not-false (member type (map cadr (instructions invoker '(call_ref return_call_ref)))) label)
    (define inline (old:primitive-inline-spec-ref name))
    (when inline
      (check-true (old:primitive-inline-spec-covers-arity? inline arity) label))))

(test-case "the metadata table covers every registered compiler primitive"
  (check-equal? (length primitive-arity-only-names) 650)
  (check-equal? (sort (map primitive-semantics-name primitive-semantics-entries) symbol<?)
                (sort (remove-duplicates old:primitives) symbol<?)))

(define quoted-false-fold-names '(chaperone? continuation? fxvector? subprocess?))

;; expected-additional-fold : symbol? -> datum?
;;   Check the final migration policies independently of the other behavior facts.
(define (expected-additional-fold name)
  (cond
    [(memq name remaining-fold-resource-predicates)
     (list 'portable (unary-fold-evaluator-name name))]
    [(assq name remaining-fold-stencil-policies) => cadr]
    [(memq name quoted-false-fold-names) '(target wr-false-on-quoted-datum)]
    [(eq? name 'identity) '(portable host-identity)]
    [else 'never]))

(test-case "catalog behavior declarations provide evidence independently of optimizer permissions"
  (define reviewed-names (list->seteq reviewed-primitive-behavior-names))
  (define padded-names (list->seteq (append-map (lambda (group) (drop group 4)) padded-call-groups)))
  (check-true (set=? reviewed-names arity-only-names))
  (check-equal? (length positional-predicate-names) 21)
  (check-equal? primitive-positional-predicate-pilot-names positional-predicate-names)
  (for ([name (in-list primitive-arity-only-names)])
    (define label (symbol->string name))
    (define entry (primitive-semantics-ref primitive-semantics-table (list 'core name)))
    (check-eq? (primitive-semantics-predicate entry) 'unknown label)
    (check-eq? (primitive-semantics-lowering entry)
               (if (or (set-member? padded-names name)
                       (memq name positional-predicate-names)
                       (assq name remaining-fold-stencil-policies)
                       (memq name quoted-false-fold-names))
                   name
                   'unknown) label)
    (check-equal? (primitive-semantics-rewrites entry) '() label)
    (define signatures (primitive-semantics-signatures entry))
    (define expected-fold
      (if (memq name literal-type-fold-names)
          (list 'portable (unary-fold-evaluator-name name))
          (expected-additional-fold name)))
    (for ([signature (in-list signatures)])
      (check-equal? (primitive-behavior-fold (primitive-signature-behavior signature)) expected-fold label))
    (define has-facts?
      (for/or ([signature (in-list signatures)])
        (define behavior (primitive-signature-behavior signature))
        (ormap (lambda (fact) (not (eq? fact 'unknown)))
               (list (primitive-signature-results signature)
                     (primitive-behavior-effects behavior)
                     (primitive-behavior-allocation behavior)
                     (primitive-behavior-raises behavior)
                     (primitive-behavior-termination behavior)))))
    (check-equal? has-facts? (set-member? reviewed-names name) label)))

;; boolean-return-type : datum? -> (listof boolean?)
;;   Find the encoded normal results of a reviewed predicate expression.
(define (boolean-return-type expr)
  (match expr
    [`(return ,result) (boolean-return-type result)]
    [`(if (result (ref eq)) ,_ (then ,yes) (else ,no))
     (append (boolean-return-type yes) (boolean-return-type no))]
    ['(global.get $false) '(#f)]
    ['(global.get $true) '(#t)]
    [`(ref.i31 (i32.const ,n))
     (cond [(= n (immediate-rep #f)) '(#f)]
           [(= n (immediate-rep #t)) '(#t)]
           [else (error 'boolean-return-type "expected a boolean immediate: ~s" expr)])]
    [_ (error 'boolean-return-type "unreviewed predicate return: ~s" expr)]))

(test-case "reviewed leaf predicates use Boolean immediates and immutable tags"
  (define predicate-forms
    '(func type param result ref ref.i31 ref.test ref.cast ref.eq local.get global.get
      struct.get if then else return i32.const i32.eq i32.eqz i32.ge_u i32.lt_u))
  (define type-forms (instructions (generate-shared-types) '(type)))
  (for ([item '([$Regexp $kind] [$StencilVector $system?])])
    (define declaration (findf (lambda (form) (eq? (cadr form) (car item))) type-forms))
    (check-not-false (member `(field ,(cadr item) i32) (instructions declaration '(field)))))
  (for ([name (in-list reviewed-primitive-behavior-names)])
    (define entry (primitive-semantics-ref primitive-semantics-table `(core ,name)))
    (define signatures (primitive-semantics-signatures entry))
    (when (= (length signatures) 1)
      (define signature (car signatures))
      (define results (primitive-signature-results signature))
      (define behavior (primitive-signature-behavior signature))
      (when (and (andmap (lambda (argument) (eq? (primitive-argument-type argument) 'any))
                         (primitive-signature-arguments signature))
                 (member results '((values boolean) (values false)))
                 (match behavior
                   [(primitive-behavior 'none 'none 'checks-only 'guaranteed _) #t]
                   [_ #f]))
        (define label (symbol->string name))
        (define root (helper-form (string->symbol (format "$~a" name))))
        (when (memq name positional-predicate-names)
          (check-equal? (assoc 'type (filter pair? (cddr root))) '(type $Prim1) label)
          (check-equal? (primitive-signature-arity signature) 1 label)
          (check-equal? results '(values boolean) label))
        (define function
          (cond
            [(eq? name 'empty?)
             (check-equal? (last root) '(call $null? (local.get $v)) label)
             (helper-form '$null?)]
            [else root]))
        ;; check-forms : any/c -> void?
        ;;   Keep unreviewed operations out of the closed predicate bodies.
        (define (check-forms datum)
          (when (pair? datum)
            (check-not-false (memq (car datum) predicate-forms) label)
            (for-each check-forms (cdr datum))))
        (check-forms function)
        (for ([global (in-list (instructions function '(global.get)))])
          (check-not-false (memq (cadr global) '($false $true $symbol:root-continuation-prompt-tag)) label))
        (for ([read (in-list (instructions function '(struct.get)))])
          (check-not-false (member (take (cdr read) 2) '(($Regexp $kind) ($StencilVector $system?))) label))
        (define outcomes
          (append (boolean-return-type (last function))
                  (append-map boolean-return-type (instructions function '(return)))))
        (when (equal? results '(values false))
          (check-true (andmap not outcomes) label))))))

(test-case "mutable pairs, assignment boxes and placeholders use the reviewed fields"
  (for ([row '([$mcons $MPair] [$boxed $Boxed] [$make-placeholder $Placeholder])])
    (match-define (list root type) row)
    (check-equal? (map cadr (instructions (helper-form root) '(struct.new))) (list type)))
  (for ([row '([$mcar $MPair $a] [$mcdr $MPair $d] [$unboxed $Boxed $v]
               [$unbox* $Box $v] [$placeholder-get $Placeholder $value])])
    (match-define (list root type field) row)
    (check-equal? (map (lambda (op) (take (cdr op) 2)) (instructions (helper-form root) '(struct.get)))
                  (list (list type field))))
  (for ([row '([$set-mcar! $MPair $a] [$set-mcdr! $MPair $d] [$set-boxed! $Boxed $v]
               [$initialize-boxed! $Boxed $v] [$set-box*! $Box $v] [$placeholder-set! $Placeholder $value])])
    (match-define (list root type field) row)
    (check-equal? (map (lambda (op) (take (cdr op) 2)) (instructions (helper-form root) '(struct.set)))
                  (list (list type field)))))

(test-case "module-path index splitting constructs a two-value result"
  (define entry (primitive-semantics-ref primitive-semantics-table '(core module-path-index-split)))
  (check-equal? (primitive-signature-result-arity (car (primitive-semantics-signatures entry)) 1) 2)
  (define packs (instructions (helper-form '$module-path-index-split) '(array.new_fixed)))
  (check-equal? (map (lambda (form) (take form 3)) packs) '((array.new_fixed $Values 2))))

(test-case "module cells and stencil vectors implement the reviewed state checks"
  (for ([name '(module-variable-ref module-variable-ref/no-check module-variable-set!/check-undefined!)])
    (define entry (primitive-semantics-ref primitive-semantics-table `(core ,name)))
    (define signature (car (primitive-semantics-signatures entry)))
    (check-equal? (primitive-signature-requirements signature) '((initialized-module-variable cell)))
    (define body (helper-form (string->symbol (format "$~a" name))))
    (check-not-false (member '(global.get $undefined) (instructions body '(global.get))))
    (check-not-false (memq '$raise-unbound-variable-reference (map cadr (instructions body '(call))))))
  (define writes (instructions (helper-form '$$system-stencil-vector-truncate!) '(struct.set)))
  (check-equal? (map (lambda (form) (take form 3)) writes) '((struct.set $StencilVector $mask)))
  (check-not-false (pair? (instructions (helper-form '$stencil-vector-ref) '(array.len)))))

(test-case "fixed list positions and multi-result splits match the emitted Wasm"
  (for ([name '(second third fourth fifth sixth seventh eighth ninth tenth eleventh
                twelfth thirteenth fourteenth fifteenth)]
        [index (in-naturals 1)])
    (define entry (primitive-semantics-ref primitive-semantics-table `(core ,name)))
    (define signature (car (primitive-semantics-signatures entry)))
    (check-equal? (primitive-signature-requirements signature)
                  `((list-index-in-range xs (literal ,index))))
    (define body (helper-form (string->symbol (format "$~a" name))))
    (define list-ref-call
      (findf (lambda (form) (eq? (cadr form) '$list-ref)) (instructions body '(call))))
    (check-equal? (last list-ref-call) `(ref.i31 (i32.shl (i32.const ,index) (i32.const 1)))))
  (for ([row '((partition 2 2) (split-at 2 2) (split-at-right 2 2)
               (splitf-at 2 2) (splitf-at-right 2 2)
               (drop-common-prefix 3 2) (split-common-prefix 3 3))])
    (match-define (list name arity count) row)
    (define entry (primitive-semantics-ref primitive-semantics-table `(core ,name)))
    (define signature (last (primitive-semantics-signatures entry)))
    (check-equal? (primitive-signature-result-arity signature arity) count)
    (define body (helper-form (string->symbol (format "$~a" name))))
    (define packs (filter (lambda (form) (eq? (cadr form) '$Values))
                          (instructions body '(array.new_fixed))))
    (check-false (null? packs))
    (check-true (andmap (lambda (form) (= (caddr form) count)) packs))))

(test-case "procedure-object registration agrees with reflection before, during, and after FFI shadowing"
  (define shadowing
    (for/list ([name (in-list core-primitive-registration-names)])
      (foreign name "metadata" "test" '(value value) '(value))))
  (for ([foreigns (in-list (list '() shadowing '()))])
    (parameterize ([current-ffi-foreigns foreigns])
      (for ([name (in-list core-primitive-registration-names)])
        (check-equal? (core-primitive-procedure-object? name)
                      (and (primitive->description name) #t)
                      (symbol->string name)))))
  (check-false (core-primitive-procedure-object? 'unregistered)))

(test-case "runtime primitive objects retain their legacy arities and emit unknown result arity"
  (define names (runtime-described-primitives (map primitive-semantics-name primitive-semantics-entries)))
  (define legacy
    (for/list ([name (in-list names)])
      (list name (primitive-description-arity (primitive->description name)))))
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-arity-mode mode])
      (check-equal? (runtime-primitive-initializer-bindings names) legacy (symbol->string mode))))
  (for ([form (in-list (runtime-primitive-initializer-forms names))])
    (check-equal? (last (caddr form)) `(ref.i31 (i32.const ,(immediate-rep #f)))
                  (symbol->string (cadr form)))))

(test-case "all typed roots and reviewed support helpers are in the runtime inventory"
  (check-equal? (sort (hash-keys inventories) symbol<?) (sort (map primitive-semantics-name typed-entries) symbol<?))
  (for ([item '((vector-ref $vector-ref/who $vector-index/i32)
               (list-ref $list-index/i32/who $list-ref/checked)
               (list-tail $list-index/i32/who $list-tail/checked/who)
               (add1 $integer-add/2 $exact-rational-add/2 $+/2)
               (sub1 $integer-sub/2 $exact-rational-sub/2 $-/2)
               (abs $integer-abs $exact-rational-abs)
               (bitwise-and $bitwise-and/2 $integer-bitwise-and/2)
               (bitwise-ior $bitwise-ior/2 $integer-bitwise-ior/2)
               (bitwise-xor $bitwise-xor/2 $integer-bitwise-xor/2)
               (string-ref $string-index/i32/who $string-ref/checked)
               (string-append $string-append/who $string-copy)
               (string->symbol $string->symbol/checked $symbol-table-find $symbol-table-insert)
               (make-vector $vector-length/i32/who $make-vector/checked)
               (make-string $string-length/i32/who $make-string/checked)
               (make-bytes $bytes-length/i32/who $byte-value/i32/who)
               (string-append-immutable $string-append/who $string-copy)
               (keyword->immutable-string $keyword->immutable-string/checked)
               (current-output-port $parameter-value-or-global $parameterization-ref $extend-current-parameterization!))])
    (for ([helper (in-list (cdr item))])
      (check-not-false (member (~a helper) (hash-ref (hash-ref inventories (car item)) 'helpers))))))

(test-case "collection entry points declare the types checked by first-class dispatch"
  (for ([entry '([$subbytes $Prim23]
                 [$vector-copy! $Prim35]
                 [$bytes-copy! $Prim35]
                 [$string-set! $Prim3]
                 [$bytes-set! $Prim3])])
    (match-define (list name expected) entry)
    (match-define `(func ,_ (type ,type) ,_ ...) (helper-form name))
    (check-eq? type expected)))

(test-case "new selector entries record unary normal results with conservative effects"
  (for ([name (in-list pair-selector-primitives)])
    (define entry (primitive-semantics-ref primitive-semantics-table (list 'core name)))
    (match-define (list signature) (primitive-semantics-signatures entry))
    (check-equal? (primitive-signature-arity signature) 1 (~a name))
    (check-equal? (map primitive-argument-type (primitive-signature-arguments signature)) '(pair) (~a name))
    (check-equal? (primitive-signature-results signature) '(values any) (~a name))
    (check-equal? (primitive-signature-behavior signature)
                  (primitive-behavior 'unknown 'unknown 'unknown 'unknown 'never) (~a name))
    (check-equal? (primitive-semantics-rewrites entry) '() (~a name))
    (define root (cdr (assq name roots)))
    (match-define `(func ,_ (type ,type) ,_ ...) (helper-form root))
    (check-eq? type '$Prim1 (~a name))))

(test-case "ordered comparison entries use the checked variadic Wasm interface"
  (for ([name (in-list ordered-comparison-primitives)])
    (define entry (primitive-semantics-ref primitive-semantics-table (list 'core name)))
    (match-define (list signature) (primitive-semantics-signatures entry))
    (check-equal? (primitive-signature-arity signature) (arity-at-least 1) (~a name))
    (check-equal? (primitive-signature-results signature) '(values boolean) (~a name))
    (check-equal? (primitive-semantics-rewrites entry) '() (~a name))
    (define root (cdr (assq name roots)))
    (match-define `(func ,_ (type ,type) ,_ ...) (helper-form root))
    (check-eq? type '$Prim>=1 (~a name))))

(test-case "mutability and hash predicates declare their checked Wasm call shapes"
  (for ([name (in-list mutability-predicate-primitives)])
    (define entry (primitive-semantics-ref primitive-semantics-table (list 'core name)))
    (match-define (list signature) (primitive-semantics-signatures entry))
    (check-equal? (primitive-signature-arity signature) 1 (~a name))
    (check-equal? (map primitive-argument-type (primitive-signature-arguments signature))
                  (if (memq name hash-kind-predicates) '(hash) '(any)) (~a name))
    (check-equal? (primitive-signature-results signature) '(values boolean) (~a name))
    (define root (cdr (assq name roots)))
    (match-define `(func ,_ (type ,type) ,_ ...) (helper-form root))
    (check-eq? type '$Prim1 (~a name))))

(test-case "hash operations declare their checked Wasm call shapes"
  (for ([spec (in-list hash-operation-arities)])
    (define name (car spec))
    (define arity (cdr spec))
    (define expected
      (match arity
        [(arity-at-least 0) '$Prim>=0]
        ['(0 1) '$Prim01]
        ['(2 3) '$Prim23]
        [(? exact-nonnegative-integer? n) (string->symbol (format "$Prim~a" n))]))
    (define entry (primitive-semantics-ref primitive-semantics-table (list 'core name)))
    (check-equal? (primitive-semantics-arity entry) arity (~a name))
    (check-equal? (primitive-semantics-rewrites entry) '() (~a name))
    (for ([signature (in-list (primitive-semantics-signatures entry))])
      (check-equal? (primitive-signature-behavior signature)
                    (primitive-behavior 'unknown 'unknown 'unknown 'unknown 'never) (~a name)))
    (match-define `(func ,_ (type ,type) ,_ ...) (helper-form (cdr (assq name roots))))
    (check-eq? type expected (~a name))))

(test-case "Unicode declarations match the checked Wasm entry points"
  (for ([spec (in-list unicode-primitive-arities)])
    (define name (car spec))
    (define arity (cdr spec))
    (define expected
      (match arity
        [1 '$Prim1]
        [2 '$Prim2]
        ['(2 3) '$Prim23]
        ['(1 2 3) '$Prim13]
        ['(1 2 3 4) '$Prim14]))
    (define entry (primitive-semantics-ref primitive-semantics-table (list 'core name)))
    (check-equal? (primitive-semantics-arity entry) arity (~a name))
    (check-equal? (primitive-semantics-rewrites entry) '() (~a name))
    (for ([signature (in-list (primitive-semantics-signatures entry))])
      (check-equal? (primitive-signature-behavior signature)
                    (primitive-behavior 'unknown 'unknown 'unknown 'unknown 'never) (~a name)))
    (match-define `(func ,_ (type ,type) ,_ ...) (helper-form (cdr (assq name roots))))
    (check-eq? type expected (~a name)))
  (check-not-false
   (for/or ([form (in-list (instructions (helper-form '$char-grapheme-step) '(array.new_fixed)))])
     (match form
       [`(array.new_fixed $Values 2 ,_ ,_) #t]
       [_ #f]))))

;; expected-numeric-behavior : symbol? -> primitive-behavior?
;;   Check the review's explicit fold policies and preserve the other facts.
(define (expected-numeric-behavior name)
  (define fold (if (memq name numeric-fold-names)
                   (list 'portable (unary-fold-evaluator-name name))
                   'never))
  (primitive-behavior 'unknown 'unknown 'unknown 'unknown fold))

(test-case "numeric predicates match the arity and normal result of their checked entry points"
  (for ([spec (in-list numeric-predicate-arities)])
    (define name (car spec))
    (define arity (cdr spec))
    (define entry (primitive-semantics-ref primitive-semantics-table (list 'core name)))
    (define signature (car (primitive-semantics-signatures entry)))
    (define expected-inputs
      (case name
        [(single-flonum-available?) '()]
        [(positive? negative?) '(real)]
        [(even? odd?) '(integer)]
        [else '(any)]))
    (check-equal? (primitive-semantics-arity entry) arity (~a name))
    (check-equal? (map primitive-argument-type (primitive-signature-arguments signature))
                  expected-inputs (~a name))
    (check-equal? (primitive-signature-results signature) '(values boolean) (~a name))
    (check-equal? (primitive-signature-behavior signature)
                  (expected-numeric-behavior name) (~a name))
    (check-equal? (primitive-semantics-rewrites entry) '() (~a name))
    (match-define `(func ,_ (type ,type) ,_ ...) (helper-form (cdr (assq name roots))))
    (check-eq? type (if (zero? arity) '$Prim0 '$Prim1) (~a name))))

(test-case "numeric operation declarations match the checked Wasm call shapes"
  (for ([spec (in-list numeric-operation-arities)])
    (define name (car spec))
    (define arity (cdr spec))
    (define entry (primitive-semantics-ref primitive-semantics-table (list 'core name)))
    (define signature (car (primitive-semantics-signatures entry)))
    (define expected-count (if (memq name numeric-operation-multiple-results) 2 1))
    (check-equal? (primitive-semantics-arity entry) arity (~a name))
    (for ([argc (in-list (if (arity-at-least? arity) '(0 1 6) (list arity)))])
      (check-equal? (primitive-signature-result-arity signature argc) expected-count (~a name)))
    (check-equal? (primitive-signature-behavior signature)
                  (primitive-behavior 'unknown 'unknown 'unknown 'unknown 'never) (~a name))
    (check-equal? (primitive-semantics-rewrites entry) '() (~a name))
    (define form (helper-form (cdr (assq name roots))))
    (match-define `(func ,_ (type ,type) ,_ ...) form)
    (check-eq? type (if (arity-at-least? arity) '$Prim>=0 (string->symbol (format "$Prim~a" arity))) (~a name))
    (when (= expected-count 2)
      (check-not-false (member '(array.new_fixed $Values 2)
                               (map (lambda (inst) (take inst 3)) (instructions form '(array.new_fixed)))) (~a name)))))

(test-case "elementary math declarations match the checked Wasm call shapes"
  (for ([spec (in-list elementary-math-arities)])
    (define name (car spec))
    (define arity (cdr spec))
    (define entry (primitive-semantics-ref primitive-semantics-table (list 'core name)))
    (define signatures (primitive-semantics-signatures entry))
    (check-equal? (primitive-semantics-arity entry) arity (~a name))
    (check-equal? (map primitive-signature-arity signatures) (if (list? arity) arity (list arity)) (~a name))
    (for ([signature (in-list signatures)])
      (check-equal? (primitive-signature-result-arity signature (primitive-signature-arity signature)) 1 (~a name))
      (when (memq name elementary-math-boolean-primitives)
        (check-equal? (primitive-signature-results signature) '(values boolean) (~a name)))
      (check-equal? (primitive-signature-behavior signature)
                    (expected-numeric-behavior name) (~a name)))
    (check-equal? (primitive-semantics-rewrites entry) '() (~a name))
    (match-define `(func ,_ (type ,type) ,_ ...) (helper-form (cdr (assq name roots))))
    (check-eq? type (if (list? arity) '$Prim12 (string->symbol (format "$Prim~a" arity))) (~a name)))
  (define atan (primitive-semantics-ref primitive-semantics-table '(core atan)))
  (check-equal? (map (lambda (signature) (map primitive-argument-type (primitive-signature-arguments signature)))
                     (primitive-semantics-signatures atan))
                '((number) (real real))))

(test-case "fixnum declarations match the public Wasm entry points and binary specializations"
  (for ([spec (in-list fixnum-arities)])
    (define name (car spec))
    (define arity (cdr spec))
    (define entry (primitive-semantics-ref primitive-semantics-table (list 'core name)))
    (match-define (list signature) (primitive-semantics-signatures entry))
    (define fixed-types (map primitive-argument-type (primitive-signature-arguments signature)))
    (define rest (primitive-signature-rest signature))
    (define minimum (if (arity-at-least? arity) (arity-at-least-value arity) arity))
    (define rest? (arity-at-least? arity))
    (define return-type
      (cond [(memq name fixnum-boolean-primitives) 'boolean]
            [(eq? name 'fx->fl) 'flonum]
            [else 'fixnum]))
    (check-equal? (primitive-semantics-arity entry) arity (~a name))
    (check-equal? fixed-types (make-list minimum (if (eq? name 'fl->fx) 'flonum 'fixnum)) (~a name))
    (check-equal? (and rest (primitive-argument-type rest)) (and rest? 'fixnum) (~a name))
    (check-equal? (primitive-signature-results signature) `(values ,return-type) (~a name))
    (check-equal? (primitive-signature-behavior signature)
                  (primitive-behavior 'unknown 'unknown 'unknown 'unknown 'never) (~a name))
    (check-equal? (primitive-semantics-rewrites entry) '() (~a name))
    (match-define `(func ,_ (type ,type) ,_ ...) (helper-form (cdr (assq name roots))))
    (check-eq? type (string->symbol (format "$Prim~a~a" (if rest? ">=" "") minimum)) (~a name))
    (when rest?
      (match-define `(func ,_ (type ,binary-type) ,_ ...)
        (helper-form (string->symbol (format "$~a/2" name))))
      (check-eq? binary-type '$Prim2 (~a name)))))

(test-case "flonum declarations match public Wasm entry points and binary specializations"
  (for ([spec (in-list flonum-arities)])
    (define name (car spec))
    (define arity (cdr spec))
    (define entry (primitive-semantics-ref primitive-semantics-table (list 'core name)))
    (match-define (list signature) (primitive-semantics-signatures entry))
    (define fixed-types (map primitive-argument-type (primitive-signature-arguments signature)))
    (define rest (primitive-signature-rest signature))
    (define rest? (arity-at-least? arity))
    (define minimum (if rest? (arity-at-least-value arity) arity))
    (define input-types
      (case name
        [(->fl) '(exact-integer)]
        [(flbit-field) '(flonum exact-nonnegative-integer exact-nonnegative-integer)]
        [else (make-list minimum 'flonum)]))
    (define return-type
      (case name
        [(fl->exact-integer) 'exact-integer]
        [(flbit-field) 'exact-nonnegative-integer]
        [else (if (memq name flonum-boolean-primitives) 'boolean 'flonum)]))
    (check-equal? (primitive-semantics-arity entry) arity (~a name))
    (check-equal? fixed-types input-types (~a name))
    (check-equal? (and rest (primitive-argument-type rest)) (and rest? 'flonum) (~a name))
    (check-equal? (primitive-signature-results signature) `(values ,return-type) (~a name))
    (check-equal? (primitive-signature-behavior signature)
                  (primitive-behavior 'unknown 'unknown 'unknown 'unknown 'never) (~a name))
    (check-equal? (primitive-semantics-rewrites entry) '() (~a name))
    (match-define `(func ,_ (type ,type) ,_ ...) (helper-form (cdr (assq name roots))))
    (check-eq? type (string->symbol (format "$Prim~a~a" (if rest? ">=" "") minimum)) (~a name))
    (when rest?
      (match-define `(func ,_ (type ,binary-type) ,_ ...)
        (helper-form (string->symbol (format "$~a/2" name))))
      (check-eq? binary-type '$Prim2 (~a name)))))

(test-case "text declarations match Wasm entry points and one normal result"
  (for ([spec (in-list text-arities)])
    (define name (car spec))
    (define arity (cdr spec))
    (define entry (primitive-semantics-ref primitive-semantics-table (list 'core name)))
    (check-equal? (primitive-semantics-arity entry) arity (~a name))
    (for ([signature (in-list (primitive-semantics-signatures entry))])
      (match-define (list 'values type) (primitive-signature-results signature))
      (check-equal? (eq? type 'boolean) (and (memq name text-boolean-primitives) #t) (~a name))
      (check-equal? (primitive-behavior-fold (primitive-signature-behavior signature)) 'never (~a name)))
    (check-equal? (primitive-semantics-rewrites entry) '() (~a name))
    (define expected-type
      (cond [(arity-at-least? arity) (string->symbol (format "$Prim>=~a" (arity-at-least-value arity)))]
            [(equal? arity '(1 2 3 4)) '$Prim14]
            [(equal? arity '(0 1)) '$Prim01]
            [else '$Prim1]))
    (check-equal? (assq 'type (cddr (helper-form (cdr (assq name roots)))))
                  (list 'type expected-type) (~a name))))

(test-case "seventeen new predicates have audited unary call shapes and leaf helpers"
  (check-equal? (length unary-predicate-names) 17)
  (for ([name (in-list unary-predicate-names)])
    (define entry (primitive-semantics-ref primitive-semantics-table (list 'core name)))
    (define signature (first (primitive-semantics-signatures entry)))
    (check-equal? (primitive-semantics-signatures entry) (list signature) (~a name))
    (check-equal? (primitive-signature-arity signature) 1 (~a name))
    (check-equal? (map primitive-argument-type (primitive-signature-arguments signature)) '(any) (~a name))
    (check-equal? (primitive-signature-requirements signature) '() (~a name))
    (check-equal? (primitive-signature-keywords signature) '() (~a name))
    (check-equal? (primitive-signature-results signature) '(values boolean) (~a name))
    (define fold (if (memq name unary-fold-names) (list 'portable (unary-fold-evaluator-name name)) 'never))
    (check-equal? (primitive-signature-behavior signature)
                  (primitive-behavior 'none 'none 'checks-only 'guaranteed fold) (~a name))
    (check-equal? (old:primitive-arity/legacy name) 1 (~a name))
    (check-true (old:single-valued-primitive?/legacy name) (~a name))
    (for ([count '(0 1 2 3 6 8 1000)])
      (check-equal? (old:discardable-primitive-call?/legacy name count) (= count 1) (~a name)))
    (define root (cdr (assq name roots)))
    (define inv (hash-ref inventories name))
    (check-equal? (hash-ref inv 'helpers) (list (~a root)) (~a name))
    (for ([key '(unresolved indirectCallHelpers rootDirectCalls rootAllocations)])
      (check-equal? (hash-ref inv key) '() (format "~a ~a" name key)))
    ;; Field reads in the numeric helpers inspect immutable number payloads.
    (check-equal? (instructions (helper-form root)
                                '(global.set struct.set array.set i32.store i64.store unreachable loop))
                  '() (~a name))))

(test-case "port declarations match Wasm entry points and normal return counts"
  (for ([spec (in-list (append port-arities bulk-port-arities))])
    (define name  (car spec))
    (define arity (cdr spec))
    (define label (~a name))
    (define entry (primitive-semantics-ref primitive-semantics-table (list 'core name)))
    (define form  (helper-form (cdr (assq name roots))))
    (define result-count (if (eq? name 'port-next-location) 3 1))
    (check-equal? (primitive-semantics-arity entry) arity label)
    (check-equal? (primitive-semantics-rewrites entry) '() label)
    (for ([signature (in-list (primitive-semantics-signatures entry))])
      (check-equal? (primitive-signature-result-arity signature (primitive-signature-arity signature))
                    result-count label)
      (check-equal? (equal? (primitive-signature-results signature) '(values boolean))
                    (and (memq name (append port-boolean-primitives bulk-port-boolean-primitives)) #t) label)
      (check-equal? (primitive-signature-behavior signature)
                    (primitive-behavior 'unknown 'unknown 'unknown 'unknown 'never) label))
    (match-define `(func ,_ (type ,type) ,_ ...) form)
    (cond
      [(memq name '(peek-bytes-avail! peek-bytes-avail!*))
       (define lowering (old:primitive-inline-spec-ref name))
       (check-eq? type '$Prim>=1 label)
       (check-eq? (old:primitive-inline-spec-kind lowering) 'optional-rest label)
       (check-equal? (old:primitive-inline-spec-min lowering) 2 label)
       (check-equal? (old:primitive-inline-spec-max lowering) 6 label)]
      [else
       (define expected-type
         (string->symbol (if (list? arity) (format "$Prim~a~a" (car arity) (last arity))
                             (format "$Prim~a" arity))))
       (check-eq? type expected-type label)])
    (when (eq? name 'port-next-location)
      (check-equal? (map (lambda (form) (take form 3)) (instructions form '(array.new_fixed)))
                    '((array.new_fixed $Values 3)) label))))

(test-case "path declarations match legacy arities and Wasm call shapes"
  (for ([spec (in-list path-arities)])
    (define name  (car spec))
    (define arity (cdr spec))
    (define label (~a name))
    (define entry (primitive-semantics-ref primitive-semantics-table (list 'core name)))
    (define form  (helper-form (cdr (assq name roots))))
    (define expected-type
      (string->symbol
       (cond [(arity-at-least? arity) (format "$Prim>=~a" (arity-at-least-value arity))]
             [(list? arity) (format "$Prim~a~a" (car arity) (last arity))]
             [else (format "$Prim~a" arity)])))
    (match-define `(func ,_ (type ,type) ,_ ...) form)
    (check-eq? type expected-type label)
    (check-equal? (old:primitive-arity/legacy name) arity label)
    (check-equal? (primitive-semantics-arity entry) arity label)
    (check-equal? (primitive-semantics-rewrites entry) '() label)
    (for ([signature (in-list (primitive-semantics-signatures entry))])
      (define shape (primitive-signature-arity signature))
      (define argc  (if (arity-at-least? shape) (arity-at-least-value shape) shape))
      (check-equal? (primitive-signature-result-arity signature argc)
                    (if (eq? name 'split-path) 3 1) label)
      (check-equal? (equal? (primitive-signature-results signature) '(values boolean))
                    (and (memq name path-boolean-primitives) #t) label)
      (check-equal? (primitive-signature-behavior signature)
                    (primitive-behavior 'unknown 'unknown 'unknown 'unknown 'never) label))
    (when (eq? name 'split-path)
      (check-equal? (map (lambda (packing) (take packing 3)) (instructions form '(array.new_fixed)))
                    '((array.new_fixed $Values 3) (array.new_fixed $Values 3) (array.new_fixed $Values 3))
                    label))))

(test-case "treelist declarations match legacy arities and Wasm call shapes"
  (for ([spec (in-list treelist-arities)])
    (define name  (car spec))
    (define arity (cdr spec))
    (define label (~a name))
    (define entry (primitive-semantics-ref primitive-semantics-table (list 'core name)))
    (define form  (helper-form (cdr (assq name roots))))
    (define expected-type
      (string->symbol
       (cond [(arity-at-least? arity) (format "$Prim>=~a" (arity-at-least-value arity))]
             [(list? arity) (format "$Prim~a~a" (car arity) (last arity))]
             [else (format "$Prim~a" arity)])))
    (match-define `(func ,_ (type ,type) ,_ ...) form)
    (check-eq? type expected-type label)
    (check-equal? (old:primitive-arity/legacy name) arity label)
    (check-equal? (primitive-semantics-arity entry) arity label)
    (check-false (old:single-valued-primitive?/legacy name) label)
    (check-equal? (primitive-semantics-rewrites entry) '() label)
    (for ([signature (in-list (primitive-semantics-signatures entry))])
      (define shape (primitive-signature-arity signature))
      (define argc  (if (arity-at-least? shape) (arity-at-least-value shape) shape))
      (check-equal? (primitive-signature-result-arity signature argc)
                    (if (eq? name 'treelist-split-at) 2 1) label)
      (check-equal? (equal? (primitive-signature-results signature) '(values boolean))
                    (and (memq name treelist-boolean-primitives) #t) label)
      (check-equal? (primitive-signature-behavior signature)
                    (primitive-behavior 'unknown 'unknown 'unknown 'unknown (expected-additional-fold name)) label)))
  (check-equal? (map (lambda (packing) (take packing 3))
                     (instructions (helper-form '$treelist-split-at/checked) '(array.new_fixed)))
                (make-list 3 '(array.new_fixed $Values 2))))

(test-case "the host WebRacket make-treelist facade supports the default fill"
  (check-equal? (procedure-arity host-make-treelist) '(1 2))
  (check-equal? (host-treelist->list (host-make-treelist 2)) '(#f #f))
  (check-equal? (host-treelist->list (apply host-make-treelist '(2 7))) '(7 7))
  (check-exn exn:fail:contract? (lambda () (host-make-treelist -1))))

(test-case "vector operation declarations agree with legacy arities and Wasm call shapes"
  (for ([spec (in-list vector-operation-arities)])
    (define name  (car spec))
    (define arity (cdr spec))
    (define label (~a name))
    (define entry (primitive-semantics-ref primitive-semantics-table (list 'core name)))
    (define form  (helper-form (cdr (assq name roots))))
    (define expected-type
      (string->symbol
       (cond [(arity-at-least? arity) (format "$Prim>=~a" (arity-at-least-value arity))]
             [(list? arity) (format "$Prim~a~a" (car arity) (last arity))]
             [else (format "$Prim~a" arity)])))
    (match-define `(func ,_ (type ,type) ,_ ...) form)
    (check-eq? type expected-type label)
    (check-equal? (old:primitive-arity/legacy name) arity label)
    (check-equal? (primitive-semantics-arity entry) arity label)
    (check-equal? (primitive-semantics-rewrites entry) '() label)
    (define expected-results
      (cond [(eq? name 'vector->values) (arity-at-least 0)]
            [(memq name vector-operation-multiple-results) 2]
            [else 1]))
    (check-equal? (and (old:single-valued-primitive?/legacy name) #t)
                  (and (equal? expected-results 1) (not (memq name vector-operation-single-refinements))) label)
    (for ([signature (in-list (primitive-semantics-signatures entry))])
      (define shape (primitive-signature-arity signature))
      (define argc  (if (arity-at-least? shape) (arity-at-least-value shape) shape))
      (check-equal? (primitive-signature-result-arity signature argc) expected-results label)
      (check-equal? (primitive-signature-behavior signature)
                    (primitive-behavior 'unknown 'unknown 'unknown 'unknown 'never) label))
    (when (equal? expected-results 2)
      (check-equal? (map (lambda (packing) (take packing 3)) (instructions form '(array.new_fixed)))
                    '((array.new_fixed $Values 2)) label))))

(test-case "the host hash subset facade requires matching key comparisons"
  (check-true (host-hash-keys-subset? (make-hasheq '((a . 1))) (hasheq 'a 7 'b 8)))
  (check-exn #rx"given hash tables do not use the same key comparison"
             (lambda () (host-hash-keys-subset? (hasheq 'a 1) (hash 'a 1)))))

(test-case "hash traversal declarations agree with legacy arities and Wasm call shapes"
  (for ([spec (in-list hash-traversal-arities)])
    (define name  (car spec))
    (define arity (cdr spec))
    (define label (~a name))
    (define entry (primitive-semantics-ref primitive-semantics-table (list 'core name)))
    (define form  (helper-form (cdr (assq name roots))))
    (define expected-type
      (string->symbol (if (list? arity)
                          (format "$Prim~a~a" (car arity) (last arity))
                          (format "$Prim~a" arity))))
    (match-define `(func ,_ (type ,type) ,_ ...) form)
    (check-eq? type expected-type label)
    (check-equal? (old:primitive-arity/legacy name) arity label)
    (check-equal? (primitive-semantics-arity entry) arity label)
    (check-equal? (primitive-semantics-rewrites entry) '() label)
    (define result-count (if (eq? name 'hash-iterate-key+value) 2 1))
    (check-equal? (and (old:single-valued-primitive?/legacy name) #t)
                  (and (= result-count 1) (not (memq name hash-traversal-single-refinements))) label)
    (define expected-fold
      (case name
        [(eq?) '(target wr-eq?)]
        [(eqv?) '(target wr-eqv?)]
        [(equal?) '(target wr-equal?)]
        [else 'never]))
    (for ([signature (in-list (primitive-semantics-signatures entry))])
      (define argc (primitive-signature-arity signature))
      (check-equal? (primitive-signature-result-arity signature argc) result-count label)
      (check-equal? (equal? (primitive-signature-results signature) '(values boolean))
                    (and (memq name hash-traversal-boolean-primitives) #t) label)
      (check-equal? (primitive-signature-behavior signature)
                    (primitive-behavior 'unknown 'unknown 'unknown 'unknown expected-fold) label))))

(test-case "exception declarations agree with legacy arities and checked Wasm entry points"
  (for ([spec (in-list exception-arities)])
    (define name  (car spec))
    (define arity (cdr spec))
    (define label (~a name))
    (define entry (primitive-semantics-ref primitive-semantics-table (list 'core name)))
    (define form  (helper-form (cdr (assq name roots))))
    (match-define `(func ,_ (type ,type) ,_ ...) form)
    (check-eq? type (string->symbol (format "$Prim~a" arity)) label)
    (check-equal? (old:primitive-arity/legacy name) arity label)
    (check-equal? (primitive-semantics-arity entry) arity label)
    (check-equal? (primitive-semantics-rewrites entry) '() label)
    (check-equal? (and (old:single-valued-primitive?/legacy name) #t)
                  (not (memq name exception-single-refinements)) label)
    (define signature (car (primitive-semantics-signatures entry)))
    (check-equal? (primitive-signature-result-arity signature arity) 1 label)
    (check-equal? (equal? (primitive-signature-results signature) '(values boolean))
                  (and (memq name exception-boolean-primitives) #t) label)
    (check-equal? (primitive-signature-behavior signature)
                  (primitive-behavior 'unknown 'unknown 'unknown 'unknown 'never) label)
    (when (> arity 1)
      (define calls (map cadr (instructions form '(call return_call))))
      (check-equal? (take calls 2) '($exn-ensure-message $exn-ensure-marks) label)
      (check-not-false (memq '$string->immutable-string calls) label))))

(test-case "source-location and syntax declarations agree with Wasm call shapes"
  (for ([spec (in-list source-location-arities)])
    (define name  (car spec))
    (define arity (cdr spec))
    (define label (~a name))
    (define entry (primitive-semantics-ref primitive-semantics-table (list 'core name)))
    (define form  (helper-form (cdr (assq name roots))))
    (match-define `(func ,_ (type ,type) ,_ ...) form)
    (check-eq? type (if (eq? name 'datum->syntax) '$Prim25 (string->symbol (format "$Prim~a" arity))) label)
    (check-equal? (old:primitive-arity/legacy name) arity label)
    (check-equal? (primitive-semantics-arity entry) arity label)
    (check-equal? (primitive-semantics-rewrites entry) '() label)
    (check-equal? (and (old:single-valued-primitive?/legacy name) #t)
                  (not (memq name source-location-single-refinements)) label)
    (for ([signature (in-list (primitive-semantics-signatures entry))])
      (check-equal? (primitive-signature-result-arity signature (length (primitive-signature-arguments signature))) 1 label)
      (check-equal? (equal? (primitive-signature-results signature) '(values boolean))
                    (and (memq name source-location-boolean-primitives) #t) label)
      (check-equal? (primitive-signature-behavior signature)
                    (primitive-behavior 'unknown 'unknown 'unknown 'unknown 'never) label))))

(test-case "structure declarations match the direct Wasm types and first-class invokers"
  (for ([spec (in-list structure-arities)])
    (define name (car spec))
    (define arity (cdr spec))
    (define label (~a name))
    (define entry (primitive-semantics-ref primitive-semantics-table (list 'core name)))
    (define form (helper-form (cdr (assq name roots))))
    (define multi (assq name structure-multiple-results))
    (define count (if multi (cdr multi) 1))
    (define-values (expected-type expected-shape)
      (case name
        [(make-prefab-struct) (values '$Prim>=1 7)]
        [(make-struct-type) (values '$Prim4-11 36)]
        [(make-struct-type-property) (values '$Prim17 37)]
        [(make-struct-field-accessor make-struct-field-mutator) (values '$Prim25 23)]
        [(struct-type-property-predicate-procedure?) (values '$Prim12 18)]
        [else (values '$Prim1 1)]))
    (match-define `(func ,_ (type ,type) ,_ ...) form)
    (check-eq? type expected-type label)
    (check-equal? (primitive-arity->shape name arity) expected-shape label)
    (check-equal? (old:primitive-arity/legacy name) arity label)
    (check-equal? (primitive-semantics-arity entry) arity label)
    (check-equal? (primitive-semantics-rewrites entry) '() label)
    (check-equal? (and (old:single-valued-primitive?/legacy name) #t)
                  (not (or multi (memq name structure-single-refinements))) label)
    (for ([signature (in-list (primitive-semantics-signatures entry))])
      (check-equal? (primitive-signature-result-arity signature (length (primitive-signature-arguments signature))) count label)
      (check-equal? (equal? (primitive-signature-results signature) '(values boolean))
                    (and (memq name structure-boolean-primitives) #t) label)
      (check-equal? (primitive-signature-behavior signature)
                    (primitive-behavior 'unknown 'unknown 'unknown 'unknown 'never) label))))

(test-case "procedure declarations match the direct Wasm types and first-class invokers"
  (for ([spec (in-list procedure-arities)])
    (define name (car spec))
    (define arity (cdr spec))
    (define label (~a name))
    (define entry (primitive-semantics-ref primitive-semantics-table (list 'core name)))
    (define form (helper-form (cdr (assq name roots))))
    (define-values (expected-type expected-shape)
      (case name
        [(apply) (values '$Prim>=2 8)]
        [(compose compose1) (values '$Prim>=0 6)]
        [(procedure-arity-includes? procedure-rename) (values '$Prim23 14)]
        [(procedure-reduce-arity procedure-reduce-arity-mask) (values '$Prim24 22)]
        [else (values '$Prim1 1)]))
    (match-define `(func ,_ (type ,type) ,_ ...) form)
    (check-eq? type expected-type label)
    (check-equal? (primitive-arity->shape name arity) expected-shape label)
    (check-equal? (old:primitive-arity/legacy name) arity label)
    (check-equal? (primitive-semantics-arity entry) arity label)
    (check-equal? (primitive-semantics-rewrites entry) '() label)
    (check-equal? (and (old:single-valued-primitive?/legacy name) #t)
                  (not (or (eq? name 'apply) (memq name procedure-single-refinements))) label)
    (for ([signature (in-list (primitive-semantics-signatures entry))])
      (define count (+ (length (primitive-signature-arguments signature))
                       (if (primitive-signature-last signature) 1 0)))
      (check-equal? (primitive-signature-result-arity signature count) (if (eq? name 'apply) #f 1) label)
      (check-equal? (equal? (primitive-signature-results signature) '(values boolean))
                    (and (memq name procedure-boolean-primitives) #t) label)
      (check-equal? (primitive-signature-behavior signature)
                    (primitive-behavior (if (eq? name 'apply) '((invoke proc)) 'unknown)
                                        'unknown 'unknown 'unknown (expected-additional-fold name)) label))))

(test-case "date and time declarations match public arities and Wasm call shapes"
  (for ([spec (in-list date-time-arities)])
    (define name (car spec))
    (define arity (cdr spec))
    (define label (~a name))
    (define entry (primitive-semantics-ref primitive-semantics-table (list 'core name)))
    (define form (helper-form (cdr (assq name roots))))
    (define-values (expected-type expected-shape)
      (case name
        [(date make-date date* make-date*) (values '$Prim>=0 10)]
        [(current-process-milliseconds) (values '$Prim01 16)]
        [(seconds->date) (values '$Prim12 18)]
        [else (if (zero? arity) (values '$Prim0 0) (values '$Prim1 1))]))
    (match-define `(func ,_ (type ,type) ,_ ...) form)
    (check-eq? type expected-type label)
    (check-equal? (primitive-arity->shape name arity) expected-shape label)
    (check-equal? (old:primitive-arity/legacy name) arity label)
    (check-equal? (primitive-semantics-arity entry) arity label)
    (check-equal? (primitive-semantics-rewrites entry) '() label)
    (check-equal? (and (old:single-valued-primitive?/legacy name) #t)
                  (not (memq name date-time-single-refinements)) label)
    (for ([signature (in-list (primitive-semantics-signatures entry))])
      (check-equal? (primitive-signature-result-arity signature (length (primitive-signature-arguments signature))) 1 label)
      (check-equal? (equal? (primitive-signature-results signature) '(values boolean))
                    (and (memq name date-time-boolean-primitives) #t) label)
      (define effects
        (if (memq name '(current-seconds current-inexact-milliseconds current-milliseconds
                         current-process-milliseconds current-gc-milliseconds seconds->date current-date))
            '((read external))
            'unknown))
      (check-equal? (primitive-signature-behavior signature)
                    (primitive-behavior effects 'unknown 'unknown 'unknown (expected-additional-fold name)) label))))

(test-case "boolean policy declarations match their Wasm entry points and effects"
  (check-equal?
   (filter (lambda (name) (memq name webify-read-public-alias-symbols)) boolean-parameter-primitives)
   boolean-parameter-reader-provider-names)
  (for ([name (in-list boolean-parameter-primitives)])
    (define label (~a name))
    (define entry (primitive-semantics-ref primitive-semantics-table (list 'core name)))
    (define form (helper-form (cdr (assq name roots))))
    (match-define `(func ,_ (type ,type) ,_ ...) form)
    (check-eq? type '$Prim01 label)
    (check-equal? (primitive-arity->shape name '(0 1)) 16 label)
    (check-equal? (old:primitive-arity/legacy name) '(0 1) label)
    (check-equal? (primitive-semantics-arity entry) '(0 1) label)
    (check-equal? (primitive-semantics-rewrites entry) '() label)
    (check-equal? (and (old:single-valued-primitive?/legacy name) #t)
                  (not (memq name boolean-parameter-single-refinements)) label)
    (check-false (old:boolean-valued-primitive? name) label)
    (match-define (list getter setter) (primitive-semantics-signatures entry))
    (check-equal? (primitive-signature-results getter) '(values boolean) label)
    (check-equal? (primitive-signature-results setter) '(values void) label)
    (check-equal? (primitive-signature-arguments setter) (list (primitive-argument 'value 'any)) label)
    (check-equal? (primitive-signature-behavior getter)
                  (primitive-behavior '((read parameters)) 'unknown 'unknown 'unknown 'never) label)
    (check-equal? (primitive-signature-behavior setter)
                  (primitive-behavior '((read parameters) (write parameters)) 'unknown 'unknown 'unknown 'never) label)))

(test-case "typed parameters use the checked getter/setter ABI and conservative behavior"
  (for ([name (in-list dynamic-parameter-names)])
    (define label (~a name))
    (define entry (primitive-semantics-ref primitive-semantics-table (list 'core name)))
    (match-define `(func ,_ (type ,type) ,_ ...) (helper-form (cdr (assq name roots))))
    (check-eq? type '$Prim01 label)
    (check-equal? (old:primitive-arity/legacy name) '(0 1) label)
    (check-equal? (primitive-semantics-arity entry) '(0 1) label)
    (check-equal? (old:single-valued-primitive?/legacy name)
                  (not (memq name dynamic-parameter-single-refinements)) label)
    (check-equal? (primitive-semantics-rewrites entry) '() label)
    (match-define (list getter setter) (primitive-semantics-signatures entry))
    (check-equal? (primitive-signature-result-arity getter 0) 1 label)
    (check-equal? (primitive-signature-results setter) '(values void) label)
    (check-equal? (primitive-signature-behavior getter)
                  (primitive-behavior '((read parameters)) 'unknown 'unknown 'unknown 'never) label)
    (check-equal? (primitive-signature-behavior setter)
                  (primitive-behavior '((read parameters) (write parameters)) 'unknown 'unknown 'unknown 'never) label)))

(test-case "capturing and installing parameterizations use their own Wasm call shapes"
  (for ([name '(current-parameterization parameter? parameterization? call-with-parameterization)]
        [arity '(0 1 1 2)] [wasm-type '($Prim0 $Prim1 $Prim1 $Prim2)]
        [result-count '(1 1 1 #f)])
    (define entry (primitive-semantics-ref primitive-semantics-table (list 'core name)))
    (match-define `(func ,_ (type ,type) ,_ ...) (helper-form (cdr (assq name roots))))
    (check-eq? type wasm-type (~a name))
    (check-equal? (primitive-semantics-arity entry) arity (~a name))
    (check-equal? (old:primitive-arity/legacy name) arity (~a name))
    (check-equal? (primitive-signature-result-arity (car (primitive-semantics-signatures entry)) arity)
                  result-count (~a name))))

(test-case "runtime resource declarations match checked entry points and return counts"
  (for* ([group (in-list runtime-resource-groups)] [row (in-list (cdr group))])
    (match-define (list name arity type) row)
    (define label (~a name))
    (define entry (primitive-semantics-ref primitive-semantics-table (list 'core name)))
    (define form (helper-form (cdr (assq name roots))))
    (match-define `(func ,_ (type ,actual-type) ,body ...) form)
    (check-eq? actual-type type label)
    (check-equal? (filter (lambda (item) (and (pair? item) (eq? (car item) 'result))) body)
                  '((result (ref eq))) label)
    (check-equal? (primitive-semantics-arity entry) arity label)
    (check-not-false (primitive-arity->shape name arity) label)
    (check-equal? (old:single-valued-primitive?/legacy name)
                  (not (memq name runtime-resource-single-refinements)) label)
    (check-equal? (primitive-semantics-rewrites entry) '() label)
    (for ([signature (in-list (primitive-semantics-signatures entry))])
      (check-equal? (primitive-behavior-fold (primitive-signature-behavior signature))
                    (expected-additional-fold name) label))))

(test-case "synchronization declarations match the checked Wasm call shapes"
  (for* ([group (in-list synchronization-groups)] [row (in-list (cdr group))])
    (match-define (list name arity type) row)
    (define label (~a name))
    (define entry (primitive-semantics-ref primitive-semantics-table (list 'core name)))
    (define form (helper-form (cdr (assq name roots))))
    (match-define `(func ,_ (type ,actual-type) ,body ...) form)
    (check-eq? actual-type type label)
    (check-equal? (filter (lambda (item) (and (pair? item) (eq? (car item) 'result))) body)
                  '((result (ref eq))) label)
    (check-equal? (primitive-semantics-arity entry) arity label)
    (check-not-false (primitive-arity->shape name arity) label)
    (define callback-results? (memq name synchronization-variable-results))
    (check-equal? (old:single-valued-primitive?/legacy name)
                  (not (or callback-results? (memq name synchronization-single-refinements))) label)
    (check-equal? (primitive-semantics-rewrites entry) '() label)
    (for ([signature (in-list (primitive-semantics-signatures entry))])
      (check-equal? (eq? (primitive-signature-results signature) 'unknown) (and callback-results? #t) label)
      (check-equal? (primitive-behavior-fold (primitive-signature-behavior signature))
                    (expected-additional-fold name) label))))

(test-case "list calls use single-result helpers and keep comparator invocations inside the helper"
  (for ([name (in-list list-call-primitives)])
    (define root (cdr (assq name roots)))
    (define form (helper-form root))
    (check-equal? (filter (lambda (item) (and (pair? item) (eq? (car item) 'result))) form)
                  '((result (ref eq))) (~a name)))
  (for ([name '(member assoc remove)])
    (define root (cdr (assq name roots)))
    (check-not-false (pair? (instructions (helper-form root) '(call_ref))) (~a name))))

(define reviewed-catalog-evidence
  (for/hasheq ([name (in-list reviewed-primitive-behavior-names)])
    (define entry (primitive-semantics-ref primitive-semantics-table `(core ,name)))
    (define root (string->symbol (format "$~a" name)))
    (values name (hash-set (helper-inventory root) 'signatures
                           (map signature-evidence (primitive-semantics-signatures entry))))))

(call-with-output-file (build-path work "evidence.json")
  (lambda (out) (write-json (hasheq 'comparison comparison 'runtimeHelperInventories inventories
                                  'reviewedCatalog reviewed-catalog-evidence
                                  'scope "debug instrumentation disabled; transitive inventories include error paths and are not effect proofs") out)))
(for ([row (in-list comparison)])
  (printf "~a: arity ~a; single result ~a; fold ~a; classification ~a\n"
          (hash-ref row 'name) (hash-ref row 'declaredArity) (hash-ref row 'oldSingleValued)
          (hash-ref row 'oldFoldable) (hash-ref row 'classification)))
(printf "EVIDENCE ~a\n" (build-path work "evidence.json"))
