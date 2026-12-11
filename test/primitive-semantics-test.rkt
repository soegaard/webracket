#lang racket/base

(require rackunit racket/list racket/runtime-path syntax/modresolve
         "support/primitive-arity-catalog.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-semantics.rkt")

(define-runtime-path compiler "../pkgs/webracket-lib/compiler/compiler.rkt")
(define-runtime-path semantics "../pkgs/webracket-lib/compiler/private/primitive-semantics.rkt")
(define-runtime-path arity-adapter "../pkgs/webracket-lib/compiler/private/primitive-arity.rkt")
(define-runtime-path optional-adapter "../pkgs/webracket-lib/compiler/private/primitive-optional-call.rkt")
(define-runtime-path result-adapter "../pkgs/webracket-lib/compiler/private/primitive-single-result.rkt")
(define-runtime-path initializer-adapter "../pkgs/webracket-lib/compiler/private/primitive-initializer.rkt")
(define-runtime-path reflection-reference "support/primitive-reflection-reference.rkt")

;; parse : list? -> primitive-semantics?
;;   Build a test entry without adding it to any registry or compiler table.
(define (parse clauses)
  (parse-primitive-semantics 'probe clauses))

;; entry : symbol? -> primitive-semantics?
;;   Select a pilot entry using an explicit core ownership key.
(define (entry name)
  (primitive-semantics-ref primitive-semantics-table `(core ,name)))

;; signature : symbol? -> primitive-signature?
;;   Select the first signature of a pilot entry.
(define (signature name)
  (car (primitive-semantics-signatures (entry name))))

;; check-bad : syntax -> syntax
;;   Require a rejected declaration and an explanatory diagnostic.
(define-syntax-rule (check-bad pattern clauses)
  (check-exn pattern (lambda () (parse clauses))))

(test-case "definitions produce metadata without binding the procedure or registering themselves"
  (define original-not not)
  (define-primitive-semantics not
    [binding (core not)]
    [signatures [([x any]) -> (values boolean)]])
  (check-eq? not original-not)
  (check-true (not #f))
  (check-equal? (primitive-semantics-name not:semantics) 'not)
  (check-equal? (primitive-semantics-binding not:semantics) '(core not))
  (check-equal? (hash-count primitive-semantics-table)
                (+ 799 (length primitive-arity-only-names)))
  (check-true (immutable? primitive-semantics-table)))

(test-case "the compiler loads restricted adapters without exposing general semantic facts"
  (parameterize ([current-namespace (make-base-namespace)])
    (dynamic-require compiler #f)
    (check-true (module-declared? semantics #f))
    ;; Cached declarations may leave relative imports unresolved. Supply the
    ;; declaring file explicitly instead of resolving against the test runner.
    (define direct-imports
      (for*/list ([phase (in-list (module->imports compiler))]
                   [index (in-list (cdr phase))]
                   [name (in-value (resolve-module-path-index index compiler))]
                   #:when (path? name))
        (simplify-path name)))
    (check-not-false (member (simplify-path arity-adapter) direct-imports) (format "~s" direct-imports))
    (check-not-false (member (simplify-path optional-adapter) direct-imports))
    (check-not-false (member (simplify-path result-adapter) direct-imports) (format "~s" direct-imports))
    (check-not-false (member (simplify-path initializer-adapter) direct-imports) (format "~s" direct-imports))
    (check-false (member (simplify-path semantics) direct-imports))
    (check-false (module-declared? reflection-reference #f))
    ;; Compare against the live, unchanged compiler tables, not copies in the test.
    ((dynamic-require reflection-reference 'enable-primitive-reflection-reference!))
    (define current-arity (dynamic-require compiler 'primitive-arity))
    (define legacy-arity (dynamic-require compiler 'primitive-arity/legacy))
    (define inline-ref (dynamic-require compiler 'primitive-inline-spec-ref))
    (define inline-covers? (dynamic-require compiler 'primitive-inline-spec-covers-arity?))
    (for ([description (in-list primitive-semantics-entries)])
      (define name (primitive-semantics-name description))
      (check-equal? (primitive-semantics-arity description) (current-arity name) (symbol->string name))
      (if (memq name primitive-direct-only-arity-names)
          (check-false (legacy-arity name) (symbol->string name))
          (check-equal? (current-arity name) (legacy-arity name) (symbol->string name)))
      (define inline (inline-ref name))
      (when inline
        (check-true (inline-covers? inline (primitive-semantics-arity description)) (symbol->string name))))
    ;; No metadata records, behavior accessors, or general result queries are
    ;; exported from compiler.rkt; metadata is accessed through the adapters.
    (for ([name '(primitive-semantics-ref primitive-semantics-table primitive-signature-result-arity
                  primitive-signature-behavior primitive-behavior-fold)])
      (check-exn exn:fail? (lambda () (dynamic-require compiler name))))))

(test-case "unrecorded behavior and fold permissions stay conservative"
  (define description (parse '([binding (core probe)] [signatures [([x any]) -> unknown]])))
  (define sig (car (primitive-semantics-signatures description)))
  (check-equal? (primitive-signature-behavior sig)
                (primitive-behavior 'unknown 'unknown 'unknown 'unknown 'never))
  (check-equal? (primitive-semantics-predicate description) 'unknown)
  (check-equal? (primitive-semantics-lowering description) 'unknown)
  (check-equal? (primitive-semantics-rewrites description) '())
  (check-equal? (primitive-semantics-approvals description) '())
  (check-false (primitive-signature-result-arity sig 1))
  (check-false (primitive-signature-result-arity sig 2)))

(test-case "optimizer approvals are explicit and belong to verified core declarations"
  (define approved
    (parse '([binding (core probe)] [signatures [([x any]) -> (values boolean)]]
             [approvals single-result boolean-result])))
  (check-equal? (primitive-semantics-approvals approved) '(single-result boolean-result))
  (check-false (memq 'probe (primitive-approved-core-names 'boolean-result)))
  (check-bad #rx"optimizer approvals require a core binding"
             '([binding (provider example/not probe)] [signatures [() -> unknown]] [approvals discard]))
  (check-bad #rx"duplicate optimizer approval"
             '([binding (core probe)] [signatures [() -> unknown]] [approvals discard discard]))
  (check-bad #rx"optimizer-approval"
             '([binding (core probe)] [signatures [() -> unknown]] [approvals magic]))
  (check-bad #rx"conflicting single-result approvals"
             '([binding (core probe)] [signatures [() -> unknown]]
               [approvals single-result refuse-single-result])))

(test-case "core, provider, and unrelated same-named bindings stay separate"
  (define provider
    (parse-primitive-semantics 'provider-not
      '([binding (provider example/not not)] [signatures [() -> (values any)]])))
  (define table (build-primitive-semantics-table (list (entry 'not) provider)))
  (check-eq? (primitive-semantics-ref table '(core not)) (entry 'not))
  (check-eq? (primitive-semantics-ref table '(provider example/not not)) provider)
  (check-false (primitive-semantics-ref table 'not))
  (check-false (primitive-semantics-ref table '(provider other/not not)))
  (check-false (primitive-semantics-ref table '(lexical not)))
  (check-exn #rx"duplicate primitive entry"
             (lambda () (build-primitive-semantics-table (list provider provider))))
  (check-exn #rx"duplicate binding owner"
             (lambda ()
               (build-primitive-semantics-table
                (list (entry 'not) (struct-copy primitive-semantics (entry 'not) [name 'alias]))))))

(test-case "derived arities, target evaluator, and case-specific behavior"
  (check-equal? (primitive-semantics-arity (entry 'make-vector)) '(1 2))
  (check-equal? (primitive-semantics-arity (entry 'values)) (arity-at-least 0))
  (check-equal? (primitive-semantics-arity (entry 'current-output-port)) '(0 1))
  (check-equal? (primitive-semantics-predicate (entry 'fixnum?)) 'fixnum)
  (check-equal? (primitive-behavior-fold (primitive-signature-behavior (signature 'fixnum?)))
                '(target wr-signed-fixnum?))
  (check-equal? (primitive-behavior-fold (primitive-signature-behavior (signature 'not)))
                '(portable host-not))
  (check-equal? (primitive-signature-requirements (signature 'vector-ref))
                '((vector-index-in-range v i)))
  (check-equal? (map (lambda (sig) (primitive-behavior-effects (primitive-signature-behavior sig)))
                     (primitive-semantics-signatures (entry 'current-output-port)))
                '(((read parameters)) ((read parameters) (write parameters))))
  (check-equal? (primitive-behavior-allocation (primitive-signature-behavior (signature 'box)))
                '(fresh mutable))
  (check-equal? (primitive-behavior-raises (primitive-signature-behavior (signature 'box))) 'unknown)
  (check-equal? (primitive-signature-behavior (signature 'cons))
                (primitive-behavior 'none '(fresh immutable) 'unknown 'unknown 'never))
  (check-equal? (primitive-behavior-allocation (primitive-signature-behavior (signature 'values))) 'may)
  (check-equal? (primitive-behavior-raises (primitive-signature-behavior (signature 'values))) 'unknown)
  (check-equal? (map (lambda (sig) (primitive-behavior-raises (primitive-signature-behavior sig)))
                     (primitive-semantics-signatures (entry 'current-output-port)))
                '(checks-only unknown))
  (check-equal? (primitive-behavior-effects (primitive-signature-behavior (signature 'call-with-values)))
                '((invoke producer) (invoke consumer)))
  (check-false (primitive-signature-result-arity (signature 'call-with-values) 2)))

(test-case "list index literals and dynamically selected procedures have explicit declarations"
  (define declared
    (parse '([binding (core probe)]
             [signatures [([xs list]) -> (values any) [requires (list-index-in-range xs (literal 2))]]]
             [effects (read heap) (invoke-host) (invoke-stored-procedure)])))
  (define sig (car (primitive-semantics-signatures declared)))
  (check-equal? (primitive-signature-requirements sig) '((list-index-in-range xs (literal 2))))
  (check-equal? (primitive-behavior-effects (primitive-signature-behavior sig))
                '((read heap) (invoke-host) (invoke-stored-procedure)))
  (for ([rule '((list-index-in-range xs (literal -1))
                (list-index-in-range (literal 1) xs)
                (vector-index-in-range xs (literal 1)))])
    (check-bad #rx"unbound requirement argument"
               `([binding (core probe)]
                 [signatures [([xs list]) -> (values any) [requires ,rule]]])))
  (check-bad #rx"unknown effect"
             '([binding (core probe)] [signatures [() -> unknown]] [effects (invoke-host some-name)])))

(test-case "mutable-box refines the result without inferring other behavior"
  (check-equal? (primitive-signature-results (signature 'box)) '(values mutable-box))
  (check-equal? (primitive-semantics-arity (entry 'box)) 1)
  (check-equal? (primitive-signature-result-arity (signature 'box) 1) 1)
  (check-equal? (primitive-behavior-raises (primitive-signature-behavior (signature 'box))) 'unknown)
  (check-equal? (primitive-behavior-termination (primitive-signature-behavior (signature 'box))) 'unknown)
  (check-equal? (primitive-behavior-fold (primitive-signature-behavior (signature 'box))) 'never)
  (for ([type '(box mutable-box immutable-box)])
    (define description (parse `([binding (core probe)] [signatures [([x any]) -> (values ,type)]])))
    (define sig (car (primitive-semantics-signatures description)))
    (check-equal? (primitive-signature-results sig) (list 'values type))
    (check-equal? (primitive-signature-behavior sig)
                  (primitive-behavior 'unknown 'unknown 'unknown 'unknown 'never))))

(test-case "immutable-box describes fresh normal returns and leaves resource behavior unknown"
  (define sig (signature 'box-immutable))
  (check-equal? (primitive-signature-results sig) '(values immutable-box))
  (check-equal? (primitive-semantics-arity (entry 'box-immutable)) 1)
  (check-equal? (primitive-signature-result-arity sig 1) 1)
  (check-equal? (primitive-signature-behavior sig)
                (primitive-behavior 'none '(fresh immutable) 'unknown 'unknown 'never)))

(test-case "vector has the exact variadic shape and returns a fresh vector"
  (define sig (signature 'vector))
  (check-equal? (primitive-signature-arguments sig) '())
  (check-equal? (primitive-signature-rest sig) (primitive-argument 'elements 'any))
  (check-false (primitive-signature-last sig))
  (check-equal? (primitive-signature-keywords sig) '())
  (check-equal? (primitive-signature-results sig) '(values mutable-vector))
  (check-equal? (primitive-semantics-arity (entry 'vector)) (arity-at-least 0))
  (for ([n '(0 1 2 3 6)]) (check-equal? (primitive-signature-result-arity sig n) 1))
  (check-equal? (primitive-signature-behavior sig)
                (primitive-behavior 'none '(fresh mutable) 'unknown 'unknown 'never)))

(test-case "zero results, void, arbitrary results, nonreturn, and rest aliases differ"
  (for ([count '(0 1 2 17 1000000)])
    (check-equal? (primitive-signature-result-arity (signature 'values) count) count))
  (for ([results '((values) (values void) (values any any) (values #:rest any)
                           (values any #:rest any) unknown never)]
        [expected (list 0 1 2 (arity-at-least 0) (arity-at-least 1) #f #f)])
    (define description (parse `([binding (core probe)] [signatures [() -> ,results]])))
    (define sig (car (primitive-semantics-signatures description)))
    (check-equal? (primitive-signature-results sig) results)
    (check-equal? (primitive-signature-result-arity sig 0) expected))
  (define description
    (parse '([binding (core probe)]
             [signatures [([f procedure] #:rest [args any] #:last [tail list]) -> (same-values args)]])))
  (define sig (car (primitive-semantics-signatures description)))
  (check-equal? (primitive-signature-arity sig) (arity-at-least 2))
  (check-equal? (primitive-signature-result-arity sig 2) 0)
  (check-equal? (primitive-signature-result-arity sig 5) 3)
  (check-false (primitive-signature-result-arity sig 1)))

(test-case "arity unions normalize adjacent ranges and preserve holes"
  (define description
    (parse '([binding (core probe)]
             [signatures [() -> unknown] [([x any]) -> unknown]
                         [([x any] [y any] #:rest [xs any]) -> unknown]])))
  (check-equal? (primitive-semantics-arity description) (arity-at-least 0))
  (define hole
    (parse '([binding (core probe)]
             [signatures [() -> unknown] [([x any] [y any] #:rest [xs any]) -> unknown]])))
  (check-equal? (primitive-semantics-arity hole) (list 0 (arity-at-least 2))))

(test-case "keyword shapes can distinguish equal positional arities"
  (define description
    (parse '([binding (core probe)]
             [signatures
               [([x any]) -> (values any)]
               [([x any]) -> (values any)
                [keywords [#:mode mode symbol required] [#:key key procedure optional]]
                [effects (invoke key)]]])))
  (check-equal? (primitive-semantics-arity description) 1)
  (define kws (primitive-signature-keywords (cadr (primitive-semantics-signatures description))))
  (check-equal? (map primitive-keyword-keyword kws) '(#:mode #:key))
  (check-equal? (map primitive-keyword-required? kws) '(#t #f))
  (check-bad #rx"overlapping"
    '([binding (core probe)]
      [signatures [([x any]) -> unknown]
                  [([x any]) -> unknown [keywords [#:key key procedure optional]]]])))

(test-case "a supplied lowering interface must also agree with a padded call"
  (define registry
    (struct-copy primitive-semantics-registry default-primitive-semantics-registry
      [lowerings (hasheq 'probe (primitive-lowering-interface 1 '() '())
                         'unknown (primitive-lowering-interface 1 '() '()))]))
  (check-not-exn
   (lambda ()
     (parse-primitive-semantics 'probe '([binding (core probe)] [signatures [() -> unknown]])
                                #:registry registry)))
  (check-exn #rx"lowering arity mismatch"
             (lambda ()
               (parse-primitive-semantics 'probe
                 '([binding (core probe)] [lowering probe] [wasm-call pad-missing]
                   [signatures [() -> unknown] [([v any]) -> unknown]])
                 #:registry registry))))

(test-case "additional registry interfaces are data, never executed by the parser"
  (define registry
    (struct-copy primitive-semantics-registry default-primitive-semantics-registry
      [result-rules '(consumer-results)] [fold-guards '(constant-inputs)]
      [rewrites '(test-rule)]
      [lowerings (hash 'keyword-probe (primitive-lowering-interface 1 '(#:mode) '(#:mode #:key)))]))
  (define description
    (parse-primitive-semantics 'probe
      '([binding (core probe)]
        [signatures [([x any]) -> (result-rule consumer-results)
                     [keywords [#:key key procedure optional] [#:mode mode symbol required]]]]
        [fold (portable host-not #:when constant-inputs)]
        [rewrites test-rule] [lowering keyword-probe])
      #:registry registry))
  (check-false (primitive-signature-result-arity (car (primitive-semantics-signatures description)) 1))
  (check-equal? (primitive-semantics-rewrites description) '(test-rule))
  (check-exn #rx"lowering keyword mismatch"
    (lambda ()
      (parse-primitive-semantics 'probe
        '([binding (core probe)] [signatures [([x any]) -> unknown]] [lowering keyword-probe])
        #:registry registry))))

(test-case "retained literal types, provider paths, and notes are immutable snapshots"
  (define text (string-copy "original"))
  (define description
    (parse `([binding (provider ,text probe)] [notes ,text]
             [signatures [([x (or false (literal ,text))]) -> (values (literal ,text))]])))
  (string-set! text 0 #\X)
  (check-equal? (primitive-semantics-notes description) '("original"))
  (check-equal? (primitive-semantics-binding description) '(provider "original" probe))
  (check-equal? (primitive-signature-results (car (primitive-semantics-signatures description)))
                '(values (literal "original")))
  (check-true (immutable? (car (primitive-semantics-notes description)))))

(test-case "malformed declarations and references are rejected"
  (for ([clauses
         (in-list
          '(([signatures [() -> unknown]])
            ([binding probe] [signatures [() -> unknown]])
            ([binding (core probe)] [signatures])
            ([binding (core probe)] [binding (core other)] [signatures [() -> unknown]])
            ([binding (core probe)] [signatures [() -> unknown]] [purity pure])
            ([binding (core probe)] [signatures [([x missing-type]) -> unknown]])
            ([binding (core probe)] [signatures [([x (or)]) -> unknown]])
            ([binding (core probe)] [signatures [() -> (values missing-type)]])
            ([binding (core probe)] [signatures [() -> (result-rule missing-rule)]])
            ([binding (core probe)] [signatures [([x any] [x any]) -> unknown]])
            ([binding (core probe)] [signatures [(#:last [x any]) -> unknown]])
            ([binding (core probe)] [signatures [(#:rest [xs any] [x any]) -> unknown]])
            ([binding (core probe)] [signatures [(#:rest [xs any]) -> (same-values other)]])
            ([binding (core probe)] [signatures [([x any]) -> (same-values x)]])
            ([binding (core probe)] [signatures [() -> (values #:rest)]])
            ([binding (core probe)] [signatures [() -> unknown [effects none] [effects unknown]]])
            ([binding (core probe)] [signatures [() -> unknown [requires (missing-rule)]]])
            ([binding (core probe)] [signatures [([x vector]) -> unknown [requires (vector-index-in-range x)]]])
            ([binding (core probe)] [signatures [([x vector]) -> unknown [requires (vector-index-in-range x y)]]])
            ([binding (core probe)] [signatures [() -> unknown [effects (invoke missing)]]])
            ([binding (core probe)] [signatures [(#:rest [xs any]) -> unknown [effects (invoke xs)]]])
            ([binding (core probe)] [signatures [() -> unknown]] [effects])
            ([binding (core probe)] [signatures [() -> unknown]] [effects (read nowhere)])
            ([binding (core probe)] [signatures [() -> unknown]] [effects (read heap) (read heap)])
            ([binding (core probe)] [signatures [() -> unknown]] [allocation pure])
            ([binding (core probe)] [signatures [() -> unknown]] [raises never])
            ([binding (core probe)] [signatures [() -> unknown]] [termination sometimes])
            ([binding (core probe)] [signatures [() -> unknown]] [fold (portable unknown)])
            ([binding (core probe)] [signatures [() -> unknown]] [fold (portable wr-signed-fixnum?)])
            ([binding (core probe)] [signatures [() -> unknown]] [fold (portable host-not #:when missing)])
            ([binding (core probe)] [signatures [() -> unknown]] [fold (portable host-not #:cost 2)])
            ([binding (core probe)] [signatures [() -> unknown]] [rewrites unknown])
            ([binding (core probe)] [signatures [() -> unknown]] [lowering unknown-lowering])
            ([binding (core probe)] [signatures [() -> unknown]] [lowering not])
            ([binding (core probe)] [signatures [() -> unknown]] [notes (displayln "not executed")])
            ([binding (core probe)] [signatures [() -> unknown [keywords [#:a a any maybe]]]])
            ([binding (core probe)] [signatures [() -> unknown [keywords [#:a a any required] [#:a b any optional]]]])
            ([binding (core probe)] [signatures [([x any]) -> unknown [keywords [#:a x any optional]]]])))])
    (check-exn #rx"primitive-semantics: probe:" (lambda () (parse clauses)) (format "~s" clauses))))

(test-case "overrides do not conceal invalid common facts"
  (check-bad #rx"unknown effect"
    '([binding (core probe)] [effects (read typo)]
      [signatures [() -> unknown [effects none]]]))
  (check-bad #rx"unbound.*callback"
    '([binding (core probe)] [effects (invoke missing)]
      [signatures [() -> unknown [effects none]]]))
  (check-bad #rx"unknown termination"
    '([binding (core probe)] [termination typo]
      [signatures [() -> unknown [termination guaranteed]]])))

(test-case "contradictory result, predicate, and call-shape information is rejected"
  (for ([results '((values) (values any any) (values boolean) (values (literal 0))
                           (values #:rest any) (same-values xs) unknown never)])
    (check-bad #rx"fresh allocation"
      `([binding (core probe)] [allocation (fresh mutable)]
        [signatures [(#:rest [xs any]) -> ,results]])))
  (for ([sig '([() -> (values boolean)] [([x any]) -> (values any)]
                [([x any]) -> (values boolean boolean)]
                [([x any]) -> (values boolean) [keywords [#:a a any optional]]])])
    (check-bad #rx"predicate requires"
      `([binding (core probe)] [predicate fixnum] [signatures ,sig])))
  (for ([sigs '(([([x number]) -> unknown] [([x string]) -> unknown])
                 ([() -> unknown] [(#:rest [xs any]) -> unknown])
                 ([([x any] #:rest [xs any]) -> unknown] [([x any] [y any]) -> unknown]))])
    (check-bad #rx"overlapping" `([binding (core probe)] [signatures ,@sigs]))))
