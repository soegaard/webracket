#lang racket

(require (only-in "support/primitive-reflection-reference.rkt"
                  enable-primitive-reflection-reference!))
(enable-primitive-reflection-reference!)

(require rackunit file/sha1
         "support/unary-predicate-cases.rkt"
         (only-in "support/primitive-positional-predicate-cases.rkt" positional-predicate-names)
         (only-in "../pkgs/webracket-lib/compiler/private/primitive-arity.rkt"
                  current-primitive-arity-mode)
         (only-in "../pkgs/webracket-lib/compiler/private/primitive-single-result.rkt"
                  current-primitive-single-result-mode)
         (only-in "../pkgs/webracket-lib/compiler/private/primitive-result-count.rkt"
                  current-primitive-result-count-mode)
         "../pkgs/webracket-lib/compiler/private/primitive-discard.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-semantics.rkt"
         (prefix-in compiler: (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                                      discardable-primitive-call? discardable-primitive-call?/legacy
                                      primitive-arity primitive-arity/legacy primitive-arity-accepts?
                                      single-valued-primitive? single-valued-primitive?/legacy
                                      simplify-primitive-identifier reset-ffi-primitives reset-counter!
                                      parse unexpand simplify-LFE unparse-all unparse-LFE unparse-LFE2+
                                      flatten-topbegin infer-names convert-quotations explicit-begin explicit-case-lambda
                                      α-rename/prepare α-rename/finish uncover-assigned! lower-letrec-values
                                      current-assigned-analysis datum:unsafe-undefined))
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-letrec-strategy current-ffi-foreigns current-provider-owned-primitive-aliases
                  current-debug-allocations? current-debug-procedures?)
         (only-in "../pkgs/webracket-lib/compiler/private/structs.rkt" foreign variable)
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand))

(module foreign-provider racket/base
  (provide not-id fixnum-id pair-id)
  ;; not : any/c -> symbol?
  ;;   Supply a different same-spelled binding for ownership checks.
  (define (not value) 'foreign)
  (define not-id #'not)
  ;; fixnum? : any/c -> symbol?
  ;;   Supply a second foreign binding with the spelling of a core predicate.
  (define (fixnum? value) 'foreign)
  (define fixnum-id #'fixnum?)
  ;; pair? : any/c -> any
  ;;   Return two results from a same-spelled, unrelated binding.
  (define (pair? value) (values value value))
  (define pair-id #'pair?))
(require (submod "." foreign-provider)
         (only-in racket/base [not renamed-not] [fixnum? renamed-fixnum?] [mpair? renamed-mpair?])
         (prefix-in unary: racket/base))

;; simplified : syntax? symbol? -> datum?
;;   Observe simplified output using one deletion policy and stable source bindings.
(define (simplified source mode)
  (parameterize ([current-primitive-discard-mode mode])
    (compiler:unparse-all
     (compiler:unparse-LFE (compiler:simplify-LFE (compiler:parse (compiler:unexpand (topexpand source))))))))

;; lowered : syntax? symbol? symbol? boolean? -> string?
;;   Compare recursive lowering with normal prerequisite passes and stable counters.
(define (lowered source mode strategy simplify?)
  ;; normalize-placeholder : datum? -> datum?
  ;;   Give the uninterned initialization sentinel a stable printed form.
  (define (normalize-placeholder data)
    (cond
      [(eq? data compiler:datum:unsafe-undefined) '#:unsafe-undefined]
      [(pair? data) (cons (normalize-placeholder (car data)) (normalize-placeholder (cdr data)))]
      [else data]))
  (parameterize ([current-primitive-discard-mode mode] [current-letrec-strategy strategy])
    (compiler:reset-counter!)
    (define parsed (compiler:parse (compiler:unexpand (topexpand source))))
    (define input  (if simplify? (compiler:simplify-LFE parsed) parsed))
    (define named  (compiler:infer-names (compiler:flatten-topbegin input)))
    (define ecl    (compiler:explicit-case-lambda (compiler:explicit-begin (compiler:convert-quotations named))))
    (define-values (prepared environment) (compiler:α-rename/prepare ecl))
    (define renamed (compiler:α-rename/finish prepared environment))
    (define lowered
      (parameterize ([compiler:current-assigned-analysis (compiler:uncover-assigned! renamed)])
        (compiler:lower-letrec-values renamed)))
    ;; Generated identifiers can be uninterned. Compare stable printed IR across
    ;; independent runs instead of comparing those fresh symbol objects.
    (~s (normalize-placeholder (compiler:unparse-all (compiler:unparse-LFE2+ lowered))))))

;; unary-simplified : syntax? symbol? -> datum?
;;   Compare all three decisions while running the production simplifier.
(define (unary-simplified source mode)
  (parameterize ([current-primitive-arity-mode mode]
                 [current-primitive-single-result-mode mode])
    (compiler:reset-counter!)
    (simplified source mode)))

(test-case "unary predicate simplification agrees for safe and retained calls"
  (define baseline (open-output-bytes))
  ;; contexts : symbol? -> list?
  ;;   Exercise one-result uses, dead calls, and operands that must still run.
  (define (contexts name)
    (define rename (unary-predicate-alias name))
    `((lambda (x) (let ([unused (,name x)]) 42))
      (lambda (x) (let ([result (,name x)]) result))
      (lambda (x) (begin0 42 (,name x)))
      (lambda (x) (let ([unused (,name (begin (display x) #f))]) 42))
      (lambda (produce) (let ([unused (,name (produce))]) 42))
      (lambda (x) (let ([unused (,name (values x x))]) 42))
      (lambda (x) (let ([unused (,name)]) 42))
      (lambda (,name) (let ([unused (,name #f)]) 42))
      (lambda (x) (let ([unused (,rename x)]) 42))))
  (for* ([name (in-list unary-predicate-names)] [debug? '(#f #t)])
    (parameterize ([current-debug-allocations? debug?] [current-debug-procedures? debug?])
      (for ([expression (in-list (contexts name))] [index (in-naturals)])
        (define source (datum->syntax #'here expression))
        (define previous (unary-simplified source 'legacy))
        (when (zero? index)
          (check-equal? previous (unary-simplified #'(lambda (x) 42) 'legacy) (~s expression)))
        (write previous baseline)
        (newline baseline)
        (for ([mode '(compare metadata)])
          (check-equal? (unary-simplified source mode) previous (~s (list expression debug? mode)))))))
  (printf "unary predicate simplifier: ~a contexts in both debug settings, legacy SHA-1 ~a\n"
          (* 9 (length unary-predicate-names))
          (sha1 (open-input-bytes (get-output-bytes baseline)))))

(test-case "unary predicate recursive pruning agrees in all three strategies"
  (define removable
    (for/list ([name (in-list unary-predicate-names)])
      `(letrec ([unused (,name #f)]) 42)))
  (define retained
    '((letrec-values ([() (pair? #f)]) 42)
      (letrec-values ([(x y) (pair? #f)]) 42)
      (letrec ([unused (pair? later)] [later 7]) 42)
      (letrec ([unused (pair? unused)]) 42)
      (letrec ([unused (pair? (values))]) 42)
      (letrec ([unused (pair? (values 1 2))]) 42)
      (letrec ([unused (pair? (begin (display 'operand) #f))]) 42)))
  (define baseline (open-output-bytes))
  (for* ([expression (in-list (append removable retained))]
         [strategy '(basic waddell scc)]
         [simplify? '(#f #t)])
    (define source (datum->syntax #'here expression))
    (define previous
      (parameterize ([current-primitive-arity-mode 'legacy]
                     [current-primitive-single-result-mode 'legacy])
        (lowered source 'legacy strategy simplify?)))
    (when (and (eq? strategy 'scc) (not simplify?))
      (if (memq expression removable)
          (check-equal? previous "(topbegin (quote 42))" (~s expression))
          (check-true (string-contains? previous "pair?") (~s expression))))
    (writeln previous baseline)
    (for ([mode '(compare metadata)])
      (parameterize ([current-primitive-arity-mode mode]
                     [current-primitive-single-result-mode mode])
        (check-equal? (lowered source mode strategy simplify?) previous
                      (~s (list expression strategy simplify? mode))))))
  (printf "unary predicate recursive pruning: ~a removable and ~a retained contexts across three strategies, legacy SHA-1 ~a\n"
          (length removable) (length retained) (sha1 (open-input-bytes (get-output-bytes baseline)))))

(test-case "metadata permission agrees with the existing whitelist before adoption"
  (for ([argc '(0 1 2 3 4 8 1000)])
    (define previous (compiler:discardable-primitive-call?/legacy 'not argc))
    (check-equal? previous (= argc 1))
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-discard-mode mode])
        (check-equal? (compiler:discardable-primitive-call? 'not argc) previous)
        (check-equal? (primitive-discard-ref '(core not) argc (lambda () previous)) previous))))
  (printf "not discard agreement: arities 0, 1, 2, 3, 4, 8 and 1000\n"))

(test-case "only the reviewed unary declarations are projected"
  (define projection (make-primitive-discard-table primitive-semantics-table))
  (check-equal? (hash-count projection) 40)
  (check-equal? projection
                (for/hash ([name (in-list (append '(not fixnum?) unary-predicate-names positional-predicate-names))])
                  (values (list 'core name) 1)))
  (check-true (immutable? projection))
  (for ([key '((core not) (core fixnum?) (core pair?))])
    (check-exn #rx"missing approved declaration"
               (lambda () (make-primitive-discard-table (hash-remove primitive-semantics-table key))))
    (define entry (primitive-semantics-ref primitive-semantics-table key))
    (define stripped
      (struct-copy primitive-semantics entry
        [predicate 'unknown] [rewrites '()] [lowering 'unknown] [notes '()]
        [signatures
         (for/list ([signature (in-list (primitive-semantics-signatures entry))])
           (struct-copy primitive-signature signature
             [results '(values any)]
             [behavior (struct-copy primitive-behavior (primitive-signature-behavior signature) [fold 'never])]))]))
    (check-equal? (make-primitive-discard-table (hash-set primitive-semantics-table key stripped)) projection)))

(test-case "missing safety facts, remaining checks and unknown result counts deny deletion"
  (for ([key '((core not) (core fixnum?) (core pair?))])
    (define entry     (primitive-semantics-ref primitive-semantics-table key))
    (define signature (car (primitive-semantics-signatures entry)))
    (define behavior  (primitive-signature-behavior signature))
    (define changed-signatures
      (append
       (for/list ([changed
                   (list (struct-copy primitive-behavior behavior [effects 'unknown])
                         (struct-copy primitive-behavior behavior [effects '((read heap))])
                         (struct-copy primitive-behavior behavior [effects '((write parameters))])
                         (struct-copy primitive-behavior behavior [effects '((invoke x))])
                         (struct-copy primitive-behavior behavior [allocation 'unknown])
                         (struct-copy primitive-behavior behavior [allocation '(fresh mutable)])
                         (struct-copy primitive-behavior behavior [raises 'unknown])
                         (struct-copy primitive-behavior behavior [raises 'may])
                         (struct-copy primitive-behavior behavior [termination 'unknown])
                         (struct-copy primitive-behavior behavior [termination 'may-diverge]))])
         (struct-copy primitive-signature signature [behavior changed]))
       (list (struct-copy primitive-signature signature [arguments '()])
             (struct-copy primitive-signature signature [arguments (list (primitive-argument 'x 'boolean))])
             (struct-copy primitive-signature signature [rest (primitive-argument 'xs 'any)])
             (struct-copy primitive-signature signature [last (primitive-argument 'tail 'any)])
             (struct-copy primitive-signature signature [keywords (list (primitive-keyword '#:x (primitive-argument 'key 'any) #f))])
             (struct-copy primitive-signature signature [requirements '((future-check x))]))
       (for/list ([results '(unknown never (values) (values any any) (values #:rest any))])
         (struct-copy primitive-signature signature [results results]))))
    (for ([changed (in-list changed-signatures)])
      (define projection
        (make-primitive-discard-table
         (hash-set primitive-semantics-table key
                   (struct-copy primitive-semantics entry [signatures (list changed)]))))
      (check-false (hash-ref projection key))
      (parameterize ([current-primitive-discard-mode 'metadata])
        (check-false (primitive-discard-ref key 1 (lambda () (error 'legacy "unexpected fallback"))
                                           #:arities projection)))
      (parameterize ([current-primitive-discard-mode 'compare])
        (check-exn #rx"permission disagreement"
                   (lambda () (primitive-discard-ref key 1 (lambda () #t) #:arities projection)))))
    (define mixed (struct-copy primitive-semantics entry [signatures (list signature (car changed-signatures))]))
    (check-false (hash-ref (make-primitive-discard-table (hash-set primitive-semantics-table key mixed)) key))))

(test-case "comparison rejects both directions; other primitives retain legacy decisions"
  (parameterize ([current-primitive-discard-mode 'compare])
    (check-exn #rx"permission disagreement"
               (lambda () (primitive-discard-ref '(core not) 1 (lambda () #f))))
    (check-exn #rx"permission disagreement"
               (lambda () (primitive-discard-ref '(core not) 0 (lambda () #t)))))
  (for* ([mode '(legacy compare metadata)] [name '(vector-ref box values void procedure? eq? call-with-values)]
         [argc '(0 1 2 3)])
    (define previous (compiler:discardable-primitive-call?/legacy name argc))
    (define calls 0)
    (parameterize ([current-primitive-discard-mode mode])
      (check-equal? (compiler:discardable-primitive-call? name argc) previous)
      (check-equal? (primitive-discard-ref (list 'core name) argc (lambda () (set! calls (add1 calls)) previous)) previous)
      (check-equal? calls 1)))
  (parameterize ([current-primitive-discard-mode 'metadata])
    (check-true (primitive-discard-ref '(core not) 1 (lambda () (error 'legacy "unexpected whitelist lookup")))))
  (check-exn exn:fail:contract? (lambda () (current-primitive-discard-mode 'typo))))

(test-case "the seventeen unary predicates migrate all 51 decisions with exact agreement"
  (check-equal? (length unary-predicate-names) 17)
  (for ([name (in-list unary-predicate-names)])
    (define id (datum->syntax #'here (unary-predicate-alias name)))
    (define key (list 'core name))
    (check-equal? (primitive-discard-binding-key id compiler:simplify-primitive-identifier) key)
    (check-equal? (compiler:primitive-arity/legacy name) 1)
    (check-true (compiler:single-valued-primitive?/legacy name))
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-arity-mode mode]
                     [current-primitive-single-result-mode mode]
                     [current-primitive-discard-mode mode])
        (check-equal? (compiler:primitive-arity name) 1)
        (check-equal? (compiler:primitive-arity id) 1)
        (check-true (compiler:single-valued-primitive? name))
        (check-true (compiler:single-valued-primitive? (variable id)))
        (for ([argc '(0 1 2 3 6 8 1000)])
          (define expected (compiler:discardable-primitive-call?/legacy name argc))
          (check-equal? expected (= argc 1))
          (check-equal? (compiler:primitive-arity-accepts? name argc) expected)
          (check-equal? (compiler:discardable-primitive-call? id argc) expected)
          (check-equal? (compiler:discardable-primitive-call? name argc) expected))))
    (parameterize ([current-primitive-discard-mode 'metadata])
      (check-true (primitive-discard-ref key 1 (lambda () (error 'legacy "unexpected fallback"))))
      (check-false (primitive-discard-ref key 2 (lambda () (error 'legacy "unexpected fallback")))))
    (printf "unary predicate ~a: arity 1, one normal result, discard only at arity 1\n" name)))

(test-case "unary predicate proofs follow core identity through all three queries"
  (define lexical (let ([pair? values]) (quote-syntax pair? #:local)))
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-arity-mode mode]
                   [current-primitive-single-result-mode mode]
                   [current-primitive-discard-mode mode])
      (for ([id (list lexical pair-id (datum->syntax #f 'pair?))])
        (check-false (compiler:primitive-arity id))
        (check-false (compiler:single-valued-primitive? id))
        (check-false (compiler:discardable-primitive-call? id 1)))
      (parameterize ([current-provider-owned-primitive-aliases (seteq 'pair?)])
        (check-false (compiler:primitive-arity #'unary:pair?))
        (check-false (compiler:single-valued-primitive? #'unary:pair?))
        (check-false (compiler:discardable-primitive-call? #'unary:pair? 1)))
      (check-equal? (compiler:primitive-arity 'pair?) 1)
      (dynamic-wind
        void
        (lambda ()
          (parameterize ([current-ffi-foreigns (list (foreign 'pair? "probe" "foreignPair" '(value value) '(value)))])
            (compiler:reset-ffi-primitives)
            (check-equal? (compiler:primitive-arity 'pair?) 2)
            (check-false (compiler:primitive-arity #'unary:pair?))
            (check-false (compiler:single-valued-primitive? 'pair?))
            (check-false (compiler:discardable-primitive-call? 'pair? 1))))
        compiler:reset-ffi-primitives)
      (check-equal? (compiler:primitive-arity 'pair?) 1)
      (check-true (compiler:single-valued-primitive? 'pair?))
      (check-true (compiler:discardable-primitive-call? 'pair? 1)))))

(test-case "renaming retains ownership; lexical, foreign, unbound, provider and FFI names cannot claim it"
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-discard-mode mode])
      (check-equal? (primitive-discard-binding-key #'renamed-not compiler:simplify-primitive-identifier) '(core not))
      (check-true (compiler:discardable-primitive-call? #'renamed-not 1))
      (check-true (compiler:discardable-primitive-call? (variable #'renamed-not) 1))
      (define lexical (let ([not (lambda (x) 'local)]) (quote-syntax not #:local)))
      (for ([id (list lexical not-id (datum->syntax #f 'not))])
        (check-false (primitive-discard-binding-key id compiler:simplify-primitive-identifier))
        (check-false (compiler:discardable-primitive-call? id 1))
        (check-false (compiler:discardable-primitive-call? (variable id) 1)))
      (parameterize ([current-provider-owned-primitive-aliases (seteq 'not)])
        (check-false (compiler:discardable-primitive-call? 'not 1))
        (check-false (compiler:discardable-primitive-call? #'renamed-not 1)))
      (dynamic-wind
        void
        (lambda ()
          (parameterize ([current-ffi-foreigns (list (foreign 'not "probe" "foreignNot" '(value) '(value)))])
            (compiler:reset-ffi-primitives)
            (check-false (compiler:discardable-primitive-call? 'not 1))
            (check-false (compiler:discardable-primitive-call? #'renamed-not 1))))
        compiler:reset-ffi-primitives)
      (check-true (compiler:discardable-primitive-call? 'not 1)))))

(test-case "simplifier removes the same unused calls and preserves unsafe operand evaluation"
  (define removable
    (list #'(lambda (x) (list (begin (not x) 42)))
          #'(lambda (x) (let ([unused (not x)]) 42))
          #'(lambda (x) (begin0 42 (not x)))
          #'(lambda (x) (not x) 42)
          #'(lambda (x) (list (begin (not (not x)) 42)))))
  (define retained
    (list #'(lambda (f) (list (begin (not (f)) 42)))
          #'(lambda (v) (let ([unused (not (vector-ref v 0))]) 42))
          #'(lambda (x) (list (begin (not (begin (display x) #f)) 42)))
          #'(lambda (x) (let ([unused (not (values))]) 42))
          #'(lambda (x) (let ([unused (not (values #f #t))]) 42))
          #'(lambda (x) (list (begin (not) 42))) #'(lambda (x) (list (begin (not x x) 42)))
          #'(lambda (not) (not #f) 42)
          #'(letrec ([x (begin (not x) 1)]) 42)
          #'(lambda (x) (renamed-not x) 42)))
  (for* ([source (in-list (append removable retained))] [debug? '(#f #t)])
    (parameterize ([current-debug-allocations? debug?] [current-debug-procedures? debug?])
      (define previous (simplified source 'legacy))
      (for ([mode '(compare metadata)])
        (check-equal? (simplified source mode) previous (~s (syntax->datum source))))))
  (for ([source (in-list removable)])
    (printf "not discard simplifier baseline: ~s -> ~s\n" (syntax->datum source) (simplified source 'legacy))
    (check-false (member 'not (flatten (simplified source 'metadata))) (~s (syntax->datum source))))
  (for ([source (in-list (take retained 8))])
    (check-not-false (member 'not (flatten (simplified source 'metadata))) (~s (syntax->datum source))))
  (printf "not discard simplifier: ~a removable and ~a retained contexts agree in both debug settings\n"
          (length removable) (length retained)))

(test-case "recursive pruning agrees in all strategies and retains value-count and readiness checks"
  (define sources
    (list #'(letrec ([unused (not #f)]) 42)
          #'(lambda (x) (letrec ([unused (not x)]) 42))
          #'(letrec-values ([() (not #f)]) 42)
          #'(letrec-values ([(a b) (not #f)]) 42)
          #'(letrec ([unused (not later)] [later 7]) 42)
          #'(letrec ([unused (not (values))]) 42)
          #'(letrec ([unused (not (values 1 2))]) 42)
          #'(lambda (f) (letrec ([unused (not (f))]) 42))
          #'(letrec ([x (begin (not x) 1)]) 42)))
  (for* ([source (in-list sources)] [strategy '(basic waddell scc)] [simplify? '(#f #t)])
    (define previous (lowered source 'legacy strategy simplify?))
    (for ([mode '(compare metadata)])
      (check-equal? (lowered source mode strategy simplify?) previous
                    (~s (list (syntax->datum source) strategy simplify?)))))
  (check-equal? (lowered (car sources) 'metadata 'scc #f) "(topbegin (quote 42))")
  (printf "not discard recursive lowering: ~a contexts agree in basic, waddell and scc modes, with simplification off/on\n"
          (length sources)))

(test-case "unused fixnum predicate repros are retained by the original whitelist"
  (define ordinary #'(lambda (x) (let ([unused (fixnum? x)]) 42)))
  ;; Simplification is disabled below, so this call cannot be constant-folded.
  ;; A lambda parameter remains conservatively unproven by the readiness check
  ;; in recursive pruning, for not as well as fixnum?. Keep that behavior.
  (define recursive #'(letrec ([unused (fixnum? 17)]) 42))
  (check-false (compiler:discardable-primitive-call?/legacy 'fixnum? 1))
  (define previous (simplified ordinary 'legacy))
  (check-not-false (member 'fixnum? (flatten previous)))
  (printf "unused fixnum? ordinary baseline: ~s -> ~s\n" (syntax->datum ordinary) previous)
  (check-equal? (simplified ordinary 'compare) previous)
  (check-equal? (simplified ordinary 'metadata) (simplified #'(lambda (x) 42) 'legacy))
  (for ([strategy '(basic waddell scc)])
    (define before (lowered recursive 'legacy strategy #f))
    (check-true (string-contains? before "fixnum?"))
    (check-equal? (lowered recursive 'compare strategy #f) before)
    (define after (lowered recursive 'metadata strategy #f))
    (when (eq? strategy 'scc)
      (check-false (string-contains? after "fixnum?")))
    (printf "unused fixnum? recursive metadata (~a): ~a\n" strategy after)
    (printf "unused fixnum? recursive baseline (~a): ~a\n" strategy before)))

(test-case "fixnum? comparison permits only the reviewed unary false-to-true change"
  (for ([argc '(0 1 2 3 4 8 1000)])
    (check-false (compiler:discardable-primitive-call?/legacy 'fixnum? argc))
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-discard-mode mode])
        (check-equal? (compiler:discardable-primitive-call? 'fixnum? argc)
                      (and (eq? mode 'metadata) (= argc 1))))))
  (parameterize ([current-primitive-discard-mode 'compare])
    (check-false (primitive-discard-ref '(core fixnum?) 1 (lambda () #f)))
    (check-exn #rx"permission disagreement"
               (lambda () (primitive-discard-ref '(core fixnum?) 0 (lambda () #t))))
    (check-exn #rx"permission disagreement"
               (lambda () (primitive-discard-ref '(core fixnum?) 2 (lambda () #f)
                                                  #:arities (hash '(core fixnum?) 2))))
    (check-exn #rx"permission disagreement"
               (lambda () (primitive-discard-ref '(core fixnum?) 1 (lambda () #t)
                                                  #:arities (hash '(core fixnum?) #f)))))
  (parameterize ([current-primitive-discard-mode 'metadata])
    (check-true (primitive-discard-ref '(core fixnum?) 1 (lambda () (error 'legacy "unexpected fallback")))))
  (printf "fixnum? discard comparison: only the unary false-to-true refinement is allowed\n"))

(test-case "positional predicate discard permission requires the exact unary arity"
  (for* ([name (in-list positional-predicate-names)] [argc '(0 1 2 6)])
    (define key (list 'core name))
    (check-false (compiler:discardable-primitive-call?/legacy name argc))
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-discard-mode mode])
        (define expected (and (eq? mode 'metadata) (= argc 1)))
        (check-equal? (primitive-discard-ref key argc (lambda () #f)) expected)
        (check-equal? (compiler:discardable-primitive-call? name argc) expected))))
  (parameterize ([current-primitive-discard-mode 'compare])
    (check-exn #rx"permission disagreement"
               (lambda () (primitive-discard-ref '(core mpair?) 2 (lambda () #f)
                                                  #:arities (hash '(core mpair?) 2))))
    (check-exn #rx"permission disagreement"
               (lambda () (primitive-discard-ref '(core mpair?) 1 (lambda () #t)
                                                  #:arities (hash '(core mpair?) #f)))))
  (parameterize ([current-primitive-discard-mode 'metadata])
    (check-true (compiler:discardable-primitive-call? #'renamed-mpair? 1))
    (parameterize ([current-provider-owned-primitive-aliases (seteq 'mpair?)])
      (check-false (compiler:discardable-primitive-call? #'renamed-mpair? 1)))
    (dynamic-wind
      void
      (lambda ()
        (parameterize ([current-ffi-foreigns (list (foreign 'mpair? "probe" "foreignPair" '(value) '(value value)))])
          (compiler:reset-ffi-primitives)
          (check-false (compiler:discardable-primitive-call? #'renamed-mpair? 1))))
      compiler:reset-ffi-primitives)))

(test-case "mpair? simplification removes only safe unused calls"
  (define source #'(lambda (x) (if x (begin (mpair? x) 'done) 'other)))
  (define before (simplified source 'legacy))
  (define after (simplified source 'metadata))
  (check-equal? before '(#%expression (λ (x) (if x (begin (mpair? x) (quote done)) (quote other)))))
  (check-equal? (simplified source 'compare) before)
  (check-equal? after '(#%expression (λ (x) (if x (quote done) (quote other)))))
  (printf "unused mpair? legacy ~s, metadata ~s\n" before after)
  (for ([source (in-list (list #'(lambda (x) (let ([unused (mpair? x)]) 'done))
                               #'(lambda (x) (mpair? x) 'done)))])
    (define previous (simplified source 'legacy))
    (check-not-false (memq 'mpair? (flatten previous)))
    (check-equal? (simplified source 'compare) previous)
    (check-equal? (simplified source 'metadata) '(#%expression (λ (x) (quote done)))))
  (for ([source (in-list (list #'(lambda (x) (if x (begin (mpair? (begin (display x) x)) 'done) 'other))
                               #'(lambda (x) (if x (begin (mpair? (values)) 'done) 'other))
                               #'(lambda (x) (if x (begin (mpair? (values 1 2)) 'done) 'other))
                               #'(lambda (x) (if x (begin (mpair? x x) 'done) 'other))
                               #'(lambda (mpair? x) (if x (begin (mpair? x) 'done) 'other))
                               #'(lambda (b) (if b (begin (box-cas! b #f 'new) 'done) 'other))))])
    (define previous (simplified source 'legacy))
    (check-equal? (simplified source 'compare) previous)
    (check-equal? (simplified source 'metadata) previous)))

(test-case "discarding a let body prefix can make its initializer unused"
  (for ([source (in-list
                 (list #'(lambda (x) (let-values () (mpair? x) 'done))
                       #'(lambda (x)
                           (let ([temporary (mpair? x)])
                             (mpair? temporary)
                             'done))))]
        [expected-calls '(1 2)])
    (define before (simplified source 'legacy))
    (check-equal? (count (lambda (item) (eq? item 'mpair?)) (flatten before)) expected-calls)
    (check-equal? (simplified source 'compare) before)
    (check-equal? (simplified source 'metadata) '(#%expression (λ (x) (quote done))))))

(test-case "SCC prunes safe unused mpair? bindings after checking result count and readiness"
  (define safe #'(letrec-values ([(unused) (mpair? #f)]) 'done))
  (define retained
    (list #'(letrec-values ([() (mpair? #f)]) 'done)
          #'(letrec-values ([(first second) (mpair? #f)]) 'done)
          #'(letrec-values ([(unused) (mpair? later)] [(later) 'other]) 'done)
          #'(letrec-values ([(unused) (mpair? (values))]) 'done)
          #'(letrec-values ([(unused) (mpair? (values 1 2))]) 'done)))
  (for ([strategy '(basic waddell scc)])
    (define before (parameterize ([current-primitive-result-count-mode 'legacy])
                     (lowered safe 'legacy strategy #f)))
    (check-true (string-contains? before "mpair?"))
    (parameterize ([current-primitive-result-count-mode 'compare])
      (check-equal? (lowered safe 'compare strategy #f) before))
    (parameterize ([current-primitive-result-count-mode 'metadata])
      (define after (lowered safe 'metadata strategy #f))
      (check-equal? after (if (eq? strategy 'scc) "(topbegin (quote done))" before))
      (when (eq? strategy 'scc) (printf "unused mpair? SCC legacy ~a, metadata ~a\n" before after)))
    (for ([source (in-list retained)])
      (define previous (parameterize ([current-primitive-result-count-mode 'legacy])
                         (lowered source 'legacy strategy #f)))
      (for ([mode '(compare metadata)])
        (parameterize ([current-primitive-result-count-mode mode])
          (check-equal? (lowered source mode strategy #f) previous))))))

(test-case "fixnum? ownership excludes shadows, providers and FFI overrides"
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-discard-mode mode])
      (define approved? (eq? mode 'metadata))
      (check-equal? (primitive-discard-binding-key #'renamed-fixnum? compiler:simplify-primitive-identifier)
                    '(core fixnum?))
      (check-equal? (compiler:discardable-primitive-call? #'renamed-fixnum? 1) approved?)
      (check-equal? (compiler:discardable-primitive-call? (variable #'renamed-fixnum?) 1) approved?)
      (define lexical (let ([fixnum? (lambda (x) 'local)]) (quote-syntax fixnum? #:local)))
      (for ([id (list lexical fixnum-id (datum->syntax #f 'fixnum?))])
        (check-false (primitive-discard-binding-key id compiler:simplify-primitive-identifier))
        (check-false (compiler:discardable-primitive-call? id 1))
        (check-false (compiler:discardable-primitive-call? (variable id) 1)))
      (parameterize ([current-provider-owned-primitive-aliases (seteq 'fixnum?)])
        (check-false (compiler:discardable-primitive-call? 'fixnum? 1))
        (check-false (compiler:discardable-primitive-call? #'renamed-fixnum? 1)))
      (dynamic-wind
        void
        (lambda ()
          (parameterize ([current-ffi-foreigns (list (foreign 'fixnum? "probe" "foreignFixnum" '(value) '(value)))])
            (compiler:reset-ffi-primitives)
            (check-false (compiler:discardable-primitive-call? 'fixnum? 1))
            (check-false (compiler:discardable-primitive-call? #'renamed-fixnum? 1))))
        compiler:reset-ffi-primitives)
      (check-equal? (compiler:discardable-primitive-call? 'fixnum? 1) approved?))))

(test-case "fixnum? deletion removes safe calls and retains operand and value-count checks"
  (define removable
    (list #'(lambda (x) (list (begin (fixnum? x) 42)))
          #'(lambda (x) (let ([unused (fixnum? x)]) 42))
          #'(lambda (x) (begin0 42 (fixnum? x)))
          #'(lambda (x) (fixnum? x) 42)
          #'(lambda (x) (begin (fixnum? x) 42))
          #'(lambda (x) (list (begin (fixnum? (fixnum? x)) 42)))))
  (define retained
    (list #'(lambda (f) (list (begin (fixnum? (f)) 42)))
          #'(lambda (v) (let ([unused (fixnum? (vector-ref v 0))]) 42))
          #'(lambda (x) (list (begin (fixnum? (begin (display x) #f)) 42)))
          #'(lambda (x) (let ([unused (fixnum? (values))]) 42))
          #'(lambda (x) (let ([unused (fixnum? (values #f #t))]) 42))
          #'(lambda (x) (list (begin (fixnum?) 42)))
          #'(lambda (x) (list (begin (fixnum? x x) 42)))
          #'(lambda (fixnum?) (fixnum? #f) 42)
          #'(letrec ([x (begin (fixnum? x) 1)]) 42)))
  (for* ([source (in-list (append removable retained))] [debug? '(#f #t)])
    (parameterize ([current-debug-allocations? debug?] [current-debug-procedures? debug?])
      (define before (simplified source 'legacy))
      (define after (simplified source 'metadata))
      (check-equal? (simplified source 'compare) before)
      (cond
        [(memq source removable)
         (check-not-false (member 'fixnum? (flatten before)))
         (check-false (member 'fixnum? (flatten after)))
         (unless debug? (printf "fixnum? discard simplifier: ~s -> ~s\n" before after))]
        [else (check-equal? after before (~s (syntax->datum source)))])))
  (define recursive-retained
    (list #'(lambda (x) (letrec ([unused (fixnum? x)]) 42))
          #'(lambda (x) (letrec-values ([() (fixnum? x)]) 42))
          #'(lambda (x) (letrec-values ([(a b) (fixnum? x)]) 42))
          #'(letrec ([unused (fixnum? later)] [later 7]) 42)
          #'(letrec ([unused (fixnum? (values))]) 42)
          #'(letrec ([unused (fixnum? (values 1 2))]) 42)
          #'(lambda (f) (letrec ([unused (fixnum? (f))]) 42))
          #'(letrec ([x (begin (fixnum? x) 1)]) 42)))
  (for* ([source (in-list recursive-retained)] [strategy '(basic waddell scc)] [simplify? '(#f #t)])
    (define before (lowered source 'legacy strategy simplify?))
    (for ([mode '(compare metadata)])
      (check-equal? (lowered source mode strategy simplify?) before
                    (~s (list (syntax->datum source) strategy simplify?)))))
  (printf "fixnum? discard: 4 removal and 10 retention contexts, plus 8 recursive retention contexts\n"))
