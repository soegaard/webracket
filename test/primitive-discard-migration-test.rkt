#lang racket

(require rackunit
         "../pkgs/webracket-lib/compiler/private/primitive-discard.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-semantics.rkt"
         (prefix-in compiler: (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                                      discardable-primitive-call? discardable-primitive-call?/legacy
                                      simplify-primitive-identifier reset-ffi-primitives reset-counter!
                                      parse unexpand simplify-LFE unparse-all unparse-LFE unparse-LFE2+
                                      flatten-topbegin infer-names convert-quotations explicit-begin explicit-case-lambda
                                      α-rename/prepare α-rename/finish uncover-assigned! lower-letrec-values
                                      current-assigned-analysis))
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-letrec-strategy current-ffi-foreigns current-provider-owned-primitive-aliases
                  current-debug-allocations? current-debug-procedures?)
         (only-in "../pkgs/webracket-lib/compiler/private/structs.rkt" foreign variable)
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand))

(module foreign-provider racket/base
  (provide not-id)
  ;; not : any/c -> symbol?
  ;;   Supply a different same-spelled binding for ownership checks.
  (define (not value) 'foreign)
  (define not-id #'not))
(require (submod "." foreign-provider) (only-in racket/base [not renamed-not]))

;; simplified : syntax? symbol? -> datum?
;;   Observe simplified output using one deletion policy and stable source bindings.
(define (simplified source mode)
  (parameterize ([current-primitive-discard-mode mode])
    (compiler:unparse-all
     (compiler:unparse-LFE (compiler:simplify-LFE (compiler:parse (compiler:unexpand (topexpand source))))))))

;; lowered : syntax? symbol? symbol? boolean? -> string?
;;   Compare recursive lowering with normal prerequisite passes and stable counters.
(define (lowered source mode strategy simplify?)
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
    (~s (compiler:unparse-all (compiler:unparse-LFE2+ lowered)))))

(test-case "metadata permission agrees with the existing whitelist before adoption"
  (for ([argc '(0 1 2 3 4 8 1000)])
    (define previous (compiler:discardable-primitive-call?/legacy 'not argc))
    (check-equal? previous (= argc 1))
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-discard-mode mode])
        (check-equal? (compiler:discardable-primitive-call? 'not argc) previous)
        (check-equal? (primitive-discard-ref '(core not) argc (lambda () previous)) previous))))
  (printf "not discard agreement: arities 0, 1, 2, 3, 4, 8 and 1000\n"))

(test-case "only the reviewed not declaration is projected"
  (define projection (make-primitive-discard-table primitive-semantics-table))
  (check-equal? projection (hash '(core not) 1))
  (check-true (immutable? projection))
  (check-exn #rx"missing approved declaration"
             (lambda () (make-primitive-discard-table (hash-remove primitive-semantics-table '(core not)))))
  (define entry (primitive-semantics-ref primitive-semantics-table '(core not)))
  (define stripped
    (struct-copy primitive-semantics entry
      [predicate 'unknown] [rewrites '()] [lowering 'unknown] [notes '()]
      [signatures
       (for/list ([signature (in-list (primitive-semantics-signatures entry))])
         (struct-copy primitive-signature signature
           [results '(values any)]
           [behavior (struct-copy primitive-behavior (primitive-signature-behavior signature) [fold 'never])]))]))
  (check-equal? (make-primitive-discard-table (hash-set primitive-semantics-table '(core not) stripped)) projection))

(test-case "missing safety facts, remaining checks and unknown result counts deny deletion"
  (define entry     (primitive-semantics-ref primitive-semantics-table '(core not)))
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
       (hash-set primitive-semantics-table '(core not)
                 (struct-copy primitive-semantics entry [signatures (list changed)]))))
    (check-false (hash-ref projection '(core not)))
    (parameterize ([current-primitive-discard-mode 'metadata])
      (check-false (primitive-discard-ref '(core not) 1 (lambda () (error 'legacy "unexpected fallback"))
                                         #:arities projection)))
    (parameterize ([current-primitive-discard-mode 'compare])
      (check-exn #rx"permission disagreement"
                 (lambda () (primitive-discard-ref '(core not) 1 (lambda () #t) #:arities projection)))))
  (define mixed (struct-copy primitive-semantics entry [signatures (list signature (car changed-signatures))]))
  (check-false (hash-ref (make-primitive-discard-table (hash-set primitive-semantics-table '(core not) mixed)) '(core not))))

(test-case "comparison rejects both directions; other primitives retain legacy decisions"
  (parameterize ([current-primitive-discard-mode 'compare])
    (check-exn #rx"permission disagreement"
               (lambda () (primitive-discard-ref '(core not) 1 (lambda () #f))))
    (check-exn #rx"permission disagreement"
               (lambda () (primitive-discard-ref '(core not) 0 (lambda () #t)))))
  (for* ([mode '(legacy compare metadata)] [name '(fixnum? vector-ref box values void number? eq? call-with-values)]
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
          #'(lambda (x) (not x) 42)
          #'(lambda (x) (renamed-not x) 42)
          #'(lambda (x) (begin (fixnum? x) 42))))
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
  (check-not-false (member 'fixnum? (flatten (simplified (last retained) 'metadata))))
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
