#lang racket

(require rackunit file/sha1
         (prefix-in unary: racket/base)
         "support/primitive-result-count-cases.rkt"
         (only-in "support/primitive-positional-predicate-cases.rkt" positional-predicate-names)
         (only-in "support/unary-predicate-cases.rkt" unary-predicate-alias)
         "../pkgs/webracket-lib/compiler/private/primitive-result-count.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-semantics.rkt"
         (prefix-in compiler: (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                                      parse unexpand simplify-LFE flatten-topbegin infer-names
                                      convert-quotations explicit-begin explicit-case-lambda
                                      α-rename/prepare α-rename/finish uncover-assigned!
                                      lower-letrec-values unparse-all unparse-LFE2+ reset-counter!
                                      pruning-primitive-result-count pruning-primitive-result-count/legacy
                                      simplify-primitive-identifier reset-ffi-primitives single-valued-primitive?
                                      current-assigned-analysis))
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-letrec-strategy current-provider-owned-primitive-aliases current-ffi-foreigns
                  current-debug-allocations? current-debug-procedures?)
         (only-in "../pkgs/webracket-lib/compiler/private/structs.rkt" foreign variable)
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand))

(module foreign-provider racket/base
  (provide values-id)
  ;; values : any/c -> symbol?
  ;;   Supply an unrelated binding with the spelling of the core primitive.
  (define (values x) 'foreign)
  (define values-id #'values))
(require (submod "." foreign-provider) (only-in racket/base [values renamed-values]))

;; lowered : syntax? symbol? symbol? boolean? -> string?
;;   Observe real recursive lowering with stable counters and independent policies.
(define (lowered source mode strategy simplify?)
  (parameterize ([current-primitive-result-count-mode mode] [current-letrec-strategy strategy])
    (compiler:reset-counter!)
    (define parsed (compiler:parse (compiler:unexpand (topexpand source))))
    (define input  (if simplify? (compiler:simplify-LFE parsed) parsed))
    (define named  (compiler:infer-names (compiler:flatten-topbegin input)))
    (define ecl    (compiler:explicit-case-lambda (compiler:explicit-begin (compiler:convert-quotations named))))
    (define-values (prepared environment) (compiler:α-rename/prepare ecl))
    (define renamed (compiler:α-rename/finish prepared environment))
    (define result
      (parameterize ([compiler:current-assigned-analysis (compiler:uncover-assigned! renamed)])
        (compiler:lower-letrec-values renamed)))
    (~s (compiler:unparse-all (compiler:unparse-LFE2+ result)))))

(test-case "metadata counts agree with the original SCC formula and native values"
  (for ([argc '(0 1 2 3 4 8 1000)])
    ;; Before integration this checked SCC's inline argc formula. The compiler
    ;; now retains that same formula as an independently executable legacy path.
    (define previous (compiler:pruning-primitive-result-count/legacy 'values argc))
    (check-equal? previous argc)
    (check-equal? (length (call-with-values (lambda () (apply values (build-list argc values))) list)) previous)
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-result-count-mode mode])
        (check-equal? (primitive-result-count-ref '(core values) argc (lambda () previous)) previous)
        (check-equal? (compiler:pruning-primitive-result-count 'values argc) previous))))
  (printf "values result-count baseline: counts 0, 1, 2, 3, 4, 8 and 1000 agree\n"))

(test-case "existing SCC pruning removes only matching result counts"
  (for ([count '(0 1 2 4)])
    (define source
      (datum->syntax #'values
                     `(letrec-values ([(,@(for/list ([i (in-range count)]) (string->symbol (format "unused~a" i))))
                                       (values ,@(range count))]) 42)))
    (define before (lowered source 'legacy 'scc #f))
    (check-equal? before "(topbegin (quote 42))")
    (for ([mode '(compare metadata)]) (check-equal? (lowered source mode 'scc #f) before))
    (printf "values SCC baseline: ~s -> ~a\n" (syntax->datum source) before)))

(test-case "the projection adopts the reviewed rest relation and fixed predicate signatures"
  (define projection (make-primitive-result-count-table primitive-semantics-table))
  (check-equal? (sort (map cadr (hash-keys projection)) symbol<?)
                (sort (cons 'values (append counted-predicate-names positional-predicate-names)) symbol<?))
  (check-equal? (hash-count projection) 41)
  (check-true (immutable? projection))
  (check-exn #rx"missing approved declaration"
             (lambda () (make-primitive-result-count-table (hash-remove primitive-semantics-table '(core values)))))
  (define entry (primitive-semantics-ref primitive-semantics-table '(core values)))
  (define stripped
    (struct-copy primitive-semantics entry
      [predicate 'unknown] [rewrites '()] [lowering 'unknown] [notes '()]
      [signatures (for/list ([signature (in-list (primitive-semantics-signatures entry))])
                    (struct-copy primitive-signature signature
                      [behavior (primitive-behavior 'unknown 'unknown 'unknown 'unknown 'never)]))]))
  (check-equal? (make-primitive-result-count-table (hash-set primitive-semantics-table '(core values) stripped)) projection)
  (check-false (compiler:single-valued-primitive? 'values)))

(test-case "unsupported relations stay unknown, never zero or a stronger legacy fallback"
  (define entry (primitive-semantics-ref primitive-semantics-table '(core values)))
  (define signature (car (primitive-semantics-signatures entry)))
  (define changed
    (append
     (for/list ([result '(unknown never (values) (values any) (values #:rest any)
                                 (same-values other) (result-rule future))])
       (struct-copy primitive-signature signature [results result]))
     (list (struct-copy primitive-signature signature [rest #f])
           (struct-copy primitive-signature signature [rest (primitive-argument 'xs 'fixnum)])
           (struct-copy primitive-signature signature [arguments (list (primitive-argument 'x 'any))])
           (struct-copy primitive-signature signature [last (primitive-argument 'tail 'any)])
           (struct-copy primitive-signature signature [keywords (list (primitive-keyword '#:x (primitive-argument 'x 'any) #t))])
           (struct-copy primitive-signature signature [requirements '((future-check xs))]))))
  (for ([signatures (append (map list changed) (list '() (list signature signature) (cons signature changed)))])
    (define table (make-primitive-result-count-table
                   (hash-set primitive-semantics-table '(core values)
                             (struct-copy primitive-semantics entry [signatures signatures]))))
    (for ([argc '(0 1 2 1000)])
      (parameterize ([current-primitive-result-count-mode 'metadata])
        (check-false (primitive-result-count-ref '(core values) argc (lambda () (error 'legacy "unexpected fallback"))
                                                #:signatures table)))
      (parameterize ([current-primitive-result-count-mode 'compare])
        (check-exn #rx"count disagreement"
                   (lambda () (primitive-result-count-ref '(core values) argc (lambda () argc) #:signatures table)))))))

(test-case "comparison rejects any count change; unrelated primitive decisions use the old path"
  (parameterize ([current-primitive-result-count-mode 'compare])
    (for ([previous '(#f 1 2)])
      (check-exn #rx"count disagreement"
                 (lambda () (primitive-result-count-ref '(core values) 0 (lambda () previous)))))
    (check-exn #rx"count disagreement"
               (lambda () (primitive-result-count-ref '(core values) 2 (lambda () 0)))))
  (for* ([mode '(legacy compare metadata)] [name '(void eq? eqv? vector-ref)])
    (define calls 0)
    (parameterize ([current-primitive-result-count-mode mode])
      (check-equal? (primitive-result-count-ref (list 'core name) 2 (lambda () (set! calls (add1 calls)) 1)) 1)
      (check-equal? calls 1)
      (check-equal? (compiler:pruning-primitive-result-count name 2)
                    (compiler:pruning-primitive-result-count/legacy name 2))))
  (parameterize ([current-primitive-result-count-mode 'metadata])
    (check-equal? (primitive-result-count-ref '(core values) 0 (lambda () (error 'legacy "unexpected fallback"))) 0))
  (check-exn exn:fail:contract? (lambda () (current-primitive-result-count-mode 'typo))))

(test-case "nineteen approved predicates supply one result for their valid unary call"
  (for ([name (in-list counted-predicate-names)])
    (define key (list 'core name))
    (define alias (datum->syntax #'values (unary-predicate-alias name)))
    (define previous (compiler:pruning-primitive-result-count/legacy name 1))
    (check-equal? previous 1)
    (check-equal? (primitive-result-count-binding-key alias compiler:simplify-primitive-identifier) key)
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-result-count-mode mode])
        (check-equal? (primitive-result-count-ref key 1 (lambda () previous)) previous)
        (check-equal? (compiler:pruning-primitive-result-count name 1) previous)
        (check-equal? (compiler:pruning-primitive-result-count (variable alias) 1) previous)))
    (parameterize ([current-primitive-result-count-mode 'metadata])
      (define (unexpected-fallback) (error 'legacy "unexpected fallback"))
      (check-equal? (primitive-result-count-ref key 1 unexpected-fallback) 1)
      (for ([argc '(0 2 6)])
        (check-false (primitive-result-count-ref key argc unexpected-fallback))
        (check-false (compiler:pruning-primitive-result-count name argc)))))
  (printf "predicate count migration: ~a fixed count decisions agree at the approved arity\n"
          (length counted-predicate-names)))

(test-case "all 21 positional predicate counts agree with the independent SCC result"
  (for ([name (in-list positional-predicate-names)])
    (define key (list 'core name))
    (define previous (compiler:pruning-primitive-result-count/legacy name 1))
    (check-equal? previous 1)
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-result-count-mode mode])
        (check-equal? (primitive-result-count-ref key 1 (lambda () previous)) previous)
        (check-equal? (compiler:pruning-primitive-result-count name 1) previous)))
    (parameterize ([current-primitive-result-count-mode 'metadata])
      (define (unexpected-fallback) (error 'legacy "unexpected fallback"))
      (check-equal? (primitive-result-count-ref key 1 unexpected-fallback) 1)
      (for ([argc '(0 2 6)])
        (check-false (primitive-result-count-ref key argc unexpected-fallback))
        (check-false (compiler:pruning-primitive-result-count name argc))))))

(test-case "unsupported predicate signatures do not supply a pruning count"
  (define key '(core pair?))
  (define entry (primitive-semantics-ref primitive-semantics-table key))
  (define signature (car (primitive-semantics-signatures entry)))
  (define unchanged
    (struct-copy primitive-signature signature
      [behavior (primitive-behavior 'unknown 'unknown 'unknown 'unknown 'never)]))
  (check-equal? (make-primitive-result-count-table
                 (hash-set primitive-semantics-table key (struct-copy primitive-semantics entry [signatures (list unchanged)])))
                (make-primitive-result-count-table primitive-semantics-table))
  (define changed
    (append
     (for/list ([results '(unknown never (values) (values boolean boolean) (values #:rest boolean))])
       (struct-copy primitive-signature signature [results results]))
     (list (struct-copy primitive-signature signature [arguments '()])
           (struct-copy primitive-signature signature [arguments (list (primitive-argument 'p 'pair))])
           (struct-copy primitive-signature signature [rest (primitive-argument 'xs 'any)])
           (struct-copy primitive-signature signature [last (primitive-argument 'x 'any)])
           (struct-copy primitive-signature signature [keywords (list (primitive-keyword '#:x (primitive-argument 'x 'any) #t))])
           (struct-copy primitive-signature signature [requirements '((future-check x))]))))
  (for ([signatures (in-list (append (map list changed) (list '() (list signature signature))))])
    (define table
      (make-primitive-result-count-table
       (hash-set primitive-semantics-table key (struct-copy primitive-semantics entry [signatures signatures]))))
    (check-false (hash-ref table key))
    (parameterize ([current-primitive-result-count-mode 'metadata])
      (check-false (primitive-result-count-ref key 1 (lambda () (error 'legacy "unexpected fallback")) #:signatures table)))
    (parameterize ([current-primitive-result-count-mode 'compare])
      (check-exn #rx"count disagreement"
                 (lambda () (primitive-result-count-ref key 1 (lambda () 1) #:signatures table))))))

(test-case "ownership survives renaming but excludes lexical, provider and FFI bindings"
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-result-count-mode mode])
      (check-equal? (primitive-result-count-binding-key #'renamed-values compiler:simplify-primitive-identifier) '(core values))
      (for ([argc '(0 1 2)])
        (check-equal? (compiler:pruning-primitive-result-count #'renamed-values argc) argc)
        (check-equal? (compiler:pruning-primitive-result-count (variable #'renamed-values) argc) argc))
      (define lexical (let ([values (lambda (x) 'local)]) (quote-syntax values #:local)))
      (for ([id (list lexical values-id (datum->syntax #f 'values))])
        (check-false (primitive-result-count-binding-key id compiler:simplify-primitive-identifier))
        (check-false (compiler:pruning-primitive-result-count id 0))
        (check-false (compiler:pruning-primitive-result-count (variable id) 2)))
      (parameterize ([current-provider-owned-primitive-aliases (seteq 'values)])
        (check-false (compiler:pruning-primitive-result-count 'values 0))
        (check-false (compiler:pruning-primitive-result-count #'renamed-values 1)))
      (dynamic-wind
        void
        (lambda ()
          (parameterize ([current-ffi-foreigns (list (foreign 'values "probe" "foreignValues" '(value) '(value)))])
            (compiler:reset-ffi-primitives)
            (check-false (compiler:pruning-primitive-result-count 'values 2))))
        compiler:reset-ffi-primitives)
      (check-equal? (compiler:pruning-primitive-result-count 'values 0) 0))))

(test-case "predicate counts use the same provider and FFI exclusions as values"
  (parameterize ([current-primitive-result-count-mode 'metadata])
    (check-equal? (compiler:pruning-primitive-result-count #'unary:pair? 1) 1)
    (define lexical (let ([pair? (lambda (x) (values x x))]) (quote-syntax pair? #:local)))
    (check-false (compiler:pruning-primitive-result-count lexical 1))
    (parameterize ([current-provider-owned-primitive-aliases (seteq 'pair?)])
      (check-false (compiler:pruning-primitive-result-count 'pair? 1))
      (check-false (compiler:pruning-primitive-result-count #'unary:pair? 1)))
    (dynamic-wind
      void
      (lambda ()
        (parameterize ([current-ffi-foreigns (list (foreign 'pair? "probe" "foreignPair" '(value) '(value value)))])
          (compiler:reset-ffi-primitives)
          (check-false (compiler:pruning-primitive-result-count 'pair? 1))
          (check-false (compiler:pruning-primitive-result-count #'unary:pair? 1))))
      compiler:reset-ffi-primitives)
    (check-equal? (compiler:pruning-primitive-result-count 'pair? 1) 1)))

(test-case "all lowering strategies preserve counts, effects, argument checks and initialization"
  (define sources
    (list #'(letrec-values ([() (values)]) 42)
          #'(letrec-values ([(x) (values 1)]) 42)
          #'(letrec-values ([(x y) (values 1 2)]) 42)
          #'(letrec-values ([() (values 1)]) 42)
          #'(letrec-values ([(x) (values)]) 42)
          #'(letrec-values ([(x y) (values 1)]) 42)
          #'(letrec-values ([(x) (values 1 2)]) 42)
          #'(letrec-values ([(x) (values (values))]) 42)
          #'(letrec-values ([(x) (values (values 1 2))]) 42)
          #'(letrec-values ([(x y) (values (begin (display 1) 1) 2)]) 42)
          #'(letrec-values ([(x) (values (car #f))]) 42)
          #'(letrec-values ([(x y) (values 1 later)] [(later) 2]) 42)
          #'(letrec-values ([(x) (values x)]) 42)
          #'(letrec-values ([(x y) (begin (values 1 2 3) (values 4 5))]) 42)
          #'(letrec-values ([(x y) (begin0 (values 1 2) (values))]) 42)
          #'(letrec-values ([(x y) (if #t (values 1 2) (values 3 4))]) 42)
          #'(letrec-values ([(x) (renamed-values 1 2)]) 42)
          #'(lambda (values) (letrec-values ([(x y) (values 1 2)]) 42))))
  (for* ([source (in-list sources)] [strategy '(basic waddell scc)] [simplify? '(#f #t)] [debug? '(#f #t)])
    (parameterize ([current-debug-allocations? debug?] [current-debug-procedures? debug?])
      (define previous (lowered source 'legacy strategy simplify?))
      (for ([mode '(compare metadata)])
        (check-equal? (lowered source mode strategy simplify?) previous
                      (~s (list (syntax->datum source) strategy simplify? debug?))))))
  (printf "values result-count lowering: ~a contexts agree in all strategies, simplify and debug settings\n" (length sources)))

(test-case "fixed predicate counts preserve every SCC binding check"
  (check-equal? (length counted-predicate-names) 19)
  (check-equal? (length predicate-result-count-cases) 57)
  (define snapshot (open-output-bytes))
  (for ([row (in-list predicate-result-count-cases)])
    (match-define (list label datum expected) row)
    (define source (datum->syntax #'values datum))
    (define before (lowered source 'legacy 'scc #f))
    (if (eq? expected 'arity)
        (match-let ([(list 'letrec-values (list (list _ (list predicate _))) _) datum])
          (check-true (string-contains? before (~s predicate)) (~s (list label before))))
        (check-equal? before "(topbegin (quote 42))" (~a label)))
    (writeln (list label before) snapshot)
    (for ([mode '(compare metadata)])
      (check-equal? (lowered source mode 'scc #f) before (~s (list label mode)))))
  (printf "predicate count baseline: ~a SCC binder contexts, IR SHA-1 ~a\n"
          (length predicate-result-count-cases)
          (sha1 (open-input-bytes (get-output-bytes snapshot)))))

(test-case "predicate count checks run after operand and readiness checks in all strategies"
  (define sources
    (list #'(letrec-values ([() (not #f)]) 42)
          #'(letrec-values ([(x) (fixnum? 17)]) 42)
          #'(letrec-values ([(x y) (pair? #f)]) 42)
          #'(letrec ([x (pair? (values))]) 42)
          #'(letrec ([x (pair? (values 1 2))]) 42)
          #'(letrec ([x (pair? later)] [later #f]) 42)
          #'(letrec ([x (fixnum? x)]) 42)
          #'(letrec ([x (not (begin (display 1) #f))]) 42)
          #'(letrec ([x (not (car #f))]) 42)
          #'(lambda (pair?) (letrec ([x (pair? #f)]) 42))))
  (define snapshot (open-output-bytes))
  (for* ([source (in-list sources)] [strategy '(basic waddell scc)]
         [simplify? '(#f #t)] [debug? '(#f #t)])
    (parameterize ([current-debug-allocations? debug?] [current-debug-procedures? debug?])
      (define before (lowered source 'legacy strategy simplify?))
      (writeln (list strategy simplify? debug? before) snapshot)
      (for ([mode '(compare metadata)])
        (check-equal? (lowered source mode strategy simplify?) before
                      (~s (list (syntax->datum source) strategy simplify? debug? mode))))))
  (printf "predicate count guards: ~a contexts across all strategies and simplify/debug settings, IR SHA-1 ~a\n"
          (length sources) (sha1 (open-input-bytes (get-output-bytes snapshot)))))
