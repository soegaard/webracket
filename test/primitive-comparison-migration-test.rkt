#lang racket

(require rackunit file/sha1
         (prefix-in typed: racket/base)
         "support/typed-comparison-cases.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-comparison-result.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-repeatability.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-semantics.rkt"
         (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                  parse unexpand simplify-LFE unparse-all unparse-LFE reset-counter!
                  primitive-comparison-result-kind primitive-comparison-result-kind/legacy
                  repeatable-comparison-primitive? repeatable-comparison-primitive?/legacy
                  simplify-primitive-identifier reset-ffi-primitives)
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand)
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-debug-allocations? current-debug-procedures?
                  current-provider-owned-primitive-aliases current-ffi-foreigns)
         (only-in "../pkgs/webracket-lib/compiler/private/structs.rkt" foreign))

;; comparison-ir : datum? boolean? [symbol?] [symbol?] -> datum?
;;   Capture the chosen proof paths with stable generated names; default to legacy.
(define (comparison-ir datum again? [result-mode 'legacy] [repeatability-mode 'legacy])
  (parameterize ([current-primitive-comparison-result-mode result-mode]
                 [current-primitive-repeatability-mode repeatability-mode])
    (reset-counter!)
    (define input (parse (unexpand (topexpand (datum->syntax #'comparison-ir datum)))))
    (define once (simplify-LFE input))
    (unparse-all (unparse-LFE (if again? (simplify-LFE once) once)))))

(test-case "typed comparison IR preserves the original operand calls"
  (check-equal? (length typed-comparison-examples) 13)
  (define snapshot (open-output-bytes))
  (define context-count 0)
  (for ([example (in-list typed-comparison-examples)])
    (match-define (list name comparison inputs _) example)
    (define args (take '(x y) (length inputs)))
    (define primary (car args))
    (define rest (cdr args))
    (define exact (typed-comparison-call name name args))
    (define renamed (typed-comparison-call name (typed-comparison-alias name) args))
    (define distinct (typed-comparison-call name name (cons 'z rest)))
    (define shadowed `(lambda (,name ,@args) (,comparison ,exact ,exact)))
    (define effects (typed-comparison-call name name (cons `(begin (display ,primary) ,primary) rest)))
    (define multiple (typed-comparison-call name name (cons `(values ,primary ,primary) rest)))
    (define zero (typed-comparison-call name name (cons '(values) rest)))
    (define arity (typed-comparison-call name name rest))
    (define variadic? (memq name '(string string-append string-append-immutable)))
    (define contexts
      (list (list 'repeated `(lambda ,args (,comparison ,exact ,exact)) 'folded)
            (list 'renamed `(lambda ,args (,comparison ,renamed ,renamed)) 'either)
            (list 'distinct `(lambda (,@args z) (,comparison ,exact ,distinct)) 'retained)
            (list 'shadowed shadowed 'retained)
            (list 'effects `(lambda ,args (,comparison ,effects ,effects)) 'retained)
            (list 'many-values `(lambda ,args (,comparison ,multiple ,multiple)) 'retained)
            (list 'zero-values `(lambda ,args (,comparison ,zero ,zero)) 'retained)
            (list 'fewer-arguments `(lambda ,args (,comparison ,arity ,arity)) 'folded)))
    (set! context-count (+ context-count (length contexts)))
    (for* ([context (in-list contexts)] [debug? '(#f #t)] [again? '(#f #t)])
      (match-define (list label datum expected) context)
      (parameterize ([current-debug-allocations? debug?] [current-debug-procedures? debug?])
        (define ir (comparison-ir datum again?))
        (define all (flatten ir))
        (case expected
          [(folded)
           (check-false (memq comparison all) (~s (list name label ir)))
           (check-equal? (count (lambda (item) (eq? item name)) all) 2 (~s (list name label ir)))]
          [(retained) (check-not-false (memq comparison all) (~s (list name label ir)))])
        (when (and (memq label '(repeated fewer-arguments)) (not debug?) (not again?))
          (printf "typed comparison ~a ~a [~a]: ~s\n" name label
                  (if (or variadic? (eq? label 'repeated)) 'valid-arity 'invalid-arity) ir))
        (writeln (list name label debug? again? ir) snapshot)
        (for ([modes '((compare legacy) (metadata legacy) (metadata compare) (metadata metadata))])
          (check-equal? (apply comparison-ir datum again? modes) ir (~s (list name label debug? again? modes)))))))
  (printf "typed comparison baseline: ~a contexts, both debug settings and passes, IR SHA-1 ~a\n"
          context-count (sha1 (open-input-bytes (get-output-bytes snapshot)))))

(test-case "twelve result kinds agree with the old comparison rules"
  (define projection (make-primitive-comparison-result-table primitive-semantics-table))
  (define expected
    (for/hash ([example (in-list typed-comparison-examples)] #:unless (eq? (car example) 'char->integer))
      (match-define (list name comparison _ _) example)
      (values (list 'core name) (case comparison [(char=?) 'char] [(string=?) 'string] [(symbol=?) 'symbol]))))
  (check-equal? projection expected)
  (check-equal? (hash-count projection) 12)
  (check-true (immutable? projection))
  (for ([(key kind) (in-hash expected)])
    (define name (cadr key))
    (check-eq? (primitive-comparison-result-kind/legacy name) kind)
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-comparison-result-mode mode])
        (check-eq? (primitive-comparison-result-kind name) kind)))
    (parameterize ([current-primitive-comparison-result-mode 'metadata])
      (check-eq? (primitive-comparison-result-ref key (lambda () (error 'legacy "unexpected fallback"))) kind)))
  (for ([name '(char->integer not vector-ref make-string symbol->immutable-string string->uninterned-symbol)])
    (check-false (hash-has-key? projection (list 'core name)))
    (parameterize ([current-primitive-comparison-result-mode 'metadata])
      (check-false (primitive-comparison-result-kind name))))
  (printf "comparison result stage: ~a normal-result kinds match the independent legacy proofs\n" (hash-count projection)))

(test-case "result proofs reject unrelated bindings and unsupported normal returns"
  (define key '(core string-ref))
  (define entry (primitive-semantics-ref primitive-semantics-table key))
  (define sig (car (primitive-semantics-signatures entry)))
  (check-exn #rx"missing approved declaration"
             (lambda () (make-primitive-comparison-result-table (hash-remove primitive-semantics-table key))))
  (define mutants
    (append
     (for/list ([results '(unknown never (values) (values any) (values string) (values char char)
                                    (values #:rest char) (same-values xs))])
       (struct-copy primitive-semantics entry
         [signatures (list (struct-copy primitive-signature sig [results results]))]))
     (list (struct-copy primitive-semantics entry [binding '(provider alternate string-ref)])
           (struct-copy primitive-semantics entry [lowering 'char-upcase])
           (struct-copy primitive-semantics entry [signatures '()])
           (struct-copy primitive-semantics entry
             [signatures (list sig (struct-copy primitive-signature sig [results 'unknown]))])
           (struct-copy primitive-semantics entry
             [signatures (list (struct-copy primitive-signature sig
                                 [keywords (list (primitive-keyword '#:index (primitive-argument 'i 'any) #t))]))]))))
  (for ([mutant (in-list mutants)])
    (define results (make-primitive-comparison-result-table (hash-set primitive-semantics-table key mutant)))
    (check-false (hash-ref results key))
    (parameterize ([current-primitive-comparison-result-mode 'metadata])
      (check-false (primitive-comparison-result-ref key (lambda () (error 'legacy "unexpected fallback")) #:results results)))
    (parameterize ([current-primitive-comparison-result-mode 'compare])
      (check-exn #rx"result kind disagreement"
                 (lambda () (primitive-comparison-result-ref key (lambda () 'char) #:results results))))))

(test-case "typed repeatability agrees with the legacy comparison permission"
  (define projection (make-primitive-repeatability-table primitive-semantics-table))
  (define examples typed-comparison-examples)
  (for ([example (in-list examples)])
    (define name (car example))
    (define key (list 'core name))
    (define alias (datum->syntax #'comparison-ir (typed-comparison-alias name)))
    (check-true (hash-ref projection key))
    (check-true (repeatable-comparison-primitive?/legacy name))
    (check-equal? (primitive-repeatability-binding-key alias simplify-primitive-identifier) key)
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-repeatability-mode mode])
        (check-true (repeatable-comparison-primitive? name))
        (check-true (repeatable-comparison-primitive? alias))))
    (parameterize ([current-primitive-repeatability-mode 'metadata])
      (check-true (primitive-repeatability-ref key (lambda () (error 'legacy "unexpected fallback"))))))
  (printf "typed repeatability stage: ~a permissions match the independent legacy proofs\n" (length examples)))

(test-case "typed repeatability requires approval and preserves the ownership boundary"
  (define key '(core char-upcase))
  (define entry (primitive-semantics-ref primitive-semantics-table key))
  (define sig (car (primitive-semantics-signatures entry)))
  (define behavior (primitive-signature-behavior sig))
  (define mutants
    (list (struct-copy primitive-semantics entry [rewrites '()])
          (struct-copy primitive-semantics entry [lowering 'char-downcase])
          (struct-copy primitive-semantics entry [binding '(provider alternate char-upcase)])
          (struct-copy primitive-semantics entry
            [signatures (list (struct-copy primitive-signature sig [results '(values char char)]))])
          (struct-copy primitive-semantics entry
            [signatures (list (struct-copy primitive-signature sig
                                [behavior (struct-copy primitive-behavior behavior [effects '((invoke c))])]))])))
  (for ([mutant (in-list mutants)])
    (define proofs (make-primitive-repeatability-table (hash-set primitive-semantics-table key mutant)))
    (check-false (hash-ref proofs key))
    (parameterize ([current-primitive-repeatability-mode 'metadata])
      (check-false (primitive-repeatability-ref key (lambda () (error 'legacy "unexpected fallback")) #:proofs proofs)))
    (parameterize ([current-primitive-repeatability-mode 'compare])
      (check-exn #rx"repeatability disagreement"
                 (lambda () (primitive-repeatability-ref key (lambda () #t) #:proofs proofs)))))
  (parameterize ([current-provider-owned-primitive-aliases (seteq 'char-upcase)])
    (check-false (primitive-comparison-result-kind 'char-upcase))
    (check-false (repeatable-comparison-primitive? 'char-upcase))
    (check-false (repeatable-comparison-primitive? #'typed:char-upcase)))
  (dynamic-wind
    void
    (lambda ()
      (parameterize ([current-ffi-foreigns (list (foreign 'char-upcase "probe" "foreignChar" '(value) '(value)))])
        (reset-ffi-primitives)
        (check-false (primitive-comparison-result-kind 'char-upcase))
        (check-false (repeatable-comparison-primitive? 'char-upcase))
        (check-false (repeatable-comparison-primitive? #'typed:char-upcase))))
    reset-ffi-primitives))

(test-case "string proofs allow reviewed reads and interning effects"
  (define projection (make-primitive-repeatability-table primitive-semantics-table))
  (define reference (primitive-semantics-ref primitive-semantics-table '(core string-ref)))
  (define interning (primitive-semantics-ref primitive-semantics-table '(core string->symbol)))
  (for ([entry (list reference interning)]
        [expected '(((read heap)) ((read heap) (read runtime-state) (write runtime-state)))])
    (define key (primitive-semantics-binding entry))
    (define sig (car (primitive-semantics-signatures entry)))
    (define behavior (primitive-signature-behavior sig))
    (check-equal? (primitive-behavior-effects behavior) expected)
    (check-true (hash-ref projection key))
    (for ([effects '(unknown ((write heap)) ((read parameters)) ((io ports)) ((control continuations)))])
      (define changed
        (struct-copy primitive-semantics entry
          [signatures (list (struct-copy primitive-signature sig
                              [behavior (struct-copy primitive-behavior behavior [effects effects])]))]))
      (define proofs (make-primitive-repeatability-table (hash-set primitive-semantics-table key changed)))
      (check-false (hash-ref proofs key))))
  (check-false (hash-has-key? projection '(core string->uninterned-symbol)))
  (check-false (hash-has-key? projection '(core make-string))))
