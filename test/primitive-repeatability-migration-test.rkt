#lang racket

(require rackunit file/sha1
         "support/primitive-repeatability-cases.rkt"
         (only-in "support/primitive-positional-predicate-cases.rkt" positional-predicate-names)
         (only-in "support/unary-comparison-cases.rkt" new-repeatable-predicates)
         (only-in "support/unary-predicate-cases.rkt" unary-predicate-alias)
         (only-in "support/typed-comparison-cases.rkt" typed-comparison-examples)
         "../pkgs/webracket-lib/compiler/private/primitive-repeatability.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-semantics.rkt"
         (prefix-in compiler: (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                                      parse unexpand simplify-LFE unparse-all unparse-LFE reset-counter!
                                      repeatable-comparison-primitive? repeatable-comparison-primitive?/legacy
                                      simplify-primitive-identifier reset-ffi-primitives))
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-provider-owned-primitive-aliases current-ffi-foreigns
                  current-debug-allocations? current-debug-procedures?)
         (only-in "../pkgs/webracket-lib/compiler/private/structs.rkt" foreign variable)
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand))

(module foreign-provider racket/base
  (provide not-id)
  ;; not : any/c -> boolean?
  ;;   Supply an unrelated binding with the spelling of the core primitive.
  (define (not x) #t)
  (define not-id #'not))
(require (submod "." foreign-provider) (only-in racket/base [not renamed-not])
         (prefix-in unary: racket/base))

(define original-whitelist
  '(not boolean? char? string? symbol?
    char-upcase char-downcase char-foldcase char-titlecase
    integer->char char->integer string-ref
    string string-copy string-append string-append-immutable
    string->immutable-string string->symbol))

;; original-repeatable? : (or/c symbol? #f) -> boolean?
;;   Preserve the old comparison whitelist independently of the projection.
(define (original-repeatable? sym)
  (and (memq sym original-whitelist) #t))

;; simplified : syntax? symbol? [boolean?] -> datum?
;;   Observe real simplification and optionally reprocess it with stable counters.
;; Optional again? defaults to #f: one simplifier pass.
(define (simplified source mode [again? #f])
  (parameterize ([current-primitive-repeatability-mode mode])
    (compiler:reset-counter!)
    (define input  (compiler:parse (compiler:unexpand (topexpand source))))
    (define result (compiler:simplify-LFE input))
    (compiler:unparse-all (compiler:unparse-LFE (if again? (compiler:simplify-LFE result) result)))))

(test-case "four unary predicate repeatability decisions preserve existing comparison rewrites"
  (check-equal? (length unary-repeatability-names) 4)
  (define baseline (open-output-bytes))
  (for ([name (in-list unary-repeatability-names)])
    (check-true (compiler:repeatable-comparison-primitive?/legacy name))
    (define removable `(lambda (x) ,(unary-repeat-comparison name 'x)))
    (define expressions
      (list removable
            `(lambda (x) ,(unary-repeat-comparison (unary-predicate-alias name) 'x))
            `(lambda (produce) ,(unary-repeat-comparison name '(produce)))
            `(lambda (x) ,(unary-repeat-comparison name '(begin (display x) x)))
            (unary-repeat-comparison name '(values))
            (unary-repeat-comparison name '(values 1 2))
            `(lambda (,name x) ,(unary-repeat-comparison name 'x))))
    (for* ([expression (in-list expressions)] [again? '(#f #t)] [debug? '(#f #t)])
      (parameterize ([current-debug-allocations? debug?] [current-debug-procedures? debug?])
        (define source (datum->syntax #'here expression))
        (define previous (simplified source 'legacy again?))
        (cond
          [(eq? expression removable)
           (check-false (member 'char=? (flatten previous)) (~s expression))]
          [(not (eq? expression (cadr expressions)))
           (check-not-false (member 'char=? (flatten previous)) (~s expression))])
        (writeln previous baseline)
        (for ([mode '(compare metadata)])
          (parameterize ([current-primitive-repeatability-mode mode])
            (check-true (compiler:repeatable-comparison-primitive? name))
            (check-equal? (simplified source mode again?) previous (~s (list expression mode again? debug?)))))))
    (define id (datum->syntax #'here (unary-predicate-alias name)))
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-repeatability-mode mode])
        (check-equal? (primitive-repeatability-binding-key id compiler:simplify-primitive-identifier) (list 'core name))
        (check-true (compiler:repeatable-comparison-primitive? (variable id)))
        (parameterize ([current-provider-owned-primitive-aliases (seteq name)])
          (check-false (compiler:repeatable-comparison-primitive? id)))))
    (parameterize ([current-primitive-repeatability-mode 'metadata])
      (check-true (primitive-repeatability-ref (list 'core name) (lambda () (error 'legacy "unexpected fallback"))))))
  (printf "unary repeatability: ~a contexts, both debug settings and passes, legacy IR SHA-1 ~a\n"
          (* 7 (length unary-repeatability-names))
          (sha1 (open-input-bytes (get-output-bytes baseline)))))

(define removed-comparisons
  (list #'(lambda (x) (boolean=? (not x) (not x)))
        #'(lambda (x) (boolean=? (not (not x)) (not (not x))))
        #'(lambda (x) (boolean=? (if x (not x) #f) (if x (not x) #f)))
        #'(lambda (x) (boolean=? (begin x (not x)) (begin x (not x))))
        #'(lambda (x) (boolean=? (begin0 (not x) x) (begin0 (not x) x)))
        #'(lambda (x) (boolean=? (let ([y x]) (not x)) (let ([y x]) (not x))))))

(define retained-comparisons
  (list #'(lambda (x) (boolean=? (not x) (not x) (not x)))
        #'(lambda (v) (boolean=? (not (vector-ref v 0)) (not (vector-ref v 0))))
        #'(lambda (b) (boolean=? (not (unbox b)) (not (unbox b))))
        #'(lambda (f) (boolean=? (not (f)) (not (f))))
        #'(lambda (x) (boolean=? (not (begin (display x) x)) (not (begin (display x) x))))
        #'(lambda () (boolean=? (not (values)) (not (values))))
        #'(lambda () (boolean=? (not (values 1 2)) (not (values 1 2))))
        #'(lambda () (boolean=? (not) (not)))
        #'(lambda (x) (boolean=? (not x x) (not x x)))
        #'(lambda (not x) (boolean=? (not x) (not x)))))

(test-case "independent whitelist agrees except for the reviewed repeatability refinements"
  (define refinements (append '(fixnum?) new-repeatable-predicates positional-predicate-names))
  (for ([name (append original-whitelist refinements '(vector-ref box values call-with-values current-output-port #f))])
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-repeatability-mode mode])
        (define expected (or (and (eq? mode 'metadata) (memq name refinements) #t)
                             (original-repeatable? name)))
        (check-equal? (primitive-repeatability-ref (list 'core name) (lambda () (original-repeatable? name)))
                      expected)
        (check-equal? (compiler:repeatable-comparison-primitive?/legacy name) (original-repeatable? name))
        (check-equal? (compiler:repeatable-comparison-primitive? name) expected))))
  (for ([source (in-list removed-comparisons)])
    (define ir (simplified source 'legacy))
    (check-false (member 'boolean=? (flatten ir)) (~s (syntax->datum source))))
  (for ([source (in-list retained-comparisons)])
    (check-not-false (member 'boolean=? (flatten (simplified source 'legacy))) (~s (syntax->datum source))))
  (printf "not repeatability baseline: ~s -> ~s\n"
          (syntax->datum (car removed-comparisons)) (simplified (car removed-comparisons) 'legacy))
  (printf "not repeatability baseline: ~a removal contexts and ~a retention contexts\n"
          (length removed-comparisons) (length retained-comparisons)))

(test-case "not projection ignores unrelated annotations while retaining the fixnum proof"
  (define projection (make-primitive-repeatability-table primitive-semantics-table))
  (check-equal? (hash-count projection) 53)
  (check-equal? projection
                (for/hash ([name (in-list (append '(not fixnum?) unary-repeatability-names new-repeatable-predicates
                                                 positional-predicate-names
                                                 (map car typed-comparison-examples)))])
                  (values (list 'core name) #t)))
  (check-true (immutable? projection))
  (check-exn #rx"missing approved declaration"
             (lambda () (make-primitive-repeatability-table (hash-remove primitive-semantics-table '(core not)))))
  (define entry (primitive-semantics-ref primitive-semantics-table '(core not)))
  (define signature (car (primitive-semantics-signatures entry)))
  (define stripped
    (struct-copy primitive-semantics entry
      [predicate 'unknown] [rewrites '()] [notes '()]
      [signatures (list (struct-copy primitive-signature signature
                         [behavior (struct-copy primitive-behavior (primitive-signature-behavior signature) [fold 'never])]))]))
  (check-equal? (make-primitive-repeatability-table (hash-set primitive-semantics-table '(core not) stripped)) projection)
  ;; Identical behavior on another declaration cannot opt it in.
  (define extra (struct-copy primitive-semantics entry [name 'future] [binding '(core future)]))
  (check-equal? (make-primitive-repeatability-table (hash-set primitive-semantics-table '(core future) extra)) projection))

(test-case "missing or changed facts decline without a stronger legacy fallback"
  (define entry (primitive-semantics-ref primitive-semantics-table '(core not)))
  (define signature (car (primitive-semantics-signatures entry)))
  (define behavior (primitive-signature-behavior signature))
  (define changed
    (append
     (for/list ([result '(unknown never (values) (values any) (values boolean boolean)
                                 (values #:rest boolean) (same-values xs))])
       (struct-copy primitive-signature signature [results result]))
     (list (struct-copy primitive-signature signature [arguments '()])
           (struct-copy primitive-signature signature [arguments (list (primitive-argument 'x 'boolean))])
           (struct-copy primitive-signature signature [arguments (list (primitive-argument 'x 'any) (primitive-argument 'y 'any))])
           (struct-copy primitive-signature signature [rest (primitive-argument 'xs 'any)])
           (struct-copy primitive-signature signature [last (primitive-argument 'tail 'any)])
           (struct-copy primitive-signature signature [keywords (list (primitive-keyword '#:x (primitive-argument 'x 'any) #t))])
           (struct-copy primitive-signature signature [requirements '((future-check x))]))
     (for/list ([changed-behavior (list (struct-copy primitive-behavior behavior [effects 'unknown])
                                       (struct-copy primitive-behavior behavior [effects '((read heap))])
                                       (struct-copy primitive-behavior behavior [effects '((read parameters))])
                                       (struct-copy primitive-behavior behavior [effects '((write heap))])
                                       (struct-copy primitive-behavior behavior [effects '((invoke x))])
                                       (struct-copy primitive-behavior behavior [allocation 'unknown])
                                       (struct-copy primitive-behavior behavior [allocation '(fresh mutable)])
                                       (struct-copy primitive-behavior behavior [raises 'unknown])
                                       (struct-copy primitive-behavior behavior [raises 'may])
                                       (struct-copy primitive-behavior behavior [termination 'unknown])
                                       (struct-copy primitive-behavior behavior [termination 'may-diverge]))])
       (struct-copy primitive-signature signature [behavior changed-behavior]))))
  (define entries
    (append (for/list ([signatures (append (map list changed) (list '() (list signature signature) (cons signature changed)))])
              (struct-copy primitive-semantics entry [signatures signatures]))
            (list (struct-copy primitive-semantics entry [lowering 'unknown])
                  (struct-copy primitive-semantics entry [binding '(provider not)]))))
  (for ([changed-entry (in-list entries)])
    (define proofs (make-primitive-repeatability-table (hash-set primitive-semantics-table '(core not) changed-entry)))
    (parameterize ([current-primitive-repeatability-mode 'metadata])
      (check-false (primitive-repeatability-ref '(core not) (lambda () (error 'legacy "unexpected fallback")) #:proofs proofs)))
    (parameterize ([current-primitive-repeatability-mode 'compare])
      (check-exn #rx"repeatability disagreement"
                 (lambda () (primitive-repeatability-ref '(core not) (lambda () #t) #:proofs proofs))))))

(test-case "comparison rejects both decision changes and preserves unrelated decisions"
  (parameterize ([current-primitive-repeatability-mode 'compare])
    (check-exn #rx"repeatability disagreement" (lambda () (primitive-repeatability-ref '(core not) (lambda () #f))))
    (check-exn #rx"repeatability disagreement"
               (lambda () (primitive-repeatability-ref '(core not) (lambda () #t) #:proofs (hash '(core not) #f)))))
  (for* ([mode '(legacy compare metadata)] [name '(procedure? vector-ref box current-output-port)])
    (parameterize ([current-primitive-repeatability-mode mode])
      (define calls 0)
      (check-equal? (primitive-repeatability-ref (list 'core name)
                     (lambda () (set! calls (add1 calls)) (original-repeatable? name)))
                    (original-repeatable? name))
      (check-equal? calls 1)))
  (parameterize ([current-primitive-repeatability-mode 'metadata])
    (check-true (primitive-repeatability-ref '(core not) (lambda () (error 'legacy "unexpected fallback")))))
  (check-exn exn:fail:contract? (lambda () (current-primitive-repeatability-mode 'typo))))

(test-case "new repeatability proofs also reach the existing character comparison rule"
  (for ([name (in-list new-repeatable-predicates)])
    (define source (datum->syntax #'here `(lambda (x) ,(unary-repeat-comparison name 'x))))
    (define legacy (simplified source 'legacy))
    (check-not-false (member 'char=? (flatten legacy)) (~a name))
    (check-equal? (simplified source 'compare) legacy (~a name))
    (check-false (member 'char=? (flatten (simplified source 'metadata))) (~a name))
    (define id (datum->syntax #'here (unary-predicate-alias name)))
    (define key (list 'core name))
    (check-equal? (primitive-repeatability-binding-key id compiler:simplify-primitive-identifier) key)
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-repeatability-mode mode])
        (check-equal? (compiler:repeatable-comparison-primitive? (variable id)) (eq? mode 'metadata))
        (parameterize ([current-provider-owned-primitive-aliases (seteq name)])
          (check-false (compiler:repeatable-comparison-primitive? id)))))
    (parameterize ([current-primitive-repeatability-mode 'metadata])
      (check-true (primitive-repeatability-ref key (lambda () (error 'legacy "unexpected fallback"))))))
  (printf "new repeatability proofs also simplify ~a character comparisons\n" (length new-repeatable-predicates)))

(test-case "binding identity recognizes renamed core not, excluding unrelated spellings"
  (check-equal? (primitive-repeatability-binding-key #'renamed-not compiler:simplify-primitive-identifier) '(core not))
  (define lexical (let ([not (lambda (x) #t)]) (quote-syntax not #:local)))
  (for ([id (list lexical not-id (datum->syntax #f 'not) #'vector-ref)])
    (check-false (primitive-repeatability-binding-key id compiler:simplify-primitive-identifier))))

(test-case "compiler ownership guards precede the projection and survive FFI reset"
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-repeatability-mode mode])
      (for ([reference (list 'not #'renamed-not (variable #'renamed-not))])
        (check-true (compiler:repeatable-comparison-primitive? reference)))
      (define lexical (let ([not (lambda (x) #t)]) (quote-syntax not #:local)))
      (for ([id (list lexical not-id (datum->syntax #f 'not))])
        (check-false (compiler:repeatable-comparison-primitive? id))
        (check-false (compiler:repeatable-comparison-primitive? (variable id))))
      (parameterize ([current-provider-owned-primitive-aliases (seteq 'not)])
        (check-false (compiler:repeatable-comparison-primitive? 'not))
        (check-false (compiler:repeatable-comparison-primitive? #'renamed-not)))
      (dynamic-wind
        void
        (lambda ()
          (parameterize ([current-ffi-foreigns (list (foreign 'not "probe" "foreignNot" '(value) '(value)))])
            (compiler:reset-ffi-primitives)
            (check-false (compiler:repeatable-comparison-primitive? 'not))
            (check-false (compiler:repeatable-comparison-primitive? #'renamed-not))))
        compiler:reset-ffi-primitives)
      (check-true (compiler:repeatable-comparison-primitive? 'not)))))

(test-case "simplifier paths agree with both debug settings and repeated passes"
  (define sources
    (append removed-comparisons retained-comparisons
            (list #'(letrec ([x (boolean=? (not x) (not x))]) x)
                  #'(lambda (x) (boolean=? (renamed-not x) (renamed-not x)))
                  #'(letrec ([x (boolean=? (not later) (not later))] [later #f]) x)
                  #'(lambda (x) (char=? (char-upcase x) (char-upcase x)))
                  #'(lambda (x) (string=? (string-copy x) (string-copy x)))
                  #'(lambda (x) (symbol=? (string->symbol x) (string->symbol x)))
                  #'(lambda (x) (boolean=? (boolean? x) (boolean? x)))
                  #'(let ([count 0]) (boolean=? (not (begin (set! count (add1 count)) count))
                                               (not (begin (set! count (add1 count)) count)))))))
  (for* ([source (in-list sources)] [again? '(#f #t)] [debug? '(#f #t)])
    (parameterize ([current-debug-allocations? debug?] [current-debug-procedures? debug?])
      (define previous (simplified source 'legacy again?))
      (for ([mode '(compare metadata)])
        (check-equal? (simplified source mode again?) previous (~s (list (syntax->datum source) again? debug?))))))
  (printf "not repeatability: ~a contexts agree, including second passes and both debug settings\n" (length sources)))
