#lang racket/base

(require racket/list racket/match racket/set rackunit
         (only-in racket/base [string=? renamed-string=?] [< renamed-<]
                  [char-ci<? renamed-char-ci<?] [string<? renamed-string<?] [bytes>? renamed-bytes>?])
         (only-in racket/bool [boolean=? renamed-boolean=?])
         "support/primitive-comparison-call-cases.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-arity.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-single-result.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-boolean-result.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-fold.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-semantics.rkt"
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-ffi-foreigns current-provider-owned-primitive-aliases)
         (only-in "../pkgs/webracket-lib/compiler/private/structs.rkt" foreign)
         (prefix-in compiler: (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                                      parse unexpand simplify-LFE unparse-all unparse-LFE reset-counter!
                                      primitive-arity primitive-arity/legacy
                                      single-valued-primitive? single-valued-primitive?/legacy
                                      boolean-valued-primitive? foldable? foldable?/legacy partial-foldable?
                                      evaluate-primitive-fold evaluate-primitive-fold/legacy primitive-fold-evaluators
                                      reset-ffi-primitives))
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand))

(define full-names (map car comparison-literal-examples))
(define repeated-names (map car comparison-repeat-examples))
(define string-result-repro '(lambda (s) (let ([r (string=? s "x")]) r)))
(define renamed-comparisons
  (list (cons #'renamed-string=? 'string=?) (cons #'renamed-< '<) (cons #'renamed-boolean=? 'boolean=?)
        (cons #'renamed-char-ci<? 'char-ci<?) (cons #'renamed-string<? 'string<?) (cons #'renamed-bytes>? 'bytes>?)))

;; simplify : datum? positive-integer? symbol? symbol? -> datum?
;;   Return printable IR under the requested fold and result policies.
(define (simplify source passes fold-mode result-mode)
  (parameterize ([current-primitive-fold-mode fold-mode]
                 [current-primitive-arity-mode result-mode]
                 [current-primitive-single-result-mode result-mode]
                 [current-primitive-boolean-result-mode result-mode])
    (compiler:reset-counter!)
    (define input (compiler:parse (compiler:unexpand (topexpand (datum->syntax #f source)))))
    (compiler:unparse-all
     (compiler:unparse-LFE
      (for/fold ([tree input]) ([_ (in-range passes)]) (compiler:simplify-LFE tree))))))

;; literal-arguments : list? -> list?
;;   Read the literal arguments of a test call without evaluating it.
(define (literal-arguments call)
  (for/list ([argument (in-list (cdr call))])
    (match argument [(list 'quote value) value] [_ argument])))

(test-case "the independent baseline covers all twenty-seven comparison primitives"
  (check-equal? (length comparison-arities) 27)
  (for ([row (in-list comparison-arities)])
    (define name (car row))
    (define arity (compiler:primitive-arity/legacy name))
    (define one? (compiler:single-valued-primitive?/legacy name))
    (define full? (and (compiler:foldable?/legacy name) #t))
    (define partial? (and (compiler:partial-foldable? name) #t))
    (check-equal? arity (cdr row))
    (check-equal? one? (not (memq name comparison-result-refinements)))
    (parameterize ([current-primitive-boolean-result-mode 'legacy])
      (check-false (compiler:boolean-valued-primitive? name)))
    (check-equal? full? (and (memq name full-names) #t))
    (check-equal? partial? (and (memq name repeated-names) #t))
    (printf "comparison baseline ~s: arity ~s, one result ~s, full ~s, partial ~s\n"
            name arity one? full? partial?)
    (when (memq name ordered-comparison-primitives)
      (printf "ordered baseline ~s: arity ~s, one result ~s, boolean #f, full fold ~s, partial fold ~s\n"
              name arity one? full? partial?))))

(test-case "the original folds and retained bindings have observable IR"
  (check-equal? (length comparison-literal-examples) 13)
  (check-equal? (length comparison-repeat-examples) 4)
  (for ([row (in-list comparison-literal-examples)])
    (match-define (list name call result) row)
    (check-equal? (compiler:evaluate-primitive-fold/legacy name (literal-arguments call))
                  (primitive-fold-success result))
    (define ir (simplify `(lambda () ,call) 1 'legacy 'legacy))
    (check-equal? ir `(#%expression (λ () (quote ,result))))
    (printf "comparison literal ~s => ~s\n" call ir))
  (for ([row (in-list comparison-repeat-examples)])
    (match-define (list name kind source _ _) row)
    (define ir (simplify source 1 'legacy 'metadata))
    (check-false (memq name (flatten ir)))
    (printf "comparison repeat ~s => ~s\n" name ir))
  (define ir (simplify string-result-repro 1 'legacy 'legacy))
  (check-equal? ir '(#%expression (λ (s) (let-values ([(r) (string=? s '"x")]) r))))
  (printf "comparison result repro => ~s\n" ir))

(test-case "the arity adapter agrees with the independent lookup for all approved operators"
  (for ([row (in-list comparison-arities)])
    (define name (car row))
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-arity-mode mode])
        (check-equal? (compiler:primitive-arity name) (cdr row))))
    (check-equal? (primitive-arity-ref (list 'core name) (lambda () (error 'legacy "unexpected fallback")))
                  (cdr row)))
  (for ([alias (in-list renamed-comparisons)])
    (define reference (car alias))
    (define name (cdr alias))
    (check-equal? (compiler:primitive-arity reference) (cdr (assq name comparison-arities)))))

(test-case "the approved comparisons return one boolean on successful calls"
  (for ([name (in-list comparison-primitives)])
    (define old-one? (compiler:single-valued-primitive?/legacy name))
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-single-result-mode mode]
                     [current-primitive-boolean-result-mode mode])
        (check-equal? (compiler:single-valued-primitive? name) (or old-one? (eq? mode 'metadata)))
        (check-equal? (compiler:boolean-valued-primitive? name) (eq? mode 'metadata))))
    (printf "comparison result ~s: legacy one ~s, metadata one ~s, metadata boolean ~s\n"
            name old-one? (compiler:single-valued-primitive? name) (compiler:boolean-valued-primitive? name)))
  (for ([alias (in-list renamed-comparisons)])
    (define reference (car alias))
    (check-true (compiler:single-valued-primitive? reference))
    (check-true (compiler:boolean-valued-primitive? reference))))

(test-case "the string comparison discards a redundant binding and keeps the call"
  (for ([passes '(1 2)])
    (define before (simplify string-result-repro passes 'legacy 'legacy))
    (check-equal? (simplify string-result-repro passes 'compare 'compare) before)
    (check-equal? (simplify string-result-repro passes 'metadata 'metadata)
                  '(#%expression (λ (s) (string=? s '"x")))))
  (for* ([name (in-list string-ordering-primitives)] [passes '(1 2)])
    (define source `(lambda (x y) (let ([r (,name x y)]) r)))
    (define before (simplify source passes 'legacy 'legacy))
    (define after (simplify source passes 'metadata 'metadata))
    (check-equal? before `(#%expression (λ (x y) (let-values ([(r) (,name x y)]) r))))
    (check-equal? (simplify source passes 'compare 'compare) before)
    (check-equal? after `(#%expression (λ (x y) (,name x y))))
    (printf "ordered refinement baseline ~s after ~s passes => ~s\n" name passes before)
    (printf "ordered refinement metadata ~s after ~s passes => ~s\n" name passes after)))

(test-case "constant comparison permissions and evaluator outcomes match the legacy path"
  (for* ([name (in-list comparison-primitives)] [mode '(legacy compare metadata)])
    (parameterize ([current-primitive-fold-mode mode])
      (check-equal? (compiler:foldable? name) (and (memq name full-names) #t))))
  (for ([row (in-list comparison-literal-examples)])
    (match-define (list name call result) row)
    (for ([args (in-list (cons (literal-arguments call)
                              '(() (7) (1 2) (1 2 bad) (-0.0 0) (+nan.0 +nan.0)
                                (#f #f) (#t #f) (one one) ("a" "b" 42) ("λ" "λ" "λ"))))])
      (define before (compiler:evaluate-primitive-fold/legacy name args))
      (for ([mode '(legacy compare metadata)])
        (parameterize ([current-primitive-fold-mode mode])
          (check-equal? (compiler:evaluate-primitive-fold name args) before (format "~a ~s ~a" name args mode))))))
  (check-true (compiler:foldable? #'renamed-string<?))
  (for* ([name (in-list string-ordering-primitives)]
         [args (in-list '(("a" "b") ("b" "a") ("a" "a") () ("a") ("b" "a" #f) (#f)))])
    (define before
      (parameterize ([current-primitive-arity-mode 'legacy])
        (compiler:evaluate-primitive-fold/legacy name args)))
    (printf "ordered evaluator baseline ~s ~s => ~s\n" name args before)
    (parameterize ([current-primitive-fold-mode 'compare])
      (check-equal? (compiler:evaluate-primitive-fold name args) before))
    (parameterize ([current-primitive-fold-mode 'metadata])
      (check-equal? (primitive-fold-evaluate (list 'core name) args (lambda () (error 'legacy "unexpected fallback"))
                                            #:evaluators compiler:primitive-fold-evaluators)
                    before))))

(test-case "both fold modes preserve successful rules, contract checks and refusals"
  (define controls
    '((lambda () (string=? "a" "b" 42))
      (lambda () (string<? "b" "a" #f))
      (lambda () (string<? (quote-syntax "a") "b"))
      (lambda () (< 2 1 'bad))
      (lambda (x) (= x x))
      (lambda (x y) (string=? (string-copy x) (string-copy y)))
      (lambda (f) (string=? (f) (f)))
      (lambda (boolean=?) (boolean=? #t #t))
      (lambda (string<?) (string<? "a" "b"))))
  (define sources
    (append (map caddr comparison-repeat-examples)
            (for/list ([row (in-list comparison-literal-examples)]) `(lambda () ,(cadr row)))
            controls))
  (for* ([source (in-list sources)] [passes '(1 2)])
    (define before (simplify source passes 'legacy 'metadata))
    (for ([mode '(compare metadata)])
      (check-equal? (simplify source passes mode 'metadata) before (format "~s after ~a passes in ~a" source passes mode)))))

(test-case "only a reviewed typed rule can request the repeated-expression rewrite"
  (define plans (make-primitive-typed-comparison-rewrite-table primitive-semantics-table))
  (check-equal? plans (for/hash ([row (in-list comparison-repeat-examples)])
                        (values (list 'core (car row)) (cadr row))))
  (define key '(core string=?))
  (define entry (primitive-semantics-ref primitive-semantics-table key))
  (define signature (car (primitive-semantics-signatures entry)))
  (for ([mutant (in-list
                  (list (struct-copy primitive-semantics entry [rewrites '()])
                        (struct-copy primitive-semantics entry [lowering 'char=?])
                        (struct-copy primitive-semantics entry [binding '(provider alternate string=?)])
                        (struct-copy primitive-semantics entry
                          [signatures (list (struct-copy primitive-signature signature
                                              [rest (primitive-argument 'args 'any)]))])))])
    (define projected (make-primitive-typed-comparison-rewrite-table (hash-set primitive-semantics-table key mutant)))
    (check-false (primitive-typed-comparison-rewrite-ref key (lambda () 'string) #:rewrites projected))
    (parameterize ([current-primitive-fold-mode 'compare])
      (check-exn #rx"comparison rewrite disagreement"
                 (lambda () (primitive-typed-comparison-rewrite-ref key (lambda () 'string) #:rewrites projected)))))
  (check-false (primitive-typed-comparison-rewrite-ref '(core =) (lambda () #f))))

(test-case "provider ownership and FFI collisions exclude the result and fold proofs"
  (define repeated-string (caddr (assq 'string=? comparison-repeat-examples)))
  ;; check-exclusions! : -> void?
  ;;   Assert that the same-spelled, noncore procedures retain both calls.
  (define (check-exclusions!)
    (for ([name '(string=? string<?)])
      (check-false (compiler:single-valued-primitive? name))
      (check-false (compiler:boolean-valued-primitive? name))
      (check-not-false (memq name (flatten (simplify `(lambda () (,name "a" "a")) 2 'metadata 'metadata)))))
    (check-not-false (memq 'string=? (flatten (simplify repeated-string 2 'metadata 'metadata)))))
  (parameterize ([current-provider-owned-primitive-aliases (seteq 'string=? 'string<?)])
    (check-exclusions!))
  (dynamic-wind
    void
    (lambda ()
      (parameterize ([current-ffi-foreigns (list (foreign 'string=? "probe" "foreignCompare" '(value value) '(value))
                                              (foreign 'string<? "probe" "foreignOrder" '(value value) '(value)))])
        (compiler:reset-ffi-primitives)
        (check-exclusions!)))
    compiler:reset-ffi-primitives))
