#lang racket/base

(require racket/list racket/match racket/set rackunit
         "support/primitive-arithmetic-fold-cases.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-fold.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-semantics.rkt"
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-ffi-foreigns current-provider-owned-primitive-aliases)
         (only-in "../pkgs/webracket-lib/compiler/private/structs.rkt" foreign)
         (prefix-in compiler: (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                                      parse unexpand simplify-LFE unparse-all unparse-LFE
                                      primitive-value/ref foldable? foldable?/legacy partial-foldable?
                                      evaluate-primitive-fold evaluate-primitive-fold/legacy
                                      reset-ffi-primitives))
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand))

(define constant-operators (hasheq '+ + '* * '- - '/ /))

;; simplify : datum? positive-integer? symbol? -> datum?
;;   Return the simplified form under the requested fold policy.
(define (simplify source passes mode)
  (parameterize ([current-primitive-fold-mode mode])
    (define input (compiler:parse (compiler:unexpand (topexpand (datum->syntax #f source)))))
    (compiler:unparse-all
     (compiler:unparse-LFE
      (for/fold ([tree input]) ([_ (in-range passes)]) (compiler:simplify-LFE tree))))))

(test-case "twenty-one partial folds and four full folds have an independent baseline"
  (check-equal? (length arithmetic-partial-fold-examples) 21)
  (check-equal? (length arithmetic-constant-fold-examples) 4)
  (for ([name '(+ * - / bitwise-and bitwise-ior bitwise-xor)])
    (check-not-false (compiler:partial-foldable? name))
    (check-equal? (and (compiler:foldable?/legacy name) #t) (hash-has-key? constant-operators name))
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-fold-mode mode])
        (check-equal? (compiler:foldable? name) (hash-has-key? constant-operators name)))))
  (for ([row (in-list arithmetic-partial-fold-examples)])
    (match-define (list name rule source) row)
    (printf "partial baseline ~s ~s => ~s\n" name rule (simplify source 1 'legacy)))
  (for ([row (in-list arithmetic-constant-fold-examples)])
    (match-define (list name source value) row)
    (define actual (simplify source 1 'legacy))
    (check-equal? actual `(#%expression (λ () (quote ,value))) (symbol->string name))
    (printf "constant baseline ~s => ~s\n" name actual)))

(test-case "the independent host evaluators preserve numeric results and decline errors"
  (for ([row (in-list arithmetic-constant-fold-examples)])
    (define name (car row))
    (define evaluator (hash-ref constant-operators name))
    (check-eq? (compiler:primitive-value/ref name) evaluator)
    (for ([args (in-list arithmetic-fold-inputs)])
      (define expected
        (with-handlers ([exn:fail? (lambda (_) (primitive-fold-declined))])
          (primitive-fold-success (apply evaluator args))))
      (define actual (compiler:evaluate-primitive-fold/legacy name args))
      (check-equal? actual expected (format "~s ~s" name args))
      (for ([mode '(legacy compare metadata)])
        (parameterize ([current-primitive-fold-mode mode])
          (check-equal? (compiler:evaluate-primitive-fold name args) expected (format "~s ~s ~a" name args mode))))
      (printf "evaluator baseline ~s ~s => ~s\n" name args actual))))

(test-case "regrouping uses exact operands and division failures stay at the call site"
  (for* ([mode '(legacy compare metadata)] [passes '(1 2)])
    (check-equal? (simplify exact-sum-fold-repro passes mode)
                  '(#%expression (λ (b) (+ '7 (if b '1 '2)))))
    (check-equal? (simplify inexact-product-fold-repro passes mode)
                  '(#%expression (λ (x) (* '3 x '3))))
    (check-equal? (simplify constant-division-fold-repro passes mode)
                  '(#%expression (λ () (/ '1 '0))))
    (check-equal? (simplify division-run-fold-repro passes mode)
                  '(#%expression (λ (b) (/ '6 '0 (if b '1 '2))))))
  (for ([source (in-list arithmetic-fold-controls)])
    (printf "control baseline ~s => ~s\n" source (simplify source 2 'legacy))))

(test-case "legacy and metadata fold modes produce the same simplified forms"
  (define sources
    (append (map caddr arithmetic-partial-fold-examples)
            (map cadr arithmetic-constant-fold-examples)
            arithmetic-fold-controls))
  (for* ([source (in-list sources)] [passes '(1 2)])
    (define before (simplify source passes 'legacy))
    (for ([mode '(compare metadata)])
      (check-equal? (simplify source passes mode) before (format "~s after ~a passes in ~a" source passes mode)))))

(test-case "the adapter adopts exactly the reviewed arithmetic rules"
  (define plans (make-primitive-arithmetic-rewrite-table primitive-semantics-table))
  (define approved
    (for/set ([row (in-list arithmetic-partial-fold-examples)])
      (list (car row) (cadr row))))
  (check-equal? (set-count approved) 21)
  (check-equal? (for*/set ([(key rules) (in-hash plans)] [rule (in-list rules)])
                  (list (cadr key) rule))
                approved)
  (check-equal? (hash-count plans) 7)
  (define key '(core +))
  (define entry (primitive-semantics-ref primitive-semantics-table key))
  (define signature (car (primitive-semantics-signatures entry)))
  (define (previous) '(unary-identity regroup-exact-integers drop-zero))
  (define filtered
    (make-primitive-arithmetic-rewrite-table
     (hash-set primitive-semantics-table key
               (struct-copy primitive-semantics entry
                 [rewrites '(drop-zero regroup-subtraction unary-identity)]))))
  (check-equal? (primitive-arithmetic-rewrite-ref key previous #:rewrites filtered)
                '(unary-identity drop-zero))
  (parameterize ([current-primitive-fold-mode 'compare])
    (check-exn #rx"arithmetic rewrite disagreement"
               (lambda () (primitive-arithmetic-rewrite-ref key previous #:rewrites filtered))))
  (for ([changed (in-list
                  (list (struct-copy primitive-semantics entry [binding '(provider alternate +)])
                        (struct-copy primitive-semantics entry [lowering '*])
                        (struct-copy primitive-semantics entry
                          [signatures (list (struct-copy primitive-signature signature [results 'unknown]))])))])
    (define projected (make-primitive-arithmetic-rewrite-table (hash-set primitive-semantics-table key changed)))
    (check-equal? (primitive-arithmetic-rewrite-ref key previous #:rewrites projected) '()))
  (check-equal? (primitive-arithmetic-rewrite-ref '(provider alternate +) (lambda () '())) '()))

(test-case "full arithmetic folds require the approved descriptor, arity and numeric result"
  (define key '(core /))
  (define entry (primitive-semantics-ref primitive-semantics-table key))
  (define signature (car (primitive-semantics-signatures entry)))
  (define (unexpected) (error 'legacy "unexpected fallback"))
  (for ([bad-fold '(never (portable host-multiply))])
    (define changed
      (struct-copy primitive-semantics entry
        [signatures (list (struct-copy primitive-signature signature
                            [behavior (struct-copy primitive-behavior
                                        (primitive-signature-behavior signature) [fold bad-fold])]))]))
    (define plans (make-primitive-fold-table (hash-set primitive-semantics-table key changed)))
    (check-false (primitive-fold-permitted? key unexpected #:folds plans))
    (parameterize ([current-primitive-fold-mode 'compare])
      (check-exn #rx"permission disagreement"
                 (lambda () (primitive-fold-permitted? key (lambda () #t) #:folds plans)))))
  (for ([bad-evaluator (list (lambda _ (values)) (lambda _ (values 1 2)) (lambda _ #f))])
    (check-equal? (primitive-fold-evaluate key '(6 2) unexpected #:evaluators (hasheq 'host-divide bad-evaluator))
                  (primitive-fold-declined)))
  (define invoked? #f)
  (check-equal? (primitive-fold-evaluate key '() unexpected
                                        #:evaluators (hasheq 'host-divide (lambda _ (set! invoked? #t) 0)))
                (primitive-fold-declined))
  (check-false invoked?))

(test-case "provider ownership and FFI collisions bypass arithmetic folding"
  (define sources (list exact-sum-fold-repro '(lambda () (+ 3 4))))
  ;; check-calls! : -> void?
  ;;   Require the same-spelled call to remain after repeated simplification.
  (define (check-calls!)
    (for ([source (in-list sources)])
      (check-not-false (memq '+ (flatten (simplify source 2 'metadata))))))
  (parameterize ([current-provider-owned-primitive-aliases (seteq '+)])
    (check-calls!))
  (dynamic-wind
    void
    (lambda ()
      (parameterize ([current-ffi-foreigns (list (foreign '+ "probe" "foreignAdd" '(value value) '(value)))])
        (compiler:reset-ffi-primitives)
        (check-calls!)))
    compiler:reset-ffi-primitives))
