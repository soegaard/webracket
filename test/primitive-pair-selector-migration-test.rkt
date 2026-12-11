#lang racket/base

(require (only-in "support/primitive-reflection-reference.rkt"
                  enable-primitive-reflection-reference!))
(enable-primitive-reflection-reference!)

(require rackunit racket/list racket/match racket/set
         (only-in racket/base [caaar renamed-caaar] [cddddr renamed-cddddr])
         "support/primitive-pair-selector-cases.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-arity.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-single-result.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-fold.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-semantics.rkt"
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-ffi-foreigns current-provider-owned-primitive-aliases)
         (only-in "../pkgs/webracket-lib/compiler/private/structs.rkt" foreign)
         (prefix-in compiler: (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                                      parse unexpand simplify-LFE unparse-all unparse-LFE reset-counter!
                                      primitive-arity primitive-arity/legacy single-valued-primitive?
                                      single-valued-primitive?/legacy reset-ffi-primitives))
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand))

;; simplify : datum? positive-integer? [symbol?] -> datum?
;;   Return printable IR with the selected migration policies, defaulting to legacy.
(define (simplify source passes [mode 'legacy])
  (parameterize ([current-primitive-fold-mode mode]
                 [current-primitive-arity-mode mode]
                 [current-primitive-single-result-mode mode])
    (compiler:reset-counter!)
    (define input (compiler:parse (compiler:unexpand (topexpand (datum->syntax #f source)))))
    (compiler:unparse-all
     (compiler:unparse-LFE
      (for/fold ([tree input]) ([_ (in-range passes)]) (compiler:simplify-LFE tree))))))

(test-case "the independent baseline describes every additional pair selector"
  (check-equal? (length pair-selector-primitives) 21)
  (for ([name (in-list pair-selector-primitives)])
    (define arity (compiler:primitive-arity/legacy name))
    (define one? (compiler:single-valued-primitive?/legacy name))
    (check-equal? arity 1 (symbol->string name))
    (check-true one? (symbol->string name))
    (printf "pair selector baseline ~s: arity ~s, one result ~s\n" name arity one?)))

(test-case "metadata arity agrees with the legacy path for all 21 selectors"
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-arity-mode mode])
      (for ([name (in-list pair-selector-primitives)])
        (check-equal? (compiler:primitive-arity name) (compiler:primitive-arity/legacy name)
                      (format "~a ~a" mode name)))
      (check-equal? (compiler:primitive-arity #'renamed-caaar) 1)
      (check-equal? (compiler:primitive-arity #'renamed-cddddr) 1)))
  (parameterize ([current-primitive-arity-mode 'metadata])
    (for ([name (in-list pair-selector-primitives)])
      (check-equal? (primitive-arity-ref (list 'core name) (lambda () (error 'legacy "unexpected fallback")))
                    1 (symbol->string name)))))

(test-case "metadata single-result proofs agree with the legacy path for all 21 selectors"
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-single-result-mode mode])
      (for ([name (in-list pair-selector-primitives)])
        (check-equal? (compiler:single-valued-primitive? name) (compiler:single-valued-primitive?/legacy name)
                      (format "~a ~a" mode name)))
      (check-true (compiler:single-valued-primitive? #'renamed-caaar))
      (check-true (compiler:single-valued-primitive? #'renamed-cddddr))))
  (parameterize ([current-primitive-single-result-mode 'metadata])
    (for ([name (in-list pair-selector-primitives)])
      (check-true (primitive-single-result-ref (list 'core name) (lambda () (error 'legacy "unexpected fallback")))
                  (symbol->string name)))))

(test-case "the independent literal folds retain their answers and refusals"
  (check-equal? (length pair-literal-accessor-examples) 10)
  (for ([entry (in-list pair-literal-accessor-examples)])
    (match-define (list _ expr result) entry)
    (define actual (simplify `(lambda () ,expr) 1))
    (check-equal? actual `(#%expression (λ () (quote ,result))) (format "~s" expr))
    (printf "pair literal baseline ~s: ~s\n" expr actual))
  (for ([entry (in-list pair-literal-accessor-refusals)])
    (match-define (list name expr _) entry)
    (define actual (simplify `(lambda () ,expr) 1))
    (check-not-false (memq name (flatten actual)) (format "~s" expr))
    (printf "pair refusal baseline ~s: ~s\n" expr actual)))

(define constructor-controls
  '((car (cons (mark 'head) (mark 'tail)))
    (cdr (list (mark 'head) (mark 'tail)))
    (caar (cons (cons (mark 'inner-car) (mark 'inner-cdr)) (mark 'outer-cdr)))
    (cdar (cons '(a . b) (mark 'tail)))
    (caddr (list (mark 'a) (mark 'b) (mark 'c)))
    (cdddr (list* (mark 'a) (mark 'b) (mark 'c) (mark 'd)))
    (first (list (mark 'a) (mark 'b)))
    (list-ref (list (mark 'first) (mark 'second)) 1)
    (caar (cons '(a . b) (values 'first 'second)))))

(test-case "capture the independent constructor rewrites and the unmigrated quote behavior"
  (for ([form (in-list constructor-controls)])
    (printf "pair constructor baseline ~s: ~s\n" form (simplify `(lambda (mark) ,form) 1)))
  (define sample '(caaar '(((a)))))
  (define actual (simplify `(lambda () ,sample) 1))
  (check-not-false (memq 'caaar (flatten actual)))
  (printf "pair deep selector baseline ~s: ~s\n" sample actual))

(test-case "literal approvals and refusals preserve the legacy IR in both simplification passes"
  (define sources
    (append (map (lambda (entry) `(lambda () ,(cadr entry)))
                 (append pair-literal-accessor-examples pair-literal-accessor-refusals))
            (map (lambda (form) `(lambda (mark) ,form)) constructor-controls)
            '((lambda () (caaar '(((a)))))
              (lambda (cddr) (let ([result (cddr '(a b . z))]) result))
              (lambda (produce) (let ([result (cddddr (produce))]) result)))))
  (for* ([source (in-list sources)] [passes '(1 2)])
    (define before (simplify source passes))
    (for ([mode '(compare metadata)])
      (check-equal? (simplify source passes mode) before (format "~s after ~a in ~a" source passes mode)))))

(test-case "only the reviewed pair signatures and literal permissions are projected"
  (for ([row (in-list pair-literal-accessor-examples)])
    (check-true (primitive-literal-accessor-rewrite? (list 'core (car row))
                                                  (lambda () (error 'legacy "unexpected fallback")))))
  (for ([name (in-list (append '(list-tail) pair-selector-primitives))])
    (check-false (primitive-literal-accessor-rewrite? (list 'core name) (lambda () #f))))
  (define key '(core list-ref))
  (define entry (primitive-semantics-ref primitive-semantics-table key))
  (match-define (list signature) (primitive-semantics-signatures entry))
  (for ([mutant (in-list
                 (list (struct-copy primitive-semantics entry [rewrites '()])
                       (struct-copy primitive-semantics entry [binding '(provider alternate list-ref)])
                       (struct-copy primitive-semantics entry [lowering 'list-tail])
                       (struct-copy primitive-semantics entry
                         [signatures (list (struct-copy primitive-signature signature
                                             [results '(values any any)]))])))])
    (define rewrites (make-primitive-literal-accessor-rewrite-table (hash-set primitive-semantics-table key mutant)))
    (check-false (primitive-literal-accessor-rewrite? key (lambda () #t) #:rewrites rewrites))))

(test-case "same-named provider and FFI calls keep their own bindings"
  ;; check-exclusions! : -> void?
  ;;   Assert that the core fold and result proof leave these calls alone.
  (define (check-exclusions!)
    (check-false (compiler:single-valued-primitive? 'caaar))
    (check-not-false (memq 'cddr (flatten (simplify '(lambda () (cddr '(a b . z))) 2 'metadata)))))
  (parameterize ([current-provider-owned-primitive-aliases (seteq 'cddr 'caaar)])
    (check-exclusions!))
  (dynamic-wind
    void
    (lambda ()
      (parameterize ([current-ffi-foreigns (list (foreign 'cddr "probe" "foreignTail" '(value) '(value))
                                              (foreign 'caaar "probe" "foreignHead" '(value) '(value)))])
        (compiler:reset-ffi-primitives)
        (check-exclusions!)))
    compiler:reset-ffi-primitives))
