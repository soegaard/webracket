#lang racket/base

(require (only-in "support/primitive-reflection-reference.rkt"
                  enable-primitive-reflection-reference!))
(enable-primitive-reflection-reference!)

(require racket/list racket/set rackunit
         "support/primitive-list-call-cases.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-list-result.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-single-result.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-semantics.rkt"
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-debug-allocations? current-debug-procedures?
                  current-ffi-foreigns current-provider-owned-primitive-aliases)
         (only-in "../pkgs/webracket-lib/compiler/private/structs.rkt" foreign)
         (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                  parse unexpand simplify-LFE unparse-all unparse-LFE reset-ffi-primitives
                  single-valued-primitive? single-valued-primitive?/legacy)
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand))

(define calls (make-primitive-list-call-table primitive-semantics-table))

;; simplify : datum? positive-integer? symbol? -> datum?
;;   Return the simplified form under the requested list-result policy.
(define (simplify source passes mode)
  (parameterize ([current-primitive-list-result-mode mode])
    (define input (parse (unexpand (topexpand (datum->syntax #f source)))))
    (unparse-all
     (unparse-LFE
      (for/fold ([tree input]) ([_ (in-range passes)]) (simplify-LFE tree))))))

(test-case "all thirteen folds agree with the baseline under both paths"
  (define shapes
    (for/list ([row (in-list list-call-fold-examples)])
      (list (list 'core (car row)) (sub1 (length (cadr row))))))
  (check-equal? (length shapes) 13)
  (check-equal? (list->set (hash-keys calls)) (list->set shapes))
  (for* ([debug? '(#f #t)] [passes '(1 2)])
    (parameterize ([current-debug-allocations? debug?] [current-debug-procedures? debug?])
      (for ([row (in-list list-call-fold-examples)])
        (define source `(lambda (x) ,(cadr row)))
        (define before (simplify source passes 'legacy))
        (when (= passes 1)
          (check-equal? before `(#%expression (λ (x) ,(caddr row))) (format "~s" source)))
        (for ([mode '(compare metadata)])
          (check-equal? (simplify source passes mode) before (format "~s ~a" source mode)))
        (when (and (not debug?) (= passes 1))
          (printf "list-call fold ~s agrees: ~s\n" (cadr row) before))))))

(test-case "unknown operands, comparators and unrelated bindings retain their calls"
  (define controls
    '((append (lambda (f) (append (f))))
      (append (lambda (x) (append x 'tail)))
      (list* (lambda (f) (list* (f))))
      (member (lambda (f) (member (f) '())))
      (member (lambda (x) (member x '(needle))))
      (member (lambda (x) (member x '() 17)))
      (assoc (lambda (x) (assoc x '() (lambda (only) #t))))
      (remove (lambda (x cmp) (remove x '() cmp)))
      (memf (lambda (x) (memf x '())))
      (member (lambda (member x) (member x '())))
      (append (lambda (append) (append)))))
  (for* ([example (in-list controls)] [passes '(1 2)])
    (define source (cadr example))
    (define before (simplify source passes 'legacy))
    ;; A shadowed name also occurs in the lambda's formals. Inspect the body.
    (check-not-false (memq (car example) (flatten (caddr (cadr before)))) (format "~s" source))
    (for ([mode '(compare metadata)])
      (check-equal? (simplify source passes mode) before (format "~s ~a" source mode)))))

(test-case "provider ownership and FFI collisions bypass the core folds"
  (define source '(lambda (x) (member x '())))
  (parameterize ([current-provider-owned-primitive-aliases (seteq 'member)])
    (check-not-false (memq 'member (flatten (simplify source 2 'metadata)))))
  (dynamic-wind
    void
    (lambda ()
      (parameterize ([current-ffi-foreigns (list (foreign 'member "probe" "foreignMember"
                                                         '(value value) '(value)))])
        (reset-ffi-primitives)
        (check-not-false (memq 'member (flatten (simplify source 2 'metadata))))))
    reset-ffi-primitives))

(test-case "a declaration must supply the reviewed binding, call shape and rewrite"
  (define key '(core member))
  (define entry (primitive-semantics-ref primitive-semantics-table key))
  (define signature (car (primitive-semantics-signatures entry)))
  (define (previous) '(constant #f))
  (for ([edited (in-list
                 (list (struct-copy primitive-semantics entry [rewrites '()])
                       (struct-copy primitive-semantics entry [lowering 'not])
                       (struct-copy primitive-semantics entry [binding '(provider racket/list member)])
                       (struct-copy primitive-semantics entry
                         [signatures
                          (list (struct-copy primitive-signature signature
                                  [results '(values any any)]))])))])
    (define projected (make-primitive-list-call-table (hash-set primitive-semantics-table key edited)))
    (check-false (primitive-list-call-result-ref key 2 #t previous #:calls projected))
    (parameterize ([current-primitive-list-result-mode 'compare])
      (check-exn #rx"call disagreement"
                 (lambda () (primitive-list-call-result-ref key 2 #t previous #:calls projected)))))
  (check-false (primitive-list-call-result-ref key 2 #f (lambda () #f)))
  (check-false (primitive-list-call-result-ref key 3 #t (lambda () #f)))
  (check-false (primitive-list-call-result-ref '(provider racket/list member) 2 #t (lambda () #f))))

(test-case "only the eight reviewed normal-result proofs refine the legacy decisions"
  (check-equal? (length list-call-result-refinements) 8)
  (for ([name (in-list list-call-primitives)])
    (define legacy (single-valued-primitive?/legacy name))
    (check-equal? legacy (and (memq name '(memq memv)) #t))
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-single-result-mode mode])
        (check-equal? (single-valued-primitive? name) (or legacy (eq? mode 'metadata)))))
    (printf "list-call result ~s: legacy ~s, metadata ~s\n" name legacy (single-valued-primitive? name)))
  (parameterize ([current-provider-owned-primitive-aliases (seteq 'append 'member)])
    (check-false (single-valued-primitive? 'append))
    (check-false (single-valued-primitive? 'member))))

(test-case "both missed trivial-let optimizations retain the complete call"
  (for* ([debug? '(#f #t)] [passes '(1 2)])
    (parameterize ([current-debug-allocations? debug?] [current-debug-procedures? debug?])
      (for ([source (in-list (list append-result-repro member-result-repro))]
            [expected '((#%expression (λ (xs) (append xs '(end))))
                        (#%expression (λ (needle xs) (member needle xs))))])
        (define before
          (parameterize ([current-primitive-single-result-mode 'legacy])
            (simplify source passes 'legacy)))
        (check-not-false (memq 'let-values (flatten before)))
        (parameterize ([current-primitive-single-result-mode 'compare])
          (check-equal? (simplify source passes 'compare) before))
        (define after
          (parameterize ([current-primitive-single-result-mode 'metadata])
            (simplify source passes 'metadata)))
        (check-equal? after expected)
        (when (and (not debug?) (= passes 1))
          (printf "list-call repro ~s\n  legacy: ~s\n  metadata: ~s\n" source before after))))))
