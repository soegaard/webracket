#lang racket

;; Stable independent-unit names must retain the compiler-owned roles that
;; authorize startup optimizations. No generated label is fixed by this test.
(require rackunit
         (only-in "../pkgs/webracket-lib/compiler/compiler.rkt" comp)
         "../pkgs/webracket-lib/compiler/private/parameters.rkt"
         "../pkgs/webracket-lib/compiler/webify/module-composer.rkt")

;; matching : (datum? -> boolean?) datum? -> list?
;;   Collect folded instructions matching a predicate.
(define (matching predicate form)
  (append (if (predicate form) (list form) '())
          (if (pair? form)
              (append (matching predicate (car form)) (matching predicate (cdr form)))
              '())))

;; primitive-wrapper? : datum? -> boolean?
;;   Find cell constructor/read wrappers from their payload, not their labels.
(define (primitive-wrapper? form)
  (match form
    [`(func ,_ ,_ ...)
     (pair? (matching (lambda (x)
                       (match x
                         [`(return_call ,(or '$module-variable-make '$module-variable-ref
                                            '$module-variable-ref/no-check) ,_) #t]
                         [_ #f])) form))]
    [_ #f]))

(for* ([allocations? '(#f #t)] [procedures? '(#f #t)])
  (test-case (format "independent binding roles: allocations ~a; procedures ~a" allocations? procedures?)
    (define roles (make-hasheq))
    (define names (for/list ([i (in-range 16)]) (string->symbol (format "alias~a" i))))
    (define spec
      (webify-linklet-slice-spec
       'probe
       `(linklet () ,names ,@(for/list ([name names]) `(define-values (,name) (cons ',name '()))))
       '()))
    (define forms (webify-lower-independent-linklet spec #:binding-roles roles))
    (check-equal? (count (lambda (r) (eq? r 'initializer)) (hash-values roles)) 1)
    (check-equal? (count (lambda (r) (eq? r 'cell)) (hash-values roles)) 16)
    (check-equal? (count (lambda (r) (eq? r 'value)) (hash-values roles)) 16)
    ;; Process workers serialize the metadata. It must still match lowered symbols.
    (define recovered (call-with-input-string (format "~s" roles) read))
    (check-equal? recovered (make-immutable-hasheq (hash->list roles)))
    (define (generate metadata)
      (parameterize ([current-enable-simplify? #f] [current-frontend-cache-enabled? #f]
                     [current-debug-allocations? allocations?] [current-debug-procedures? procedures?]
                     [current-module-unit-interface (hasheq 'binding-roles metadata)])
        (comp (datum->syntax #f forms))))
    ;; Reproduce the old lost-role path and compare the actual generated code.
    (define before (generate (hasheq)))
    (define after (generate recovered))
    ;; wrapper-exports : datum? -> hash?
    ;;   Follow a checked entry to its private scalar body when present.
    (define (wrapper-exports mod)
      (define bodies (list->seteq (map second (matching primitive-wrapper? mod))))
      (for/hasheq ([f (in-list (cdr mod))]
                   #:when (match f
                            [`(func ,name (export ,_) ,_ ... (return_call ,callee ,_ ...))
                             (or (set-member? bodies name) (set-member? bodies callee))]
                            [`(func ,name (export ,_) ,_ ...) (set-member? bodies name)]
                            [_ #f]))
        (values (second f) (third f))))
    (define exports (wrapper-exports before))
    (check-true (>= (hash-count exports) 32))
    (check-equal? (wrapper-exports after) exports
                  "exports and debug identities stay intact")
    (define labels
      (list->seteq (append (hash-keys exports) (map second (matching primitive-wrapper? before)))))
    (define (wrapper-call? x)
      (match x [`(call ,callee ,_ ...) (set-member? labels callee)] [_ #f]))
    (check-true (>= (length (matching wrapper-call? before)) 32) "confirmed lost-role repro")
    (check-equal? (matching wrapper-call? after) '() "proven cell wrappers are bypassed")
    (define (prefill? x)
      (match x [`(local.set ,_ (ref.i31 (i32.const 79))) #t] [_ #f]))
    (check-true (< (length (matching prefill? after)) (length (matching prefill? before))))
    ;; Closed functions need no environment even when binding roles are absent.
    ;; Restrict this check to lifted labels, excluding the runtime's own closures.
    (for ([mod (in-list (list before after))])
      (define lifted
        (for/list ([form (in-list (cdr mod))]
                   #:when (match form
                            [`(func ,name ,_ ...) (regexp-match? #rx"^\\$label[.]" (~a name))]
                            [_ #f]))
          form))
      (check-not-equal? lifted '())
      (check-equal? (matching (lambda (x) (equal? x '(local $free (ref $Free)))) lifted) '())
      (check-equal? (matching (lambda (x) (match x [`(local.set $free ,_) #t] [_ #f]))
                              lifted)
                    '()))
    ;; The initializer role authorizes prefill removal. Cell roles separately
    ;; authorize bypassing the corresponding constructor calls in the entry helper.
    (define without-initializer
      (for/hasheq ([(name role) (in-hash recovered)] #:unless (eq? role 'initializer)) (values name role)))
    (define partial (generate without-initializer))
    (check-equal? (length (matching prefill? partial)) (length (matching prefill? before)))
    (check-equal? (matching wrapper-call? partial) '())
    (define cell (for/first ([(name role) (in-hash recovered)] #:when (eq? role 'cell)) name))
    (check-true (pair? (matching wrapper-call? (generate (hash-remove recovered cell)))))))

(test-case "opaque dependency cells have roles, user spellings do not"
  (define roles (make-hasheq))
  (webify-lower-independent-linklet
   (webify-linklet-slice-spec 'consumer
                             '(linklet ((imported)) (wr-unit-user webify-linklet-proc$1)
                                (define-values (wr-unit-user) imported)
                                (define-values (webify-linklet-proc$1) (lambda () imported)))
                             '(((imported provider imported))))
   #:binding-roles roles)
  (check-eq? (hash-ref roles (webify-module-cell-id 'provider 'imported)) 'cell)
  (check-false (hash-has-key? roles 'wr-unit-user))
  (check-false (hash-has-key? roles 'webify-linklet-proc$1)))
