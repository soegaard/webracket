#lang racket

(require rackunit
         "support/primitive-padded-call-catalog.rkt"
         (only-in "../pkgs/webracket-lib/compiler/compiler.rkt" comp primitive-inline-spec-ref primitive-inline-spec-kind)
         (only-in "../pkgs/webracket-lib/compiler/private/primitive-optional-call.rkt"
                  primitive-padded-call-arities check-padded-wasm-entry!)
         (only-in "../pkgs/webracket-lib/compiler/private/primitive-semantics.rkt" parse-primitive-semantics
                  primitive-semantics-registry-lowerings default-primitive-semantics-registry
                  primitive-semantics-ref primitive-semantics-table primitive-semantics-arity
                  primitive-semantics-wasm-call)
         (only-in "../pkgs/webracket-lib/compiler/private/primitive-inventory.rkt" core-primitive-registration-names)
         (only-in "../pkgs/webracket-lib/compiler/runtime-wasm/runtime-helper-index.rkt" runtime-helper-index)
         (only-in "../pkgs/webracket-lib/compiler/runtime-wasm/core-helper.rkt" core-runtime-helper-form)
         (only-in "../pkgs/webracket-lib/compiler/private/wasm-utils.rkt" $)
         "../pkgs/webracket-lib/compiler/private/parameters.rkt"
         (only-in "../pkgs/webracket-lib/compiler/runtime-wasm.rkt"
                  split-runtime-modules-program split-runtime-modules-core-module)
         (only-in "../pkgs/webracket-lib/compiler/runtime-wasm/core/procedures.rkt"
                  primitive-arity->shape shape->invoker))

;; Independent observations from the original inliner and runtime invokers.
(define cases
  (for*/list ([group (in-list padded-call-groups)] [name (in-list (drop group 4))])
    (list name (first group) (second group) (third group))))

;; subforms : any/c procedure? -> list?
;;   Collect matching Wasm forms, including forms nested in a recursive type group.
(define (subforms tree matches?)
  (cond
    [(not (pair? tree)) '()]
    [(matches? tree) (list tree)]
    [else (append-map (lambda (item) (subforms item matches?)) tree)]))

;; probe-forms : -> datum?
;;   Emit a direct and a tail call for every accepted argument count.
(define (probe-forms)
  `(list
    ,@(for*/list ([row (in-list cases)]
                  [count (in-list (second row))]
                  [tail? '(#f #t)])
        (define call (cons (first row) (range 1 (add1 count))))
        `(lambda () ,(if tail? call `(begin0 ,call (js-log "after")))))
    ,@(map first cases)))

;; probe-calls : list? -> hash?
;;   Collect the calls in the probe lambdas and exclude incidental bootstrap calls.
(define (probe-calls module)
  (for*/fold ([calls (hasheq)]) ([f (in-list (cdr module))]
                                 #:when (match f [`(func ,(? symbol? id) ,_ ...)
                                                  (string-prefix? (symbol->string id) "$label.")]
                                                 [_ #f])
                                 [call (in-list (subforms f (lambda (item) (memq (car item) '(call return_call)))))])
    (hash-update calls (second call) (lambda (ls) (cons call ls)) '())))

(module+ test
  (test-case "every optional candidate has a reviewed convention"
    (define candidates
      (for/seteq ([name (in-list core-primitive-registration-names)]
                  #:do [(define arity (primitive-semantics-arity
                                      (primitive-semantics-ref primitive-semantics-table (list 'core name))))
                        (define spec (primitive-inline-spec-ref name))]
                  #:when (or (and (pair? arity) (pair? (cdr arity)))
                             (and spec (memq (primitive-inline-spec-kind spec) '(optional optional/default optional-rest)))
                             ;; Cross-check registered named optional entries even if a declaration or inliner is missing.
                             (and (hash-has-key? runtime-helper-index ($ name))
                                  (for/or ([part (in-list (cddr (core-runtime-helper-form runtime-helper-index ($ name))))])
                                    (match part [`(type ,id) (regexp-match? #rx"^\\$Prim([0-9][0-9]+|4-11)$" (symbol->string id))]
                                                [_ #f])))))
        name))
    (define exceptions
      '(;; Bounded rest lists, including the exact-width syntax-error helper.
        bytes-convert call-with-output-file call-with-output-file* do-raise-syntax-error fx-/wraparound
        instance-set-variable-value! instance-variable-value log-message make-input-port make-output-port
        peek-bytes-avail! peek-bytes-avail!* unsafe-fx-/wraparound with-output-to-file
        ;; Concrete defaults.
        hash->list hash-for-each hash-keys hash-map hash-map/copy hash-values instantiate-linklet
        make-treelist number->string procedure-arity-includes? raise string-join string-replace struct->list
        struct-type-property-predicate-procedure? treelist-index-of treelist-member?
        ;; Overloaded formals, direct-only entries, exceptional arities, shifted slots, and a specialized entry.
        atan check-list random inclusive-range s-exp->fasl peek-bytes peek-string range range-proc vector-member))
    (check-equal? candidates (list->seteq (append (map first cases) exceptions))))
  (define split
    (parameterize ([current-split-runtime? #t] [current-enable-simplify? #f]
                   [current-frontend-cache-enabled? #f])
      (comp (datum->syntax #f (probe-forms)))))
  (define program (split-runtime-modules-program split))
  (define core (split-runtime-modules-core-module split))
  (define combined
    (parameterize ([current-split-runtime? #f] [current-enable-simplify? #f]
                   [current-frontend-cache-enabled? #f])
      (comp (datum->syntax #f (probe-forms)))))
  (define split-calls (probe-calls program))
  (define combined-calls (probe-calls combined))
  (for ([row (in-list cases)])
    (match-define (list name arities shape type) row)
    (define target ($ name))
    (define width (last arities))
    (test-case (format "~a direct and tail Wasm calls" name)
      (define calls (hash-ref split-calls target '()))
      (define monolithic (hash-ref combined-calls target '()))
      (check-equal? (length monolithic) (length calls))
      (check-equal? (length calls) (* 2 (length arities)))
      (for* ([n (in-list arities)] [op '(call return_call)])
        (define operands
          (append (for/list ([v (in-range 1 (add1 n))]) `(ref.i31 (i32.const ,(* 2 v))))
                  (make-list (- width n) '(global.get $missing))))
        (define expected (list* op target operands))
        (check-not-false (member expected calls) (format "~s" expected))
        (check-not-false (member expected monolithic) (format "monolithic ~s" expected))
        (printf "call ~s\n" expected)))
    (test-case (format "~a runtime definition, split import and procedure invoker" name)
      ;; function-in : list? symbol? -> (or/c list? #f)
      ;;   Find the emitted function or its inline import by Wasm identifier.
      (define (function-in module id)
        (for/first ([form (in-list (cdr module))]
                    #:when (match form [`(func ,(== id) ,_ ...) #t] [_ #f]))
          form))
      (define invoker-name ($ (shape->invoker shape)))
      (define definition (function-in core target))
      (define imported (function-in program target))
      (check-not-false (member `(type ,type) definition))
      (check-not-false (member `(type ,type) imported))
      (check-not-false (member `(import "core" ,(symbol->string target)) imported))
      (check-equal? (hash-ref primitive-padded-call-arities name) arities)
      (check-equal? (primitive-arity->shape name arities) shape)
      (define invoker (function-in core invoker-name))
      (check-padded-wasm-entry! name arities (cdr core) definition invoker)
      (check-padded-wasm-entry! name arities (cdr program) imported invoker)
      (check-padded-wasm-entry! name arities (cdr combined) (function-in combined target)
                                (function-in combined invoker-name))
      (printf "entry ~a arity ~s invoker ~a type ~a\n" name arities shape type)
      (when (eq? name 'port-commit-peeked)
        ;; The bounded rest-list type has the same four parameter types.
        (check-exn #rx"disagrees with invoker target"
                   (lambda () (check-padded-wasm-entry! name arities (cdr core)
                                                        (subst-type definition type '$Prim>=3) invoker)))
        (check-exn #rx"missing or unresolved"
                   (lambda () (check-padded-wasm-entry! name arities (cdr core)
                                                        (remove `(type ,type) definition) invoker)))
        (check-exn #rx"signature disagrees"
                   (lambda () (check-padded-wasm-entry! name arities (cdr core)
                                                        (subst-type imported type '$Prim1) invoker)))
        (check-exn #rx"signature disagrees"
                   (lambda () (check-padded-wasm-entry! name arities (cdr core)
                                                        (remove '(result (ref eq)) definition) invoker)))
        (check-exn #rx"procedure arity" (lambda () (primitive-arity->shape name '(2 3 4)))))))
  (test-case "padding is opt-in and requires consecutive positional prefixes of the same core binding"
    (check-equal? (sort (hash-keys primitive-padded-call-arities) symbol<?)
                  (sort (map first cases) symbol<?))
    (define manual-lowerings (primitive-semantics-registry-lowerings default-primitive-semantics-registry))
    (for ([row (in-list cases)]) (check-false (hash-has-key? manual-lowerings (first row))))
    (check-false (hash-has-key? primitive-padded-call-arities 'instance-set-variable-value!))
    (check-equal? (primitive-arity->shape 'instance-set-variable-value! '(3 4)) 41)
    (check-false (primitive-arity->shape 'unregistered (range 1 8)))
    (check-false (primitive-arity->shape 'unregistered (range 4 12)))
    (define (parse binding lowering formals [convention 'pad-missing] . options)
      (parse-primitive-semantics
       'probe `([binding ,binding] [lowering ,lowering] [wasm-call ,convention ,@options] [signatures ,@formals])))
    (define valid '([() -> unknown] [([x any]) -> unknown]))
    (check-not-exn (lambda () (parse '(core probe) 'probe (reverse valid))))
    (check-equal? (primitive-semantics-wasm-call
                   (parse '(core probe) 'probe valid 'pad-missing '#:arity-error 'runtime))
                  'pad-missing/runtime-arity)
    (check-exn #rx"unknown Wasm"
               (lambda () (parse '(core probe) 'probe valid 'pad-missing '#:arity-error 'unrecognized)))
    (check-exn #rx"matching core" (lambda () (parse '(provider sample probe) 'probe valid)))
    (check-exn #rx"matching core" (lambda () (parse '(core probe) 'other valid)))
    (check-exn #rx"unknown Wasm" (lambda () (parse '(core probe) 'probe valid 'guess)))
    (for ([bad (in-list '(([() -> unknown])
                          ([() -> unknown] [([x any] #:rest [rest any]) -> unknown])
                          ([() -> unknown] [([x any]) -> unknown [keywords [#:k k any optional]]])
                          ([() -> unknown] [([x any] [y any]) -> unknown])
                          ([([x any]) -> unknown] [([x boolean] [y any]) -> unknown])
                          ([([end any]) -> unknown] [([start any] [end any]) -> unknown])))])
      (check-exn #rx"pad-missing" (lambda () (parse '(core probe) 'probe bad)))))
  (test-case "direct calls outside the declared range retain their arity diagnostics"
    (for ([simplify? '(#f #t)])
      (parameterize ([current-split-runtime? #t] [current-frontend-cache-enabled? #f]
                     [current-enable-simplify? simplify?])
        (for* ([g (in-list padded-call-groups)] [name (in-list (drop g 4))]
               [n (in-list (list (sub1 (caar g)) (add1 (last (car g)))))] #:when (>= n 0))
          (define call (cons name (make-list n 1)))
          (define (compile-call) (comp (datum->syntax #f `(lambda () ,call))))
          (cond
            [(eq? (fourth g) 'compile)
             (check-exn #rx"too (many|few) arguments" compile-call (~s call))]
            [else
             (define program (split-runtime-modules-program (compile-call)))
             (define raised
               (subforms program (lambda (f) (match f [`(call $primitive-invoke:raise-arity-error ,_ ,_) #t] [_ #f]))))
             (check-not-equal? raised '() (~s call))]))))))

;; subst-type : list? symbol? symbol? -> list?
;;   Replace a function's explicit Wasm type for an inconsistent-entry fixture.
(define (subst-type function old new)
  (for/list ([part (in-list function)]) (if (equal? part `(type ,old)) `(type ,new) part)))
