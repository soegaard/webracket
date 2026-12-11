#lang racket

(require rackunit
         (only-in "../pkgs/webracket-lib/compiler/compiler.rkt" comp)
         (only-in "../pkgs/webracket-lib/compiler/private/primitive-optional-call.rkt"
                  primitive-padded-call-arities check-padded-wasm-entry!)
         (only-in "../pkgs/webracket-lib/compiler/private/primitive-semantics.rkt" parse-primitive-semantics)
         (only-in "../pkgs/webracket-lib/compiler/private/wasm-utils.rkt" $)
         "../pkgs/webracket-lib/compiler/private/parameters.rkt"
         (only-in "../pkgs/webracket-lib/compiler/runtime-wasm.rkt"
                  split-runtime-modules-program split-runtime-modules-core-module)
         (only-in "../pkgs/webracket-lib/compiler/runtime-wasm/core/procedures.rkt"
                  primitive-arity->shape shape->invoker))

;; Independent observations from the original inliner and runtime invokers.
(define cases
  '((port-progress-evt (0 1) 16 $Prim01)
    (port-commit-peeked (3 4) 15 $Prim34)
    (write-bytes (1 2 3 4) 20 $Prim14)))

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

(module+ test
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
  (for ([row (in-list cases)])
    (match-define (list name arities shape type) row)
    (define target ($ name))
    (define width (last arities))
    (test-case (format "~a direct and tail Wasm calls" name)
      (define calls
        (subforms program (lambda (f) (match f [`(,(or 'call 'return_call) ,(== target) ,_ ...) #t] [_ #f]))))
      (check-equal? (length calls) (* 2 (length arities)))
      (for* ([n (in-list arities)] [op '(call return_call)])
        (define operands
          (append (for/list ([v (in-range 1 (add1 n))]) `(ref.i31 (i32.const ,(* 2 v))))
                  (make-list (- width n) '(global.get $missing))))
        (define expected (list* op target operands))
        (check-not-false (member expected calls) (format "~s" expected))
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
    (check-false (hash-has-key? primitive-padded-call-arities 'instance-set-variable-value!))
    (check-equal? (primitive-arity->shape 'instance-set-variable-value! '(3 4)) 41)
    (define (parse binding lowering formals [convention 'pad-missing])
      (parse-primitive-semantics
       'probe `([binding ,binding] [lowering ,lowering] [wasm-call ,convention] [signatures ,@formals])))
    (define valid '([() -> unknown] [([x any]) -> unknown]))
    (check-not-exn (lambda () (parse '(core probe) 'probe (reverse valid))))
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
    (for ([call '((port-progress-evt 1 2) (port-commit-peeked 1 2) (port-commit-peeked 1 2 3 4 5)
                  (write-bytes) (write-bytes 1 2 3 4 5))])
      (check-exn #rx"too (many|few) arguments" (lambda () (comp (datum->syntax #f call)))))))

;; subst-type : list? symbol? symbol? -> list?
;;   Replace a function's explicit Wasm type for an inconsistent-entry fixture.
(define (subst-type function old new)
  (for/list ([part (in-list function)]) (if (equal? part `(type ,old)) `(type ,new) part)))
