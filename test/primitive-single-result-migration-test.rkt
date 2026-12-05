#lang racket

(require rackunit
         "support/constructor-call-cases.rkt"
         "support/unary-predicate-cases.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-single-result.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-semantics.rkt"
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-ffi-foreigns current-provider-owned-primitive-aliases)
         (only-in "../pkgs/webracket-lib/compiler/private/structs.rkt" foreign variable)
         (prefix-in compiler: (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                                      single-valued-primitive? single-valued-primitive?/legacy
                                      reset-ffi-primitives simplify-primitive-identifier
                                      parse unexpand simplify-LFE unparse-all unparse-LFE))
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand))

(module foreign-provider racket/base
  (provide not-id)
  (define (not x) (values x x))
  (define not-id #'not))
(require (submod "." foreign-provider)
         (only-in racket/base [not renamed-not] [fixnum? renamed-fixnum?]
                  [make-vector renamed-make-vector] [box renamed-box]
                  [current-output-port renamed-port] [vector-ref renamed-vector-ref]))

(define results (make-primitive-single-result-table primitive-semantics-table))

;; without-behavior : primitive-semantics? -> primitive-semantics?
;;   Remove non-result facts to ensure they cannot grant permission in this adapter.
(define (without-behavior entry)
  (struct-copy primitive-semantics entry
    [predicate 'unknown] [rewrites '()] [lowering 'unknown] [notes '()]
    [signatures
     (for/list ([signature (in-list (primitive-semantics-signatures entry))])
       (struct-copy primitive-signature signature
         [requirements '()]
         [behavior (primitive-behavior 'unknown 'unknown 'unknown 'unknown 'never)]))]))

(test-case "only the approved unconditional normal-result facts cross the adapter boundary"
  (define expected
    (append '(not fixnum? make-vector box current-output-port vector-ref)
            (map constructor-example-name constructor-examples)
            unary-predicate-names))
  (check-equal? (hash-count results) 37)
  (check-equal? (sort (hash-keys results) symbol<? #:key cadr)
                (sort (map (lambda (name) (list 'core name)) expected) symbol<? #:key cadr))
  (check-true (immutable? results))
  (check-true (andmap values (hash-values results)))
  (check-equal? (make-primitive-single-result-table
                (build-primitive-semantics-table (map without-behavior primitive-semantics-entries))) results)
  (define extra (parse-primitive-semantics 'future
                  '([binding (core future)] [signatures [() -> (values any)]])))
  (check-equal? (make-primitive-single-result-table
                (build-primitive-semantics-table (cons extra primitive-semantics-entries))) results)
  (check-exn #rx"missing approved declaration"
             (lambda () (make-primitive-single-result-table (hash-remove primitive-semantics-table '(core not))))))

(test-case "reviewed normal-result facts agree with the independent legacy answers"
  (for ([name (in-list primitive-single-result-pilot-names)] #:unless (eq? name 'vector-ref))
    (define legacy (compiler:single-valued-primitive?/legacy name))
    (check-true legacy)
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-single-result-mode mode])
        (check-equal? (primitive-single-result-ref (list 'core name) (lambda () legacy)) legacy)
        (check-equal? (compiler:single-valued-primitive? name) legacy)))
    (parameterize ([current-primitive-single-result-mode 'metadata])
      (check-true (primitive-single-result-ref (list 'core name) (lambda () (error 'legacy "unexpected reflection")))))
    (printf "single-result agreement ~s: legacy ~s, metadata ~s\n" name legacy (hash-ref results (list 'core name)))))

(test-case "false, unknown, conditional, and partial-signature claims cannot become proofs"
  (for ([result '((values) (values any any) unknown never (same-values xs) (values #:rest any))])
    (define wrong (parse-primitive-semantics 'not
                    `([binding (core not)] [signatures [(#:rest [xs any]) -> ,result]])))
    (define changed (make-primitive-single-result-table (hash-set primitive-semantics-table '(core not) wrong)))
    (check-false (hash-ref changed '(core not)))
    (parameterize ([current-primitive-single-result-mode 'compare])
      (check-exn #rx"result disagreement.*core not.*legacy #t, metadata #f"
                 (lambda () (primitive-single-result-ref '(core not) (lambda () #t) #:results changed))))
    (parameterize ([current-primitive-single-result-mode 'metadata])
      (check-false (primitive-single-result-ref '(core not) (lambda () (error 'legacy "unexpected fallback")) #:results changed)))
    (parameterize ([current-primitive-single-result-mode 'legacy])
      (check-true (primitive-single-result-ref '(core not) (lambda () #t) #:results changed))))
  (define partial (parse-primitive-semantics 'current-output-port
                    '([binding (core current-output-port)]
                      [signatures [() -> (values output-port)] [([port output-port]) -> unknown]])))
  (check-false (hash-ref (make-primitive-single-result-table
                         (hash-set primitive-semantics-table '(core current-output-port) partial))
                        '(core current-output-port)))
  (parameterize ([current-primitive-single-result-mode 'metadata])
    (check-true (primitive-single-result-ref '(core not) (lambda () (error 'legacy "unexpected reflection")))))
  (check-exn exn:fail:contract? (lambda () (current-primitive-single-result-mode 'typo))))

(test-case "renaming preserves identity; lexical, foreign and unbound references stay conservative"
  (for ([id (list #'renamed-not #'renamed-fixnum? #'renamed-make-vector #'renamed-box #'renamed-port #'renamed-vector-ref)]
        [name '(not fixnum? make-vector box current-output-port vector-ref)])
    (check-equal? (primitive-single-result-binding-key id compiler:simplify-primitive-identifier) (list 'core name))
    ;; The existing vector-ref refinement is visible only in metadata mode.
    (parameterize ([current-primitive-single-result-mode 'metadata])
      (check-true (compiler:single-valued-primitive? id))
      (check-true (compiler:single-valued-primitive? (variable id)))))
  (define lexical (let ([not (lambda (x) (values x x))]) (quote-syntax not #:local)))
  (for ([id (list not-id lexical (datum->syntax #f 'not))])
    (check-false (primitive-single-result-binding-key id compiler:simplify-primitive-identifier))
    (check-false (compiler:single-valued-primitive? id))
    (check-false (compiler:single-valued-primitive? (variable id))))
  (check-false (primitive-single-result-binding-key 'not compiler:simplify-primitive-identifier)))

(test-case "FFI overrides, provider aliases and parse resets cannot inherit a cached proof"
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-single-result-mode mode])
      (check-true (compiler:single-valued-primitive? 'not))
      (parameterize ([current-provider-owned-primitive-aliases (seteq 'not)])
        (check-false (compiler:single-valued-primitive? 'not))
        (check-false (compiler:single-valued-primitive? #'renamed-not)))
      (dynamic-wind
        void
        (lambda ()
          (for ([types '((value) ())])
            (parameterize ([current-ffi-foreigns (list (foreign 'not "probe" "foreignNot" '(value) types))])
              (compiler:reset-ffi-primitives)
              (check-false (compiler:single-valued-primitive? 'not))
              (check-false (compiler:single-valued-primitive? #'renamed-not)))))
        compiler:reset-ffi-primitives)
      (check-true (compiler:single-valued-primitive? 'not)))))

(test-case "non-adopted primitives retain legacy decisions, including the two deferred entries"
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-single-result-mode mode])
      (for ([name '(values call-with-values + car void apply)])
        (check-equal? (compiler:single-valued-primitive? name) (compiler:single-valued-primitive?/legacy name) (~a name)))
      (for ([key '(not (provider elsewhere not) (core values) (core call-with-values) (core future))])
        (define called? #f)
        (check-false (primitive-single-result-ref key (lambda () (set! called? #t) #f)))
        (check-true called?))))
  (check-false (compiler:single-valued-primitive? #f)))

(test-case "legacy, comparison and metadata produce the same simplified expressions"
  (for ([stx (list #'(lambda (x) (let ([r (not x)]) r))
                   #'(lambda (x) (let ([r (fixnum? x)]) r))
                   #'(lambda (n) (let ([r (make-vector n)]) r))
                   #'(lambda (x) (let ([r (box x)]) r))
                   #'(let ([r (current-output-port)]) r)
                   #'(lambda (p) (let ([r (current-output-port p)]) r))
                   #'(let ([r (box (values))]) r)
                   #'(let ([r (not (values 1 2))]) r)
                   #'(lambda (producer consumer) (let ([r (call-with-values producer consumer)]) r))
                   #'(lambda (box) (let ([r (box 7)]) r)))])
    (define input (compiler:parse (compiler:unexpand (topexpand stx))))
    (define outputs
      (for/list ([mode '(legacy compare metadata)])
        (parameterize ([current-primitive-single-result-mode mode])
          (compiler:unparse-all (compiler:unparse-LFE (compiler:simplify-LFE input))))))
    (check-equal? (cadr outputs) (car outputs) (~s (syntax->datum stx)))
    (check-equal? (caddr outputs) (car outputs) (~s (syntax->datum stx)))))
