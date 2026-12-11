#lang racket/base

(require (only-in "support/primitive-reflection-reference.rkt"
                  enable-primitive-reflection-reference!))
(enable-primitive-reflection-reference!)

(require rackunit racket/list racket/set
         (only-in racket/base [byte-ready? renamed-byte-ready?]
                  [get-output-bytes renamed-get-output-bytes]
                  [port-next-location renamed-port-next-location]
                  [read-bytes-line renamed-read-bytes-line]
                  [peek-bytes-avail! renamed-peek-bytes-avail!])
         (only-in webracket/primitives [read-bytes-line hosted-read-bytes-line])
         (only-in webracket [read-bytes-line bootstrap-read-bytes-line])
         (only-in webracket/base [read-bytes-line base-read-bytes-line])
         (only-in webracket/full/main [read-bytes-line full-read-bytes-line])
         (only-in webracket/private/for [read-bytes-line staged-read-bytes-line])
         "support/primitive-port-cases.rkt"
         "support/primitive-bulk-port-cases.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-arity.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-single-result.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-boolean-result.rkt"
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-ffi-foreigns current-provider-owned-primitive-aliases)
         (only-in "../pkgs/webracket-lib/compiler/private/structs.rkt" foreign variable)
         (prefix-in compiler: (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                                      parse unexpand simplify-LFE unparse-all unparse-LFE reset-counter!
                                      primitive-arity primitive-arity/legacy
                                      single-valued-primitive? single-valued-primitive?/legacy
                                      boolean-valued-primitive? foldable? discardable-primitive-call?
                                      repeatable-comparison-primitive? reset-ffi-primitives))
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand))

(module foreign-provider racket/base
  (provide foreign-byte-ready?)
  (define (byte-ready?) 'foreign)
  (define foreign-byte-ready? #'byte-ready?))
(require (submod "." foreign-provider))

(test-case "54 arities agree, 53 calls return one value and 15 of those return a boolean"
  (check-equal? (length port-arities) 26)
  (check-equal? (length port-single-refinements) 16)
  (check-equal? (length port-boolean-primitives) 8)
  (check-equal? (length bulk-port-arities) 28)
  (check-equal? (length bulk-port-single-refinements) 21)
  (check-equal? (length bulk-port-boolean-primitives) 7)
  (define single-refinements (append port-single-refinements bulk-port-single-refinements))
  (define boolean-primitives (append port-boolean-primitives bulk-port-boolean-primitives))
  (for ([spec (in-list (append port-arities bulk-port-arities))])
    (define name  (car spec))
    (define arity (cdr spec))
    (define key   (list 'core name))
    (define label (symbol->string name))
    (define single? (not (eq? name 'port-next-location)))
    (define legacy-single? (and single? (not (memq name single-refinements))))
    (define boolean? (and (memq name boolean-primitives) #t))
    (check-equal? (compiler:primitive-arity/legacy name) arity label)
    (check-equal? (compiler:single-valued-primitive?/legacy name) legacy-single? label)
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-arity-mode mode]
                     [current-primitive-single-result-mode mode]
                     [current-primitive-boolean-result-mode mode])
        (check-equal? (compiler:primitive-arity name) arity label)
        (check-equal? (compiler:single-valued-primitive? name)
                      (if (eq? mode 'metadata) single? legacy-single?) label)
        (check-equal? (compiler:boolean-valued-primitive? name)
                      (and (eq? mode 'metadata) boolean?) label)))
    (check-false (compiler:foldable? name) label)
    (check-false (compiler:repeatable-comparison-primitive? name) label)
    (for ([count '(0 1 2 3 4 5 6 7)])
      (check-false (compiler:discardable-primitive-call? name count) label))
    (define (unexpected-legacy) (error 'port-migration "unexpected legacy lookup for ~s" key))
    (parameterize ([current-primitive-arity-mode 'metadata]
                   [current-primitive-single-result-mode 'metadata]
                   [current-primitive-boolean-result-mode 'metadata])
      (check-equal? (primitive-arity-ref key unexpected-legacy) arity label)
      (when single? (check-true (primitive-single-result-ref key unexpected-legacy) label))
      (when boolean? (check-true (primitive-boolean-result-ref key unexpected-legacy) label)))
    (printf "port ~a: arity ~s, single ~s -> ~s, boolean #f -> ~s\n"
            name arity legacy-single? single? boolean?)))

(test-case "the port result refinements only allow an unknown legacy result to become known"
  (parameterize ([current-primitive-single-result-mode 'compare])
    (for ([name '(port-commit-peeked write-bytes-avail-evt write-bytes-avail/enable-break)])
      (define key (list 'core name))
      (check-false (compiler:single-valued-primitive?/legacy name))
      (check-false (primitive-single-result-ref key (lambda () #f)))
      (check-exn #rx"result disagreement"
                 (lambda () (primitive-single-result-ref key (lambda () #t) #:results (hash key #f)))))))

;; simplify : datum? symbol? -> datum?
;;   Observe one simplifier pass under the selected result policy.
(define (simplify source mode)
  (parameterize ([current-primitive-arity-mode 'compare]
                 [current-primitive-single-result-mode mode])
    (compiler:reset-counter!)
    (define input (compiler:parse (compiler:unexpand (topexpand (datum->syntax #f source)))))
    (compiler:unparse-all (compiler:unparse-LFE (compiler:simplify-LFE input)))))

(test-case "the new single-result proofs forward a call and preserve the three-value check"
  (for ([name (in-list (append port-single-refinements bulk-port-single-refinements))])
    (define bulk (assq name bulk-port-arities))
    (define arity (and bulk (cdr bulk)))
    (define args (take '(p q r) (cond [(pair? arity) (car arity)] [arity arity] [else 1])))
    (define source `(lambda ,args (let ([result (,name ,@args)]) result)))
    (define prior (simplify source 'legacy))
    (define label (symbol->string name))
    (check-not-false (memq 'let-values (flatten prior)) label)
    (check-equal? (simplify source 'compare) prior label)
    (check-equal? (simplify source 'metadata) `(#%expression (λ ,args (,name ,@args))) label))
  (define multi '(lambda (p) (let ([result (port-next-location p)]) result)))
  (define prior (simplify multi 'legacy))
  (check-not-false (memq 'let-values (flatten prior)))
  (check-equal? (simplify multi 'compare) prior)
  (check-equal? (simplify multi 'metadata) prior))

(test-case "renamed core port bindings remain distinct from provider and FFI names"
  (check-equal? (compiler:primitive-arity #'renamed-byte-ready?) '(0 1))
  (check-true (compiler:single-valued-primitive? #'renamed-byte-ready?))
  (check-true (compiler:boolean-valued-primitive? #'renamed-byte-ready?))
  (check-equal? (compiler:primitive-arity #'renamed-get-output-bytes) '(1 2 3 4))
  (check-true (compiler:single-valued-primitive? #'renamed-get-output-bytes))
  (check-equal? (compiler:primitive-arity #'renamed-port-next-location) 1)
  (check-false (compiler:single-valued-primitive? #'renamed-port-next-location))
  (check-equal? (compiler:primitive-arity #'renamed-read-bytes-line) '(0 1 2))
  (check-true (compiler:single-valued-primitive? #'renamed-read-bytes-line))
  (check-equal? (compiler:primitive-arity #'renamed-peek-bytes-avail!) '(2 3 4 5 6))
  (check-true (compiler:single-valued-primitive? #'renamed-peek-bytes-avail!))
  (define (check-ineligible id)
    (check-false (compiler:primitive-arity id))
    (check-false (compiler:single-valued-primitive? (variable id)))
    (check-false (compiler:boolean-valued-primitive? (variable id))))
  (check-ineligible foreign-byte-ready?)
  (parameterize ([current-provider-owned-primitive-aliases (seteq 'byte-ready?)])
    (check-ineligible #'renamed-byte-ready?))
  (dynamic-wind
    void
    (lambda ()
      (parameterize ([current-ffi-foreigns (list (foreign 'byte-ready? "probe" "foreignByteReady" '(value) '(value)))])
        (compiler:reset-ffi-primitives)
        (check-equal? (compiler:primitive-arity 'byte-ready?) 1)
        (check-ineligible #'renamed-byte-ready?)))
    compiler:reset-ffi-primitives))

(test-case "the host languages and iteration provider read raw byte lines"
  (for ([id (list #'hosted-read-bytes-line #'bootstrap-read-bytes-line
                  #'base-read-bytes-line #'full-read-bytes-line)])
    (check-true (free-identifier=? id #'renamed-read-bytes-line)))
  (for ([read-line (in-list (list hosted-read-bytes-line bootstrap-read-bytes-line base-read-bytes-line
                                 full-read-bytes-line staged-read-bytes-line))])
    (define p (open-input-bytes (bytes 65 255 128 10 90)))
    (check-equal? (read-line p 'linefeed) (bytes 65 255 128))
    (check-equal? (read-byte p) 90)))
