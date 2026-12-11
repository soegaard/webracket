#lang racket

(require rackunit
         "support/unary-predicate-cases.rkt"
         "support/unary-comparison-cases.rkt"
         (only-in "support/primitive-positional-predicate-cases.rkt" positional-predicate-names)
         (only-in "support/primitive-comparison-call-cases.rkt" comparison-primitives)
         (only-in "support/primitive-mutability-predicate-cases.rkt" mutability-predicate-primitives)
         (only-in "support/primitive-hash-cases.rkt" hash-boolean-result-primitives)
         (only-in "support/primitive-unicode-cases.rkt" unicode-boolean-primitives)
         (only-in "support/primitive-numeric-predicate-cases.rkt" numeric-predicate-primitives)
         (only-in "support/primitive-elementary-math-cases.rkt" elementary-math-boolean-primitives)
         (only-in "support/primitive-fixnum-cases.rkt" fixnum-boolean-primitives)
         (only-in "support/primitive-flonum-cases.rkt" flonum-boolean-primitives)
         (only-in "support/primitive-text-cases.rkt" text-boolean-primitives)
         (only-in "support/primitive-port-cases.rkt" port-boolean-primitives)
         (only-in "support/primitive-bulk-port-cases.rkt" bulk-port-boolean-primitives)
         (only-in "support/primitive-path-cases.rkt" path-boolean-primitives)
         (only-in "support/primitive-treelist-cases.rkt" treelist-boolean-primitives)
         (only-in "support/primitive-hash-traversal-cases.rkt" hash-traversal-boolean-primitives)
         (only-in "support/primitive-exception-cases.rkt" exception-boolean-primitives)
         (only-in "support/primitive-source-location-cases.rkt" source-location-boolean-primitives)
         (only-in "support/primitive-structure-cases.rkt" structure-boolean-primitives)
         (only-in "support/primitive-procedure-cases.rkt" procedure-boolean-primitives)
         (only-in "support/primitive-date-time-cases.rkt" date-time-boolean-primitives)
         (only-in "support/primitive-runtime-resource-cases.rkt" runtime-resource-boolean-names)
         (only-in "support/primitive-synchronization-cases.rkt" synchronization-boolean-names)
         (only-in "../pkgs/webracket/primitives.rkt"
                  [treelist-empty? renamed-treelist-empty?] [hash-keys-subset? renamed-hash-keys-subset?]
                  [exn:fail:read? renamed-read-exception?]
                  [exn:fail:filesystem:missing-module? renamed-filesystem-missing?]
                  [srcloc? renamed-srcloc?] [identifier? renamed-identifier?])
         "../pkgs/webracket-lib/compiler/private/primitive-boolean-result.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-semantics.rkt"
         (only-in "../pkgs/webracket-lib/compiler/private/primitive-discard.rkt"
                  current-primitive-discard-mode)
         (only-in "../pkgs/webracket-lib/compiler/private/primitive-repeatability.rkt"
                  current-primitive-repeatability-mode)
         (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                  boolean-valued-primitive? reset-ffi-primitives simplify-primitive-identifier
                  simplify-LFE parse unexpand unparse-all unparse-LFE reset-counter!)
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-ffi-foreigns current-provider-owned-primitive-aliases
                  current-debug-allocations? current-debug-procedures?)
         (only-in "../pkgs/webracket-lib/compiler/private/structs.rkt" foreign variable)
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand))

(module foreign-provider racket/base
  (provide not-id fixnum-id pair-id)
  (define (not x) 'truthy)
  (define (fixnum? x) (values x x))
  (define not-id #'not)
  (define fixnum-id #'fixnum?)
  (define (pair? x) (values x x))
  (define pair-id #'pair?))
(require (submod "." foreign-provider)
         (only-in racket/base [not renamed-not] [fixnum? renamed-fixnum?] [path? renamed-path?]
                  [procedure? renamed-procedure?] [mpair? renamed-mpair?])
         (prefix-in unary: racket/base))

;; simplify-datum : syntax? [symbol?] [boolean?] -> datum?
;;   Observe one analysis policy with stable source bindings; default to metadata.
(define (simplify-datum source [mode 'metadata] [again? #f])
  (parameterize ([current-primitive-boolean-result-mode mode])
    (reset-counter!)
    (define once (simplify-LFE (parse (unexpand (topexpand source)))))
    (unparse-all (unparse-LFE (if again? (simplify-LFE once) once)))))

(test-case "repro: boolean results allow repeated not comparison to simplify"
  (define source #'(lambda (x) (boolean=? (not x) (not x))))
  (define legacy (simplify-datum source 'legacy))
  (define compared (simplify-datum source 'compare))
  (define candidate (simplify-datum source 'metadata))
  (printf "repeated not comparison legacy IR: ~s\nmetadata IR: ~s\n" legacy candidate)
  (check-not-false (member 'boolean=? (flatten legacy)))
  (check-equal? compared legacy)
  (check-false (member 'boolean=? (flatten candidate))))

(test-case "only the reviewed fixed boolean-result declarations cross the adapter boundary"
  (define projection (make-primitive-boolean-result-table primitive-semantics-table))
  (check-equal? (hash-count projection) 236)
  (check-equal? projection
                (for/hash ([name (in-list (append '(not fixnum?) unary-predicate-names comparison-primitives
                                                 mutability-predicate-primitives hash-boolean-result-primitives
                                                 unicode-boolean-primitives numeric-predicate-primitives
                                                 elementary-math-boolean-primitives
                                                 fixnum-boolean-primitives
                                                 flonum-boolean-primitives
                                                 text-boolean-primitives
                                                 port-boolean-primitives
                                                 bulk-port-boolean-primitives
                                                 path-boolean-primitives
                                                 treelist-boolean-primitives
                                                 hash-traversal-boolean-primitives
                                                 exception-boolean-primitives
                                                 source-location-boolean-primitives
                                                 structure-boolean-primitives
                                                 procedure-boolean-primitives
                                                 date-time-boolean-primitives
                                                 runtime-resource-boolean-names
                                                 synchronization-boolean-names
                                                 positional-predicate-names
                                                 '(bitwise-bit-set? vector-empty? parameter? parameterization?)))])
                  (values (list 'core name) #t)))
  (check-true (immutable? projection))
  (define stripped
    (build-primitive-semantics-table
     (for/list ([entry (in-list primitive-semantics-entries)])
       (struct-copy primitive-semantics entry
         [predicate 'unknown] [rewrites '()] [lowering 'unknown] [notes '()]
         [signatures
          (for/list ([signature (in-list (primitive-semantics-signatures entry))])
            (struct-copy primitive-signature signature
              [requirements '()]
              [behavior (primitive-behavior 'unknown 'unknown 'unknown 'unknown 'never)]))]))))
  (check-equal? (make-primitive-boolean-result-table stripped) projection)
  (define extra (parse-primitive-semantics 'future
                  '([binding (core future)] [signatures [([x any]) -> (values boolean)]])))
  (check-equal? (make-primitive-boolean-result-table
                (build-primitive-semantics-table (cons extra primitive-semantics-entries))) projection)
  (check-exn #rx"missing approved declaration"
             (lambda () (make-primitive-boolean-result-table (hash-remove primitive-semantics-table '(core not))))))

(test-case "predicate, unknown, multiple and mixed result facts cannot supply a boolean proof"
  (for ([results '((values) (values any) (values fixnum) (values boolean boolean)
                  (values #:rest boolean) (same-values xs) unknown never)])
    (define entry (parse-primitive-semantics 'fixnum?
                    `([binding (core fixnum?)] [signatures [(#:rest [xs any]) -> ,results]])))
    (define projection (make-primitive-boolean-result-table (hash-set primitive-semantics-table '(core fixnum?) entry)))
    (check-false (hash-ref projection '(core fixnum?)))
    (parameterize ([current-primitive-boolean-result-mode 'metadata])
      (check-false (primitive-boolean-result-ref '(core fixnum?) (lambda () (error 'legacy "unexpected fallback"))
                                                #:results projection))))
  (define mixed (parse-primitive-semantics 'not
                  '([binding (core not)] [signatures [() -> (values boolean)] [([x any]) -> unknown]])))
  (check-false (hash-ref (make-primitive-boolean-result-table (hash-set primitive-semantics-table '(core not) mixed))
                         '(core not)))
  ;; Even a forged predicate annotation cannot override the result descriptor.
  (define predicate-only (struct-copy primitive-semantics
                          (parse-primitive-semantics 'fixnum?
                            '([binding (core fixnum?)] [signatures [([x any]) -> (values any)]]))
                          [predicate 'fixnum]))
  (check-false (hash-ref (make-primitive-boolean-result-table
                         (hash-set primitive-semantics-table '(core fixnum?) predicate-only)) '(core fixnum?))))

(test-case "comparison accepts only the reviewed refinements and keeps legacy decisions"
  (for ([name (in-list (append '(not fixnum?) unary-predicate-names comparison-primitives
                              mutability-predicate-primitives hash-boolean-result-primitives
                              unicode-boolean-primitives numeric-predicate-primitives
                              elementary-math-boolean-primitives
                              fixnum-boolean-primitives
                              flonum-boolean-primitives
                              text-boolean-primitives
                              port-boolean-primitives
                              bulk-port-boolean-primitives
                              path-boolean-primitives
                              treelist-boolean-primitives
                              hash-traversal-boolean-primitives
                              exception-boolean-primitives
                              source-location-boolean-primitives
                              structure-boolean-primitives
                              procedure-boolean-primitives
                              date-time-boolean-primitives
                              runtime-resource-boolean-names
                              synchronization-boolean-names
                              positional-predicate-names
                              '(bitwise-bit-set? vector-empty? parameter? parameterization?)))])
    (define key (list 'core name))
    (parameterize ([current-primitive-boolean-result-mode 'compare])
      (check-false (primitive-boolean-result-ref key (lambda () #f)))
      (check-true (primitive-boolean-result-ref key (lambda () #t)))
      (check-exn #rx"result disagreement"
                 (lambda () (primitive-boolean-result-ref key (lambda () #t) #:results (hash key #f)))))
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-boolean-result-mode mode])
        (check-equal? (boolean-valued-primitive? name) (eq? mode 'metadata))
        (when (memq name unary-predicate-names)
          (define id (datum->syntax #'not (unary-predicate-alias name)))
          (check-equal? (primitive-boolean-result-binding-key id simplify-primitive-identifier) key)
          (check-equal? (boolean-valued-primitive? (variable id)) (eq? mode 'metadata)))))
    (parameterize ([current-primitive-boolean-result-mode 'metadata])
      (check-true (primitive-boolean-result-ref key (lambda () (error 'legacy "unexpected reflection"))))))
  (parameterize ([current-primitive-boolean-result-mode 'compare])
    (check-exn #rx"result disagreement.*core vector-ref"
               (lambda () (primitive-boolean-result-ref '(core vector-ref) (lambda () #f)
                                                        #:results (hash '(core vector-ref) #t)))))
  (for* ([mode '(legacy compare metadata)]
         [key '(not (provider elsewhere not) (core vector-ref) (core future))])
    (define called? #f)
    (parameterize ([current-primitive-boolean-result-mode mode])
      (check-false (primitive-boolean-result-ref key (lambda () (set! called? #t) #f)))
      (check-true called?)))
  (check-exn exn:fail:contract? (lambda () (current-primitive-boolean-result-mode 'typo))))

(test-case "renaming preserves ownership while lexical, foreign and unbound names stay unknown"
  (parameterize ([current-primitive-boolean-result-mode 'metadata])
    (for ([id (list #'renamed-not #'renamed-fixnum? #'renamed-path? #'renamed-treelist-empty?
                    #'renamed-hash-keys-subset? #'renamed-read-exception? #'renamed-filesystem-missing?
                    #'renamed-srcloc? #'renamed-identifier? #'renamed-procedure?)]
          [name '(not fixnum? path? treelist-empty? hash-keys-subset? exn:fail:read?
                       exn:fail:filesystem:missing-module? srcloc? identifier? procedure?)])
      (check-equal? (primitive-boolean-result-binding-key id simplify-primitive-identifier) (list 'core name))
      (check-true (boolean-valued-primitive? id))
      (check-true (boolean-valued-primitive? (variable id))))
    (define lexical (let ([not (lambda (x) 'truthy)]) (quote-syntax not #:local)))
    (for ([id (list lexical not-id fixnum-id pair-id (datum->syntax #f 'not) (datum->syntax #f 'fixnum?))])
      (check-false (primitive-boolean-result-binding-key id simplify-primitive-identifier))
      (check-false (boolean-valued-primitive? id))
      (check-false (boolean-valued-primitive? (variable id))))
    (for ([name '(box vector-ref values call-with-values procedure-result-arity #f)])
      (check-false (boolean-valued-primitive? name)))))

(test-case "provider and FFI exclusions precede cached proofs; parse resets restore core proofs"
  (parameterize ([current-primitive-boolean-result-mode 'metadata])
    (for ([name '(not fixnum? pair? path?)] [id (list #'renamed-not #'renamed-fixnum? #'unary:pair? #'renamed-path?)])
      (check-true (boolean-valued-primitive? name))
      (parameterize ([current-provider-owned-primitive-aliases (seteq name)])
        (check-false (boolean-valued-primitive? name))
        (check-false (boolean-valued-primitive? id)))
      (dynamic-wind
        void
        (lambda ()
          (parameterize ([current-ffi-foreigns (list (foreign name "probe" "foreignPredicate" '(value) '(value)))])
            (reset-ffi-primitives)
            (check-false (boolean-valued-primitive? name))
            (check-false (boolean-valued-primitive? id))))
        reset-ffi-primitives)
      (check-true (boolean-valued-primitive? name)))))

;; check-repeated-predicate-fold : datum? symbol? -> void?
;;   Require two ordered predicate evaluations of the original operand.
(define (check-repeated-predicate-fold ir predicate)
  (match ir
    [`(#%expression (λ (x)
                      (let-values ([(,_first) (,left x)])
                        (let-values ([(,_second) (,right x)]) (quote #t)))))
     (check-equal? (list left right) (list predicate predicate))]
    [_ (fail-check (format "expected two predicate evaluations before the folded boolean: ~s" ir))]))

(test-case "boolean-result adoption alone enables exactly the four repeatable comparisons"
  (parameterize ([current-primitive-repeatability-mode 'legacy])
    (define folded '())
    (for ([name (in-list unary-predicate-names)])
      (define source (datum->syntax #'not `(lambda (x) ,(unary-boolean-comparison name 'x))))
      (define legacy (simplify-datum source 'legacy))
      (check-not-false (member 'boolean=? (flatten legacy)) (~a name))
      (check-equal? (simplify-datum source 'compare) legacy (~a name))
      (define candidate (simplify-datum source 'metadata))
      (cond
        [(memq name new-repeatable-predicates) (check-equal? candidate legacy (~a name))]
        [else
         (check-repeated-predicate-fold candidate name)
         (set! folded (cons name folded))
         (printf "boolean result removes ~a comparison: ~s\n" name candidate)]))
    (check-equal? (reverse folded) '(boolean? char? string? symbol?))
    (printf "boolean-result stage: ~a comparisons simplified, ~a await repeatability\n"
            (length folded) (length new-repeatable-predicates))))

;; simplify-comparison : syntax? symbol? symbol? [boolean?] -> datum?
;;   Select independent boolean-result and repeatability paths for a comparison.
(define (simplify-comparison source boolean-mode repeatability-mode [again? #f])
  (parameterize ([current-primitive-repeatability-mode repeatability-mode])
    (simplify-datum source boolean-mode again?)))

(test-case "repeatability adoption enables the remaining thirteen comparisons"
  (check-equal? (length new-repeatable-predicates) 13)
  (for ([name (in-list new-repeatable-predicates)])
    (define source (datum->syntax #'not `(lambda (x) ,(unary-boolean-comparison name 'x))))
    (for ([debug? '(#f #t)])
      (parameterize ([current-debug-allocations? debug?] [current-debug-procedures? debug?])
        (define previous (simplify-comparison source 'legacy 'legacy))
        (check-not-false (member 'boolean=? (flatten previous)) (~a name))
        (check-equal? (simplify-comparison source 'compare 'compare) previous (~a name))
        (check-equal? (simplify-comparison source 'metadata 'compare) previous (~a name))
        (check-equal? (simplify-comparison source 'compare 'metadata) previous (~a name))
        (define candidate (simplify-comparison source 'metadata 'metadata))
        (check-repeated-predicate-fold candidate name)
        (check-false (member 'boolean=? (flatten (simplify-comparison source 'metadata 'metadata #t))) (~a name))
        (unless debug? (printf "repeatability removes ~a comparison: ~s\n" name candidate)))))
  (printf "repeatability stage: ~a additional comparisons simplified\n" (length new-repeatable-predicates)))

(test-case "Boolean and repeatability proofs remove the redundant mpair? comparison"
  (define source #'(lambda (x) (boolean=? (mpair? x) (mpair? x))))
  (parameterize ([current-primitive-discard-mode 'legacy])
    (define before (simplify-comparison source 'legacy 'legacy))
    (check-equal? before '(#%expression (λ (x) (boolean=? (mpair? x) (mpair? x)))))
    (check-equal? (simplify-comparison source 'compare 'compare) before)
    (check-equal? (simplify-comparison source 'metadata 'compare) before)
    (check-equal? (simplify-comparison source 'compare 'metadata) before)
    (define after (simplify-comparison source 'metadata 'metadata))
    (check-repeated-predicate-fold after 'mpair?)
    (printf "mpair? comparison legacy ~s, Boolean/repeatability metadata ~s\n" before after))
  (check-equal? (primitive-boolean-result-binding-key #'renamed-mpair? simplify-primitive-identifier) '(core mpair?))
  (for ([source (in-list
                 (list #'(lambda (f) (boolean=? (mpair? (f)) (mpair? (f))))
                       #'(lambda () (boolean=? (mpair? (values)) (mpair? (values))))
                       #'(lambda () (boolean=? (mpair? (values 1 2)) (mpair? (values 1 2))))
                       #'(lambda (mpair? x) (boolean=? (mpair? x) (mpair? x)))
                       #'(lambda (b) (boolean=? (box-cas! b #f 'new) (box-cas! b #f 'new)))))])
    (define before (simplify-comparison source 'legacy 'legacy))
    (check-not-false (memq 'boolean=? (flatten before)))
    (check-equal? (simplify-comparison source 'compare 'compare) before)
    (check-equal? (simplify-comparison source 'metadata 'metadata) before)))

(test-case "both proofs preserve operand checks, distinct bindings, and unknown calls"
  (define sources
    (list #'(lambda (p) (boolean=? (pair? (p)) (pair? (p))))
          #'(lambda (b) (boolean=? (pair? (unbox b)) (pair? (unbox b))))
          #'(lambda (x) (boolean=? (pair? (begin (display x) x)) (pair? (begin (display x) x))))
          #'(lambda () (boolean=? (pair? (values)) (pair? (values))))
          #'(lambda () (boolean=? (pair? (values 1 2)) (pair? (values 1 2))))
          #'(lambda () (boolean=? (pair?) (pair?)))
          #'(lambda (x) (boolean=? (pair? x x) (pair? x x)))
          #'(lambda (x) (boolean=? (pair? x) (pair? x) (pair? x)))
          #'(lambda (x y) (boolean=? (pair? x) (pair? y)))
          #'(lambda (pair? x) (boolean=? (pair? x) (pair? x)))))
  (for* ([source (in-list sources)] [again? '(#f #t)])
    (define legacy (simplify-comparison source 'legacy 'legacy again?))
    (check-not-false (member 'boolean=? (flatten legacy)) (~s (syntax->datum source)))
    (check-equal? (simplify-comparison source 'compare 'compare again?) legacy)
    (check-equal? (simplify-comparison source 'metadata 'metadata again?) legacy))
  ;; A comparison can disappear while its first operand still raises.
  (for* ([source (list #'(letrec ([x (boolean=? (pair? x) (pair? x))]) x)
                       #'(letrec ([x (boolean=? (pair? later) (pair? later))] [later #f]) x))]
         [again? '(#f #t)])
    (define legacy (simplify-comparison source 'legacy 'legacy again?))
    (check-equal? (simplify-comparison source 'compare 'compare again?) legacy)
    (check-not-false (member 'pair? (flatten (simplify-comparison source 'metadata 'metadata again?)))))
  (printf "comparison retention: ~a contexts after one and two passes\n" (length sources)))

(test-case "boolean types do not prove repeatability, initialization or operand counts"
  ;; Repeated core fixnum? is covered by the separate repeatability proof.
  (for ([source (list #'(lambda (v) (boolean=? (not (vector-ref v 0)) (not (vector-ref v 0))))
                     #'(lambda (f) (boolean=? (not (f)) (not (f))))
                     #'(lambda () (boolean=? (not (values)) (not (values))))
                     #'(lambda () (boolean=? (not (values 1 2)) (not (values 1 2))))
                     #'(lambda (x) (boolean=? (not) (not)))
                     #'(lambda (x) (boolean=? (not x x) (not x x)))
                     #'(lambda (not x) (boolean=? (not x) (not x))))])
    (check-not-false (member 'boolean=? (flatten (simplify-datum source))) (~s (syntax->datum source))))
  (define recursive (simplify-datum #'(letrec ([x (boolean=? (not x) (not x))]) x)))
  (check-not-false (member 'not (flatten recursive))))

(test-case "compound boolean proofs retain independent evaluation requirements"
  (for ([body '((if x (not x) #f)
                (begin x (not x))
                (begin0 (not x) x)
                (let ([y x]) (not x)))])
    (define source (datum->syntax #'not `(lambda (x) (boolean=? ,body ,body))))
    (check-false (member 'boolean=? (flatten (simplify-datum source))) (~s body))))
