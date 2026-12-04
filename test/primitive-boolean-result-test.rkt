#lang racket

(require rackunit
         "../pkgs/webracket-lib/compiler/private/primitive-boolean-result.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-semantics.rkt"
         (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                  boolean-valued-primitive? reset-ffi-primitives simplify-primitive-identifier
                  simplify-LFE parse unexpand unparse-all unparse-LFE)
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-ffi-foreigns current-provider-owned-primitive-aliases)
         (only-in "../pkgs/webracket-lib/compiler/private/structs.rkt" foreign variable)
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand))

(module foreign-provider racket/base
  (provide not-id fixnum-id)
  (define (not x) 'truthy)
  (define (fixnum? x) (values x x))
  (define not-id #'not)
  (define fixnum-id #'fixnum?))
(require (submod "." foreign-provider)
         (only-in racket/base [not renamed-not] [fixnum? renamed-fixnum?]))

;; simplify-datum : syntax? [symbol?] -> datum?
;;   Observe one analysis policy with stable source bindings; default to metadata.
(define (simplify-datum source [mode 'metadata])
  (parameterize ([current-primitive-boolean-result-mode mode])
    (unparse-all (unparse-LFE (simplify-LFE (parse (unexpand (topexpand source))))))))

(test-case "repro: boolean results allow repeated not comparison to simplify"
  (define source #'(lambda (x) (boolean=? (not x) (not x))))
  (define legacy (simplify-datum source 'legacy))
  (define compared (simplify-datum source 'compare))
  (define candidate (simplify-datum source 'metadata))
  (printf "repeated not comparison legacy IR: ~s\nmetadata IR: ~s\n" legacy candidate)
  (check-not-false (member 'boolean=? (flatten legacy)))
  (check-equal? compared legacy)
  (check-false (member 'boolean=? (flatten candidate))))

(test-case "only two fixed boolean-result declarations cross the adapter boundary"
  (define projection (make-primitive-boolean-result-table primitive-semantics-table))
  (check-equal? projection (hash '(core not) #t '(core fixnum?) #t))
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

(test-case "comparison accepts only the two reviewed refinements and keeps legacy decisions"
  (for ([name '(not fixnum?)])
    (define key (list 'core name))
    (parameterize ([current-primitive-boolean-result-mode 'compare])
      (check-false (primitive-boolean-result-ref key (lambda () #f)))
      (check-true (primitive-boolean-result-ref key (lambda () #t)))
      (check-exn #rx"result disagreement"
                 (lambda () (primitive-boolean-result-ref key (lambda () #t) #:results (hash key #f)))))
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-boolean-result-mode mode])
        (check-equal? (boolean-valued-primitive? name) (eq? mode 'metadata))))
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
    (for ([id (list #'renamed-not #'renamed-fixnum?)] [name '(not fixnum?)])
      (check-equal? (primitive-boolean-result-binding-key id simplify-primitive-identifier) (list 'core name))
      (check-true (boolean-valued-primitive? id))
      (check-true (boolean-valued-primitive? (variable id))))
    (define lexical (let ([not (lambda (x) 'truthy)]) (quote-syntax not #:local)))
    (for ([id (list lexical not-id fixnum-id (datum->syntax #f 'not) (datum->syntax #f 'fixnum?))])
      (check-false (primitive-boolean-result-binding-key id simplify-primitive-identifier))
      (check-false (boolean-valued-primitive? id))
      (check-false (boolean-valued-primitive? (variable id))))
    (for ([name '(box vector-ref values call-with-values boolean? #f)])
      (check-false (boolean-valued-primitive? name)))))

(test-case "provider and FFI exclusions precede cached proofs; parse resets restore core proofs"
  (parameterize ([current-primitive-boolean-result-mode 'metadata])
    (for ([name '(not fixnum?)] [id (list #'renamed-not #'renamed-fixnum?)])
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
