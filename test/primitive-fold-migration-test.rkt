#lang racket

(require rackunit file/sha1 (only-in racket/flonum flvector flvector?)
         "support/primitive-fold-cases.rkt"
         (only-in "repro-primitive-fold-blockers/host-literals.rkt" host-literal-operands)
         (only-in "support/primitive-remaining-fold-cases.rkt"
                  remaining-fold-resource-predicates remaining-fold-stencil-policies)
         (prefix-in provider: (only-in "../pkgs/webracket/function.rkt" identity))
         (only-in "support/unary-predicate-cases.rkt" unary-predicate-alias)
         "../pkgs/webracket-lib/compiler/private/primitive-fold.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-semantics.rkt"
         (prefix-in compiler: (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                                      foldable? foldable?/legacy wr-signed-fixnum? simplify-primitive-identifier reset-ffi-primitives
                                      evaluate-primitive-fold evaluate-primitive-fold/legacy primitive-value/ref
                                      primitive-has-property?
                                      reset-counter!
                                      parse unexpand simplify-LFE unparse-all unparse-LFE))
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-ffi-foreigns current-provider-owned-primitive-aliases)
         (only-in "../pkgs/webracket-lib/compiler/private/structs.rkt" foreign variable)
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand))

(define evaluators
  (hash-set* unary-fold-evaluators 'host-not not 'wr-signed-fixnum? compiler:wr-signed-fixnum?))
(define inputs (list #f #t 0 1 -1 -536870913 -536870912 536870911 536870912
                     (expt 2 80) (- (expt 2 80)) 0.0 -0.0 +nan.0 +inf.0 1/2 1+2i
                     'truthy '() '(1 2) "" "x" #"x" #\a '#(1 2) '#&1))

(module foreign-provider racket/base
  (provide not-id fixnum-id)
  (define (not x) 'truthy)
  (define (fixnum? x) (values x x))
  (define not-id #'not)
  (define fixnum-id #'fixnum?))
(require (submod "." foreign-provider)
         (only-in racket/base [not renamed-not] [fixnum? renamed-fixnum?]
                  [exact? renamed-exact?] [positive? renamed-positive?]
                  [eq? renamed-eq?] [eqv? renamed-eqv?] [equal? renamed-equal?])
         (prefix-in unary: racket/base))

;; simplified : syntax? [symbol?] -> datum?
;;   Observe compiler output with the original source binding identity.
(define (simplified source [mode 'legacy])
  ;; Optional mode defaults to the independent pre-migration folding path.
  (parameterize ([current-primitive-fold-mode mode])
    (compiler:reset-counter!)
    (compiler:unparse-all (compiler:unparse-LFE (compiler:simplify-LFE (compiler:parse (compiler:unexpand (topexpand source))))))))

;; constant-source : symbol? list? -> syntax?
;;   Construct a core call with quoted operands and stable lexical context.
(define (constant-source name arguments)
  (datum->syntax #'not `(,name ,@(map (lambda (v) `(quote ,v)) arguments))))

;; compiler-outcome : symbol? list? -> (or/c primitive-fold-success? primitive-fold-declined?)
;;   Read the existing compiler's actual fold or retained call, not the metadata.
(define (compiler-outcome name arguments)
  (define ir (simplified (constant-source name arguments)))
  (match ir
    [`(quote ,value) (primitive-fold-success value)]
    [_ (primitive-fold-declined)]))

(test-case "syntax-quote operands stay on the runtime path and literal false still folds"
  (for ([mode '(legacy compare metadata)])
    (for ([row (in-list syntax-quote-fold-cases)])
      (define expression (cadr row))
      (check-equal? (simplified (datum->syntax #'not expression) mode) expression (symbol->string (car row))))
    (check-equal? (simplified #'(boolean? #f) mode) '(quote #t))
    (check-equal? (simplified #'(not #f) mode) '(quote #t))))

(test-case "all thirteen unary folds agree with the corrected legacy compiler"
  (check-equal? (length unary-fold-names) 13)
  (define baseline (open-output-bytes))
  (define count 0)
  (for ([name (in-list unary-fold-names)])
    (define inputs (unary-fold-inputs name))
    (define evaluator (hash-ref unary-fold-evaluators (unary-fold-evaluator-name name)))
    (check-eq? (compiler:primitive-value/ref name) evaluator (~a name))
    (check-true (and (compiler:foldable?/legacy name) #t) (~a name))
    (set! count (+ count (length inputs)))
    (for ([args (in-list (append (map list inputs) '(() (#f #t))))])
      (define expected (match args
                         [(list input) (primitive-fold-success (evaluator input))]
                         [_ (primitive-fold-declined)]))
      (check-equal? (compiler:evaluate-primitive-fold/legacy name args) expected (~s (list name args)))
      (for ([mode '(legacy compare metadata)])
        (parameterize ([current-primitive-fold-mode mode])
          (check-true (compiler:foldable? name))
          (check-equal? (compiler:evaluate-primitive-fold name args) expected (~s (list name args mode))))))
    (define source
      (datum->syntax #'not `(values ,@(for/list ([input (in-list inputs)]) `(,name (quote ,input))))))
    (define previous (simplified source 'legacy))
    (check-equal? previous `(values ,@(for/list ([input (in-list inputs)]) `(quote ,(evaluator input)))) (~a name))
    (writeln previous baseline)
    (for ([mode '(compare metadata)])
      (check-equal? (simplified source mode) previous (~s (list name mode)))))
  (printf "unary folds: ~a literal evaluations and 26 invalid arities, legacy IR SHA-1 ~a\n"
          count (sha1 (open-input-bytes (get-output-bytes baseline)))))

(test-case "metadata permission and results agree with the existing compiler before adoption"
  (for ([name '(not fixnum?)])
    (define key (list 'core name))
    (define legacy-permission (and (compiler:foldable?/legacy name) #t))
    (parameterize ([current-primitive-fold-mode 'compare])
      (check-true (primitive-fold-permitted? key (lambda () legacy-permission))))
    (for ([arguments (append (map list inputs) '(() (#f #t)))])
      (define previous (compiler-outcome name arguments))
      (define previous-ir (simplified (constant-source name arguments)))
      (for ([mode '(legacy compare metadata)])
        (parameterize ([current-primitive-fold-mode mode])
          (check-equal? (compiler:foldable? name) legacy-permission)
          (check-equal? (simplified (constant-source name arguments) mode) previous-ir)
          (check-equal? (primitive-fold-evaluate key arguments (lambda () previous) #:evaluators evaluators)
                        previous (~s (list name arguments mode)))))
      (when (= (length arguments) 1)
        (define argument (car arguments))
        (define expected (if (eq? name 'not) (eq? argument #f)
                             (and (exact-integer? argument) (<= -536870912 argument 536870911))))
        (check-equal? previous (primitive-fold-success expected))))
    (printf "fold agreement ~s: ~a constants and both wrong arities\n" name (length inputs))))

(test-case "false is a successful fold while exceptions and invalid result counts decline"
  (parameterize ([current-primitive-fold-mode 'metadata])
    ;; unexpected : -> nothing
    ;;   Fail if a reviewed fold unexpectedly consults the legacy evaluator.
    (define (unexpected) (error 'legacy "unexpected fallback"))
    (check-equal? (primitive-fold-evaluate '(core not) '(7) unexpected #:evaluators evaluators)
                  (primitive-fold-success #f))
    (for ([evaluator (list (lambda (x) (error 'probe "refuse")) (lambda (x) (values))
                          (lambda (x) (values #t #f)) (lambda (x) 'truthy))])
      (check-true (primitive-fold-declined?
                   (primitive-fold-evaluate '(core not) '(7) unexpected #:evaluators (hasheq 'host-not evaluator)))))
    (check-true (primitive-fold-declined?
                 (primitive-fold-evaluate '(core not) '(7) unexpected #:evaluators (hasheq))))))

(test-case "the sixty-nine reviewed folds use descriptors without database flags"
  (define projection (make-primitive-fold-table primitive-semantics-table))
  (define stencil-policies
    (for/hash ([row (in-list remaining-fold-stencil-policies)])
      (values (list 'core (car row)) (cadr row))))
  (check-equal?
   projection
   (for/fold ([plans (hash-set* stencil-policies
                          '(core not) '(portable host-not) '(core fixnum?) '(target wr-signed-fixnum?)
                          '(core +) '(portable host-add) '(core -) '(portable host-subtract)
                          '(core *) '(portable host-multiply) '(core /) '(portable host-divide)
                          '(core boolean=?) '(portable host-boolean=?) '(core string=?) '(portable host-string=?)
                          '(core string<?) '(portable host-string<?) '(core string<=?) '(portable host-string<=?)
                          '(core string>?) '(portable host-string>?) '(core string>=?) '(portable host-string>=?)
                          '(core symbol=?) '(portable host-symbol=?) '(core zero?) '(portable host-zero?)
                          '(core =) '(portable host-=) '(core <) '(portable host-<) '(core <=) '(portable host-<=)
                          '(core >) '(portable host->) '(core >=) '(portable host->=)
                          '(core identity) '(portable host-identity)
                          '(core eq?) '(target wr-eq?) '(core eqv?) '(target wr-eqv?)
                          '(core equal?) '(target wr-equal?)
                          '(core chaperone?) '(target wr-false-on-quoted-datum)
                          '(core continuation?) '(target wr-false-on-quoted-datum)
                          '(core fxvector?) '(target wr-false-on-quoted-datum)
                          '(core subprocess?) '(target wr-false-on-quoted-datum))])
             ([name (in-list (append unary-fold-names numeric-fold-names literal-type-fold-names
                                     remaining-fold-resource-predicates))])
     (hash-set plans (list 'core name) (list 'portable (unary-fold-evaluator-name name)))))
  (check-equal? (hash-count projection) 69)
  (check-true (immutable? projection))
  (for ([key (in-hash-keys projection)])
    (define name (cadr key))
    (check-false (compiler:primitive-has-property? name 'foldable) (~a name))
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-fold-mode mode])
        (check-true (compiler:foldable? name) (~a name)))))
  (parameterize ([current-primitive-fold-mode 'metadata])
    (for ([name (in-list unary-fold-names)])
      (define result ((hash-ref unary-fold-evaluators (unary-fold-evaluator-name name)) #f))
      (check-equal? (primitive-fold-evaluate (list 'core name) '(#f) (lambda () (error 'legacy "unexpected fallback"))
                                            #:evaluators evaluators)
                    (primitive-fold-success result)))
    (for ([name '(void? eof-object? keyword? exact-integer? char=? bytes=? string-ci=?)])
      (check-false (compiler:foldable? name))))
  (for ([fold '(never (portable host-not))])
    (define entry (parse-primitive-semantics 'fixnum?
                    `([binding (core fixnum?)] [signatures [([x any]) -> (values boolean)]] [fold ,fold])))
    (define changed (make-primitive-fold-table (hash-set primitive-semantics-table '(core fixnum?) entry)))
    (check-false (hash-ref changed '(core fixnum?)))
    (parameterize ([current-primitive-fold-mode 'compare])
      (check-exn #rx"permission disagreement"
                 (lambda () (primitive-fold-permitted? '(core fixnum?) (lambda () #t) #:folds changed)))))
  (check-exn #rx"missing approved declaration"
             (lambda () (make-primitive-fold-table (hash-remove primitive-semantics-table '(core not))))))

(test-case "numeric predicate folds preserve native results and refusals"
  (for* ([name (in-list numeric-fold-names)]
         [arguments (in-list (append (map list numeric-fold-inputs) '(() (1 -1))))])
    (define expected
      (match (numeric-fold-observation name arguments)
        [(list 'returned result) (primitive-fold-success result)]
        [_ (primitive-fold-declined)]))
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-fold-mode mode])
        (check-equal? (compiler:evaluate-primitive-fold name arguments)
                      expected (format "~s ~s ~s" name arguments mode)))))
  (for ([name '(exact? inexact? positive? negative?)])
    (define key (list 'core name))
    (define wrong-signature
      (parse-primitive-semantics name
        `([binding (core ,name)]
          [signatures [([x any]) -> (values boolean)]]
          [fold (portable ,(unary-fold-evaluator-name name))]
          [lowering ,name])))
    (define projection
      (make-primitive-fold-table (hash-set primitive-semantics-table key wrong-signature)))
    (check-false (hash-ref projection key) (~a name))))

(test-case "literal type folds agree in all modes and respect provider ownership"
  (for* ([mode '(legacy compare metadata)]
         [name (in-list literal-type-fold-names)])
    (parameterize ([current-primitive-fold-mode mode])
      (define predicate (hash-ref literal-type-fold-evaluators (unary-fold-evaluator-name name)))
      (for ([args (in-list (append (map list literal-type-fold-inputs) '(() (#f #t))))])
        (define expected
          (match args
            [(list input) (primitive-fold-success (predicate input))]
            [_ (primitive-fold-declined)]))
        (define source (constant-source name args))
        (define label (format "~s ~s ~s" mode name args))
        (check-equal? (compiler:evaluate-primitive-fold name args) expected label)
        (check-equal? (simplified source mode)
                      (match expected
                        [(primitive-fold-success value) `(quote ,value)]
                        [(primitive-fold-declined) (syntax->datum source)])
                      label))
      (define syntax-quote `(,name (quote-syntax marker)))
      (check-equal? (simplified (datum->syntax #'not syntax-quote) mode) syntax-quote (~s name mode))
      (unless (eq? name 'flvector?)
        (parameterize ([current-provider-owned-primitive-aliases (seteq name)])
          (define source (constant-source name '(#f)))
          (check-false (compiler:foldable? name) (~s name mode))
          (check-equal? (simplified source mode) (syntax->datum source) (~s name mode)))))))

(test-case "resource predicates fold ordinary datums and decline wrong arities"
  (for* ([mode '(legacy compare metadata)]
         [name (in-list remaining-fold-resource-predicates)])
    (parameterize ([current-primitive-fold-mode mode])
      (for ([args '((#f) (token) (#"bytes") (#(1 2)) (#s(fold-probe 1)) () (#t #f))])
        (define expected (if (= (length args) 1) (primitive-fold-success #f) (primitive-fold-declined)))
        (define form `(,name ,@(for/list ([arg (in-list args)]) `(quote ,arg))))
        (define label (~s (list name mode args)))
        (check-equal? (compiler:evaluate-primitive-fold name args) expected label)
        (check-equal? (simplified (datum->syntax #f form) mode)
                      (if (primitive-fold-success? expected) '(quote #f) form) label))
      (define syntax-quote `(,name (quote-syntax marker)))
      (check-equal? (simplified (datum->syntax #f syntax-quote) mode) syntax-quote)
      (parameterize ([current-provider-owned-primitive-aliases (seteq name)])
        (define form `(,name (quote #f)))
        (check-false (compiler:foldable? name))
        (check-equal? (simplified (datum->syntax #f form) mode) form)))))

(test-case "identity preserves the operand and verified binding"
  (define operand (vector 'sample))
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-fold-mode mode])
      (define result (compiler:evaluate-primitive-fold 'identity (list operand)))
      (check-eq? (primitive-fold-success-value result) operand)
      (check-equal? (compiler:evaluate-primitive-fold 'identity '(#f)) (primitive-fold-success #f))
      (for ([args '(() (#f #t))])
        (check-true (primitive-fold-declined? (compiler:evaluate-primitive-fold 'identity args))))
      (check-equal? (simplified (datum->syntax #f '(identity (quote (1 . 2)))) mode) '(quote (1 . 2)))
      (check-equal? (simplified (datum->syntax #f '(identity (quote-syntax marker))) mode)
                    '(identity (quote-syntax marker)))
      (check-false (compiler:foldable? #'provider:identity))
      (check-false (primitive-fold-binding-key #'provider:identity compiler:simplify-primitive-identifier))))
  (parameterize ([current-primitive-fold-mode 'metadata])
    (check-true
     (primitive-fold-declined?
      (primitive-fold-evaluate '(core identity) (list operand)
                               (lambda () (error 'identity "unexpected fallback"))
                               #:evaluators (hasheq 'host-identity (lambda (v) (vector (vector-ref v 0)))))))))

(test-case "stencil folds use WebRacket's target predicates and exact mask width"
  (define plain ((compiler:primitive-value/ref 'stencil-vector) 1 'sample))
  (define system ((compiler:primitive-value/ref '$system-stencil-vector) 1 'sample))
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-fold-mode mode])
      (for ([row '([$stencil-vector? #t #t]
                   [$system-stencil-vector? #f #t]
                   [stencil-vector? #t #f])])
        (match-define (list name plain? system?) row)
        (for ([input (in-list (list plain system #f))]
              [answer (in-list (list plain? system? #f))])
          (check-equal? (compiler:evaluate-primitive-fold name (list input)) (primitive-fold-success answer)))
        (check-equal? (simplified (datum->syntax #f `(,name (quote #f))) mode) '(quote #f))
        (check-true (primitive-fold-declined? (compiler:evaluate-primitive-fold name '()))))
      (check-equal? (compiler:evaluate-primitive-fold 'stencil-vector-mask-width '()) (primitive-fold-success 26))
      (check-equal? (simplified (datum->syntax #f '(stencil-vector-mask-width)) mode) '(quote 26))
      (check-true (primitive-fold-declined? (compiler:evaluate-primitive-fold 'stencil-vector-mask-width '(0))))))
  (parameterize ([current-primitive-fold-mode 'metadata])
    (for ([wrong '(58 26.0 #f)])
      (check-true
       (primitive-fold-declined?
        (primitive-fold-evaluate '(core stencil-vector-mask-width) '()
                                 (lambda () (error 'stencil-vector-mask-width "unexpected fallback"))
                                 #:evaluators (hasheq 'wr-stencil-vector-mask-width (lambda () wrong))))))))

(test-case "equality folds preserve target results and keep identity-sensitive calls"
  (define cases
    '((eq? (42 42) #t)
      (eq? (42 43) #f)
      (eq? (536870911 536870911) #t)
      (eq? (-536870912 -536870912) #t)
      (eq? (536870912 536870912) runtime)
      (eq? (-536870913 -536870913) runtime)
      (eq? (#:token #:token) #t)
      (eqv? (536870912 536870912) #t)
      (eqv? (536870912 536870911) #f)
      (eqv? (#"same" #"same") runtime)
      (eqv? (0.0 -0.0) runtime)
      (eqv? (+nan.0 +nan.0) runtime)
      (equal? (#"same" #"same") #t)
      (equal? ((1 . #(#&2)) (1 . #(#&2))) #t)
      (equal? (#(#&1) #(#&2)) #f)
      (equal? (#hasheq((#"same" . 1)) #hasheq((#"same" . 1))) runtime)
      (equal? (#(#hasheqv((#"same" . 1))) #(#hasheqv((#"same" . 1)))) runtime)))
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-fold-mode mode])
      (for ([row (in-list cases)])
        (match-define (list name args expected) row)
        (define source (constant-source name args))
        (define ir (simplified source mode))
        (define label (~s (list mode name args)))
        (cond
          [(eq? expected 'runtime)
           (check-true (primitive-fold-declined? (compiler:evaluate-primitive-fold name args)) label)
           ;; Printed form compares identity-keyed hashes independently of
           ;; the references that the expander associates with their keys.
           (check-equal? (~s ir) (~s (syntax->datum source)) label)]
          [else
           (check-equal? (compiler:evaluate-primitive-fold name args) (primitive-fold-success expected) label)
           (check-equal? ir `(quote ,expected) label)]))
      (for ([name '(eq? eqv? equal?)])
        (for ([args '(() (1) (1 1 1))])
          (define source (constant-source name args))
          (check-true (primitive-fold-declined? (compiler:evaluate-primitive-fold name args)))
          (check-equal? (simplified source mode) (syntax->datum source)))
        (define syntax-quote `(,name (quote-syntax marker) (quote-syntax marker)))
        (check-equal? (simplified (datum->syntax #f syntax-quote) mode) syntax-quote)))))

(test-case "structural folds decline wrapped values and graphs outside the walk budget"
  (define reads 0)
  (define wrapped
    (chaperone-vector (vector 1)
                      (lambda (_ index value) (set! reads (add1 reads)) value)
                      (lambda (_ index value) value)))
  (define cyclic (make-vector 1))
  (vector-set! cyclic 0 cyclic)
  (define large (make-vector 1024 1))
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-fold-mode mode])
      (for ([value (in-list (list wrapped cyclic large))])
        (check-true (primitive-fold-declined? (compiler:evaluate-primitive-fold 'equal? (list value value)))))))
  (check-equal? reads 0))

(test-case "false-result policies admit Wasm datums and decline host-only quotations"
  (define operands (host-literal-operands))
  (define cycle (make-vector 1))
  (vector-set! cycle 0 cycle)
  (for* ([mode '(legacy compare metadata)] [row (in-list operands)])
    (parameterize ([current-primitive-fold-mode mode])
      (match-define (list name host-value) row)
      (for ([value (in-list (list #f '#(1 two) (flvector 1.25) '#s(item 7) '#hasheq((key . 11))))])
        (check-equal? (compiler:evaluate-primitive-fold name (list value)) (primitive-fold-success #f))
        (check-equal? (simplified (datum->syntax #f `(,name (quote ,value))) mode) '(quote #f)))
      (for ([args (in-list (list '() '(#f #t) (list host-value)
                                (list (hasheq host-value 'entry)) (list cycle)))])
        (check-true (primitive-fold-declined? (compiler:evaluate-primitive-fold name args)))))))

(test-case "false-result descriptors decline any other evaluator result"
  (parameterize ([current-primitive-fold-mode 'metadata])
    (for ([name '(chaperone? continuation? fxvector? subprocess?)])
      (check-true
       (primitive-fold-declined?
        (primitive-fold-evaluate (list 'core name) '(#f)
                                 (lambda () (error 'false-fold "unexpected fallback"))
                                 #:evaluators (hasheq 'wr-false-on-quoted-datum (lambda (_) #t))))))))

(test-case "comparison reports wrong results and wrong refusal decisions"
  (parameterize ([current-primitive-fold-mode 'compare])
    (check-exn #rx"evaluation disagreement"
               (lambda () (primitive-fold-evaluate '(core not) '(#f) (lambda () (primitive-fold-success #f))
                                                    #:evaluators evaluators)))
    (check-exn #rx"evaluation disagreement"
               (lambda () (primitive-fold-evaluate '(core not) '(#f) (lambda () (primitive-fold-declined))
                                                    #:evaluators evaluators))))
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-fold-mode mode])
      (define called? #f)
      (check-equal? (primitive-fold-evaluate '(core bitwise-ior) '(1 2)
                                            (lambda () (set! called? #t) (primitive-fold-success 3))
                                            #:evaluators evaluators) (primitive-fold-success 3))
      (check-true called?)))
  (check-exn exn:fail:contract? (lambda () (current-primitive-fold-mode 'typo))))

(test-case "fold permission requires the reviewed call shape, not independent effect facts"
  (define entry (primitive-semantics-ref primitive-semantics-table '(core not)))
  (define signature (car (primitive-semantics-signatures entry)))
  ;; projected : primitive-signature? -> any/c
  ;;   Observe the fold plan with one independently mutated signature.
  (define (projected signature)
    (hash-ref (make-primitive-fold-table
               (hash-set primitive-semantics-table '(core not)
                         (struct-copy primitive-semantics entry [signatures (list signature)]))) '(core not)))
  (for ([changed
         (list (struct-copy primitive-signature signature [arguments '()])
               (struct-copy primitive-signature signature [arguments (list (primitive-argument 'x 'boolean))])
               (struct-copy primitive-signature signature [rest (primitive-argument 'xs 'any)])
               (struct-copy primitive-signature signature [last (primitive-argument 'tail 'any)])
               (struct-copy primitive-signature signature [keywords (list (primitive-keyword '#:x (primitive-argument 'key 'any) #f))])
               (struct-copy primitive-signature signature [requirements '((future-check x))])
               (struct-copy primitive-signature signature [results '(values any)])
               (struct-copy primitive-signature signature [results '(values boolean boolean)]))])
    (check-false (projected changed)))
  (check-equal? (projected (struct-copy primitive-signature signature
                            [behavior (primitive-behavior 'unknown 'unknown 'unknown 'unknown '(portable host-not))]))
                '(portable host-not))
  (define disabled (hash '(core not) #f))
  (parameterize ([current-primitive-fold-mode 'metadata])
    (check-false (primitive-fold-permitted? '(core not) (lambda () (error 'legacy "disabled entry")) #:folds disabled))
    (check-true (primitive-fold-declined?
                 (primitive-fold-evaluate '(core not) '(#f) (lambda () (error 'legacy "disabled entry"))
                                          #:evaluators evaluators #:folds disabled)))))

(test-case "core binding identity, provider and FFI exclusions precede folding"
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-fold-mode mode])
      (for ([name (in-list (append '(not fixnum? exact? positive? eq? eqv? equal?) unary-fold-names))])
        (define id
          (case name
            [(not) #'renamed-not]
            [(fixnum?) #'renamed-fixnum?]
            [(exact?) #'renamed-exact?]
            [(positive?) #'renamed-positive?]
            [(eq?) #'renamed-eq?]
            [(eqv?) #'renamed-eqv?]
            [(equal?) #'renamed-equal?]
            [else (datum->syntax #'not (unary-predicate-alias name))]))
        (check-equal? (primitive-fold-binding-key id compiler:simplify-primitive-identifier) (list 'core name))
        (check-true (compiler:foldable? id))
        (check-true (compiler:foldable? (variable id)))
        (parameterize ([current-provider-owned-primitive-aliases (seteq name)])
          (check-false (compiler:foldable? name))
          (check-false (compiler:foldable? id)))
        (dynamic-wind
          void
          (lambda ()
            (parameterize ([current-ffi-foreigns (list (foreign name "probe" "foreignPredicate" '(value) '(value)))])
              (compiler:reset-ffi-primitives)
              (check-false (compiler:foldable? name))
              (check-false (compiler:foldable? id))))
          compiler:reset-ffi-primitives)
        (check-true (compiler:foldable? name)))
      (define lexical (let ([not (lambda (x) 'truthy)]) (quote-syntax not #:local)))
      (for ([id (list lexical not-id fixnum-id (datum->syntax #f 'not) (datum->syntax #f 'fixnum?))])
        (check-false (primitive-fold-binding-key id compiler:simplify-primitive-identifier))
        (check-false (compiler:foldable? id))
        (check-false (compiler:foldable? (variable id)))))))

(test-case "simplified IR agrees for shadows, effects, argument failures and non-pilot folds"
  (for ([source (list #'(lambda (not) (not #f))
                     #'(lambda (fixnum?) (fixnum? 7))
                     #'(lambda (f) (not (f)))
                     #'(lambda (f) (fixnum? (f)))
                     #'(not (values)) #'(fixnum? (values 1 2))
                     #'(let ([count 0]) (list (not (begin (set! count 1) #f)) count))
                     #'(let ([count 0]) (list (fixnum? (begin (set! count 1) 7)) count))
                     #'(not (not #f)) #'(+ 2 3) #'(string-length "abc") #'(car '())
                     #'(renamed-not #f) #'(renamed-fixnum? 7))])
    (define previous (simplified source 'legacy))
    (for ([mode '(compare metadata)])
      (check-equal? (simplified source mode) previous (~s (syntax->datum source))))))
