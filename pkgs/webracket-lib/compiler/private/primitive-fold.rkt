#lang racket/base

;; See docs/primitive-semantics.md. This adapter executes only reviewed
;; evaluators on admitted constants and supplies the reviewed partial fold rules.
(require racket/match
         "primitive-semantics.rkt")

(provide primitive-fold-pilot-names primitive-fold-approved? make-primitive-fold-table
         primitive-fold-binding-key primitive-fold-permitted? primitive-fold-evaluate
         primitive-arithmetic-rewrite-names make-primitive-arithmetic-rewrite-table
         primitive-arithmetic-rewrite-ref
         primitive-typed-comparison-rewrite-names make-primitive-typed-comparison-rewrite-table
         primitive-typed-comparison-rewrite-ref
         primitive-literal-accessor-rewrite-names make-primitive-literal-accessor-rewrite-table
         primitive-literal-accessor-rewrite?
         primitive-literal-predicate-rewrite-names make-primitive-literal-predicate-rewrite-table
         primitive-literal-predicate-rewrite?
         current-primitive-fold-mode
         (struct-out primitive-fold-success) (struct-out primitive-fold-declined))

;; A folded #f is a success. Refusal is a distinct, payload-free result.
(struct primitive-fold-success (value) #:transparent)
(struct primitive-fold-declined () #:transparent)

(define primitive-fold-pilot-names (primitive-approved-core-names 'fold))

(define approved-evaluators
  (for/hasheq ([name (in-list primitive-fold-pilot-names)])
    (define entry (primitive-semantics-ref primitive-semantics-table (list 'core name)))
    (match (primitive-semantics-signatures entry)
      [(list signature)
       (define plan (primitive-behavior-fold (primitive-signature-behavior signature)))
       (unless (memq (and (pair? plan) (car plan)) '(portable target))
         (error 'primitive-fold "missing approved evaluator for ~s" name))
       (values name plan)]
      [_ (error 'primitive-fold "expected one signature for ~s" name)])))

;; primitive-fold-approved? : symbol? -> boolean?
;;   Recognize core bindings with an approved constant evaluator.
(define (primitive-fold-approved? name)
  (hash-has-key? approved-evaluators name))

(define numeric-fold-names '(+ * - /))

;; A shape gives the operand type, arity, and optional result type (boolean
;; by default). Variadic comparisons require at least one operand.
(define typed-fold-shapes
  (hasheq 'boolean=? '(boolean 2) 'char=? '(char variadic)
          'string=? '(string variadic) 'symbol=? '(symbol 2) 'zero? '(number 1)
          'complex? '(any 1) 'flonum? '(any 1)
          'exact? '(number 1) 'inexact? '(number 1)
          'positive? '(real 1) 'negative? '(real 1)
          'regexp? '(any 1) 'pregexp? '(any 1)
          'byte-regexp? '(any 1) 'byte-pregexp? '(any 1) 'flvector? '(any 1)
          'string<? '(string variadic) 'string<=? '(string variadic)
          'string>? '(string variadic) 'string>=? '(string variadic)
          'eq? '(any 2) 'eqv? '(any 2) 'equal? '(any 2)
          'chaperone? '(any 1 false) 'continuation? '(any 1 false)
          'fxvector? '(any 1 false) 'subprocess? '(any 1 false)
          '= '(number variadic) '< '(real variadic) '<= '(real variadic)
          '> '(real variadic) '>= '(real variadic)
          'identity '(any 1 any) 'stencil-vector-mask-width '(any 0 (literal 26))))

(define primitive-typed-comparison-rewrite-names
  (primitive-approved-core-names 'typed-comparison-rewrite))

;; reviewed-predicate-signature : primitive-semantics? -> (or/c primitive-signature? #f)
;;   Require one unrestricted operand and one boolean result.
(define (reviewed-predicate-signature entry)
  (match (primitive-semantics-signatures entry)
    [(list signature)
     (and (equal? (map primitive-argument-type (primitive-signature-arguments signature)) '(any))
          (not (primitive-signature-rest signature))
          (not (primitive-signature-last signature))
          (null? (primitive-signature-keywords signature))
          (null? (primitive-signature-requirements signature))
          (equal? (primitive-signature-results signature) '(values boolean))
          signature)]
    [_ #f]))

;; reviewed-typed-fold-signature : symbol? primitive-semantics? -> (or/c primitive-signature? #f)
;;   Require the reviewed core binding, operand types, arity, and result.
(define (reviewed-typed-fold-signature name entry)
  (match-define (list* type arity result-types) (hash-ref typed-fold-shapes name))
  (define results (if (null? result-types) '(values boolean) (cons 'values result-types)))
  (define variadic? (eq? arity 'variadic))
  (match (primitive-semantics-signatures entry)
    [(list signature)
     (define args (primitive-signature-arguments signature))
     (define rest (primitive-signature-rest signature))
     (and (equal? (primitive-semantics-binding entry) (list 'core name))
          (eq? (primitive-semantics-lowering entry) name)
          (= (length args) (if variadic? 1 arity))
          (for/and ([arg (in-list args)]) (eq? (primitive-argument-type arg) type))
          (if variadic? (and rest (eq? (primitive-argument-type rest) type)) (not rest))
          (not (primitive-signature-last signature))
          (null? (primitive-signature-keywords signature))
          (null? (primitive-signature-requirements signature))
          (equal? (primitive-signature-results signature) results)
          signature)]
    [_ #f]))

;; make-primitive-fold-table : hash? -> immutable-hash?
;;   Project only the approved evaluators with their reviewed call/result shape.
(define (make-primitive-fold-table table)
  (for/hash ([name (in-list primitive-fold-pilot-names)])
    (define key      (list 'core name))
    (define entry    (primitive-semantics-ref table key))
    (define expected (hash-ref approved-evaluators name))
    (unless entry (error 'primitive-fold "missing approved declaration: ~s" key))
    (define signature
      (cond
        [(memq name numeric-fold-names) (reviewed-arithmetic-signature name entry)]
        [(hash-has-key? typed-fold-shapes name) (reviewed-typed-fold-signature name entry)]
        [else
         (and (equal? (primitive-semantics-binding entry) key)
              (eq? (primitive-semantics-lowering entry) name)
              (reviewed-predicate-signature entry))]))
    (values key
            (and signature
                 (equal? (primitive-behavior-fold (primitive-signature-behavior signature)) expected)
                 expected))))

;; current-primitive-fold-mode : (parameter/c (or/c 'legacy 'compare 'metadata))
;;   Select metadata folding or an independent comparison/fallback path.
(define current-primitive-fold-mode
  (make-parameter 'metadata
    (lambda (mode)
      (unless (memq mode '(legacy compare metadata))
        (raise-argument-error 'current-primitive-fold-mode "(or/c 'legacy 'compare 'metadata)" mode))
      mode)))

;; primitive-fold-permitted? : any/c (-> boolean?) [#:folds hash?] -> boolean?
;;   Compare permission without granting folds for absent or disabled entries.
;; Optional folds defaults to the live projection and supports negative controls.
(define (primitive-fold-permitted? key legacy #:folds [folds pilot-folds])
  (define adopted? (hash-has-key? folds key))
  (define permitted? (and (hash-ref folds key #f) #t))
  (case (current-primitive-fold-mode)
    [(legacy) (legacy)]
    [(compare)
     (define previous (legacy))
     (when (and adopted? (not (equal? permitted? previous)))
       (error 'primitive-fold "permission disagreement for ~s: legacy ~s, metadata ~s" key previous permitted?))
     previous]
    [(metadata) (if adopted? permitted? (legacy))]))

;; primitive-fold-evaluate : any/c list? (-> any/c) #:evaluators hash? [#:folds hash?] -> any/c
;;   Return a success or refusal, comparing both outcomes only for adopted entries.
;; Evaluators are explicit compiler-supplied functions; names are never evaluated.
;; Optional folds defaults to the live projection and supports negative controls.
(define (primitive-fold-evaluate key arguments legacy #:evaluators evaluators #:folds [folds pilot-folds])
  ;; candidate : -> (or/c primitive-fold-success? primitive-fold-declined?)
  ;;   Apply the reviewed evaluator, refusing invalid arity, errors or unexpected results.
  (define (candidate)
    (define plan (hash-ref folds key #f))
    (define name (match key [(list 'core name) name] [_ #f]))
    (define expected (hash-ref approved-evaluators name #f))
    (define shape (hash-ref typed-fold-shapes name #f))
    (define arity-ok?
      (cond
        [shape
         (define arity (cadr shape))
         (if (eq? arity 'variadic) (pair? arguments) (= (length arguments) arity))]
        [else
         (case name
           [(+ *) #t]
           [(- /) (pair? arguments)]
           [else (and (pair? arguments) (null? (cdr arguments)))])]))
    (cond
      [(and expected (equal? plan expected) arity-ok?)
       (define evaluator (hash-ref evaluators (cadr plan) #f))
       ;; result? : any/c -> boolean?
       ;;   Check that the result matches the evaluator's reviewed shape.
       (define (result? value)
         (match shape
           [(list _ _ (list 'literal expected)) (eqv? value expected)]
           [(list _ _ 'false) (eq? value #f)]
           [_ (case name
                [(identity) (eq? value (car arguments))]
                [(+ - * /) (number? value)]
                [else (boolean? value)])]))
       (cond
         [(procedure? evaluator)
          (with-handlers ([exn:fail? (lambda (_) (primitive-fold-declined))])
            (call-with-values (lambda () (apply evaluator arguments))
              (case-lambda
                [(result) (if (result? result) (primitive-fold-success result) (primitive-fold-declined))]
                [results (primitive-fold-declined)])))]
         [else (primitive-fold-declined)])]
      [else (primitive-fold-declined)]))
  (cond
    [(or (eq? (current-primitive-fold-mode) 'legacy) (not (hash-has-key? folds key))) (legacy)]
    [(eq? (current-primitive-fold-mode) 'compare)
     (define previous (legacy))
     (define proposed (candidate))
     (unless (equal? previous proposed)
       (error 'primitive-fold "evaluation disagreement for ~s: legacy ~s, metadata ~s" key previous proposed))
     previous]
    [else (candidate)]))

;; primitive-fold-binding-key : any/c (symbol? -> (or/c identifier? #f)) -> (or/c list? #f)
;;   Identify the approved source bindings by identity, including renamed imports.
(define (primitive-fold-binding-key id canonical-identifier)
  (and (identifier? id)
       (pair? (identifier-binding id))
       (for/or ([name (in-list primitive-fold-pilot-names)])
         (define canonical (canonical-identifier name))
         (and canonical (free-identifier=? id canonical) (list 'core name)))))

(define primitive-arithmetic-rewrite-names
  (primitive-approved-core-names 'arithmetic-rewrites))

;; reviewed-arithmetic-signature : symbol? primitive-semantics? -> (or/c primitive-signature? #f)
;;   Validate the core lowering and the complete numeric or bitwise call shape.
(define (reviewed-arithmetic-signature name entry)
  (define type (if (memq name numeric-fold-names) 'number 'exact-integer))
  (define required (if (memq name '(- /)) (list type) '()))
  (match (primitive-semantics-signatures entry)
    [(list signature)
     (define rest (primitive-signature-rest signature))
     (and (equal? (primitive-semantics-binding entry) (list 'core name))
          (eq? (primitive-semantics-lowering entry) name)
          (equal? (map primitive-argument-type (primitive-signature-arguments signature)) required)
          rest
          (eq? (primitive-argument-type rest) type)
          (not (primitive-signature-last signature))
          (null? (primitive-signature-keywords signature))
          (null? (primitive-signature-requirements signature))
          (equal? (primitive-signature-results signature) (list 'values type))
          signature)]
    [_ #f]))

;; make-primitive-arithmetic-rewrite-table : hash? -> immutable-hash?
;;   Admit reviewed rules in their original order for the declared signature.
(define (make-primitive-arithmetic-rewrite-table table)
  (for/hash ([name (in-list primitive-arithmetic-rewrite-names)])
    (define key (list 'core name))
    (define entry (primitive-semantics-ref table key))
    (define declaration (primitive-semantics-ref primitive-semantics-table key))
    (unless entry (error 'primitive-fold "missing approved declaration: ~s" key))
    (values key
            (if (reviewed-arithmetic-signature name entry)
                (for/list ([rule (in-list (primitive-semantics-rewrites declaration))]
                           #:when (memq rule (primitive-semantics-rewrites entry)))
                  rule)
                '()))))

;; make-primitive-typed-comparison-rewrite-table : hash? -> immutable-hash?
;;   Project the required operand type for each reviewed same-expression rule.
(define (make-primitive-typed-comparison-rewrite-table table)
  (for/hash ([name (in-list primitive-typed-comparison-rewrite-names)])
    (define key (list 'core name))
    (define entry (primitive-semantics-ref table key))
    (unless entry (error 'primitive-fold "missing approved declaration: ~s" key))
    (values key
            (and (reviewed-typed-fold-signature name entry)
                 (memq 'same-typed-operands (primitive-semantics-rewrites entry))
                 (car (hash-ref typed-fold-shapes name))))))

(define literal-accessor-shapes
  '((vector-length (vector) exact-nonnegative-integer #f)
    (vector-empty? (vector) boolean #f)
    (vector-ref (vector exact-nonnegative-integer) any vector-index-in-range)
    (string-length (string) exact-nonnegative-integer #f)
    (string-ref (string exact-nonnegative-integer) char string-index-in-range)
    (bytes-length (bytes) exact-nonnegative-integer #f)
    (bytes-ref (bytes exact-nonnegative-integer) byte bytes-index-in-range)
    (car (pair) any #f)
    (cdr (pair) any #f)
    (caar (pair) any #f)
    (cdar (pair) any #f)
    (cadr (pair) any #f)
    (caddr (pair) any #f)
    (cadddr (pair) any #f)
    (cddr (pair) any #f)
    (cdddr (pair) any #f)
    (list-ref (pair exact-nonnegative-integer) any #f)))

(define primitive-literal-accessor-rewrite-names
  (primitive-approved-core-names 'literal-accessor-rewrite))

;; make-primitive-literal-accessor-rewrite-table : hash? -> immutable-hash?
;;   Check the declared permission and signature for each reviewed literal accessor.
(define (make-primitive-literal-accessor-rewrite-table table)
  (for/hash ([name (in-list primitive-literal-accessor-rewrite-names)])
    (match-define (list _ argument-types result-type range-check)
      (or (assq name literal-accessor-shapes)
          (error 'primitive-fold "missing literal accessor implementation: ~s" name)))
    (define key (list 'core name))
    (define entry (primitive-semantics-ref table key))
    (unless entry (error 'primitive-fold "missing approved declaration: ~s" key))
    (values key
            (and (equal? (primitive-semantics-binding entry) key)
                 (eq? (primitive-semantics-lowering entry) name)
                 (memq 'literal-accessor (primitive-semantics-rewrites entry))
                 (match (primitive-semantics-signatures entry)
                   [(list signature)
                    (define args (primitive-signature-arguments signature))
                    (define requirements
                      (if range-check (list (cons range-check (map primitive-argument-name args))) '()))
                    (and (equal? (map primitive-argument-type args) argument-types)
                         (equal? (primitive-signature-results signature) (list 'values result-type))
                         (equal? (primitive-signature-requirements signature) requirements)
                         (not (primitive-signature-rest signature))
                         (not (primitive-signature-last signature))
                         (null? (primitive-signature-keywords signature)))]
                   [_ #f])))))

(define primitive-literal-predicate-rewrite-names
  (primitive-approved-core-names 'literal-predicate-rewrite))

;; make-primitive-literal-predicate-rewrite-table : hash? -> immutable-hash?
;;   Require explicit permission and a unary boolean signature for each reviewed predicate.
(define (make-primitive-literal-predicate-rewrite-table table)
  (for/hash ([name (in-list primitive-literal-predicate-rewrite-names)])
    (define key (list 'core name))
    (define entry (primitive-semantics-ref table key))
    (unless entry (error 'primitive-fold "missing approved declaration: ~s" key))
    (values key
            (and (equal? (primitive-semantics-binding entry) key)
                 (eq? (primitive-semantics-lowering entry) name)
                 (memq 'literal-predicate (primitive-semantics-rewrites entry))
                 (reviewed-predicate-signature entry)
                 #t))))

(define pilot-folds (make-primitive-fold-table primitive-semantics-table))
(define arithmetic-rewrites (make-primitive-arithmetic-rewrite-table primitive-semantics-table))
(define typed-comparison-rewrites (make-primitive-typed-comparison-rewrite-table primitive-semantics-table))
(define literal-accessor-rewrites (make-primitive-literal-accessor-rewrite-table primitive-semantics-table))
(define literal-predicate-rewrites (make-primitive-literal-predicate-rewrite-table primitive-semantics-table))

;; primitive-rewrite-ref : symbol? any/c (-> any/c) hash? -> any/c
;;   Compare the approved rewrite information with the independent legacy answer.
(define (primitive-rewrite-ref family key legacy rewrites)
  (case (current-primitive-fold-mode)
    [(legacy) (legacy)]
    [(compare)
     (define previous (legacy))
     (when (hash-has-key? rewrites key)
       (define proposed (hash-ref rewrites key))
       (unless (equal? previous proposed)
         (error 'primitive-fold "~a rewrite disagreement for ~s: legacy ~s, metadata ~s"
                family key previous proposed)))
     previous]
    [(metadata) (hash-ref rewrites key legacy)]))

;; primitive-arithmetic-rewrite-ref : any/c (-> list?) [#:rewrites hash?] -> list?
;;   Select the reviewed arithmetic rules. The simplifier checks each operand.
;; Rewrites defaults to the live projection.
(define (primitive-arithmetic-rewrite-ref key legacy #:rewrites [rewrites arithmetic-rewrites])
  (primitive-rewrite-ref 'arithmetic key legacy rewrites))

;; primitive-typed-comparison-rewrite-ref : any/c (-> (or/c symbol? #f)) [#:rewrites hash?] -> (or/c symbol? #f)
;;   Select the operand type to prove before replacing a same-expression comparison.
;; Rewrites defaults to the live projection.
(define (primitive-typed-comparison-rewrite-ref key legacy #:rewrites [rewrites typed-comparison-rewrites])
  (primitive-rewrite-ref 'comparison key legacy rewrites))

;; primitive-literal-accessor-rewrite? : any/c (-> boolean?) [#:rewrites hash?] -> boolean?
;;   Select the reviewed permission. The simplifier still checks literals and bounds.
(define (primitive-literal-accessor-rewrite? key legacy #:rewrites [rewrites literal-accessor-rewrites])
  (primitive-rewrite-ref 'literal-accessor key legacy rewrites))

;; primitive-literal-predicate-rewrite? : any/c (-> boolean?) [#:rewrites hash?] -> boolean?
;;   Select the quoted predicate rule for a verified core call.
(define (primitive-literal-predicate-rewrite? key legacy #:rewrites [rewrites literal-predicate-rewrites])
  (primitive-rewrite-ref 'literal-predicate key legacy rewrites))
