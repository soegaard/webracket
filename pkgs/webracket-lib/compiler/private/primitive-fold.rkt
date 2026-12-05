#lang racket/base

;; See docs/primitive-semantics.md. This adapter executes only reviewed
;; evaluators on admitted constants and supplies the reviewed partial fold rules.
(require racket/match
         "primitive-semantics.rkt")

(provide primitive-fold-pilot-names make-primitive-fold-table
         primitive-fold-binding-key primitive-fold-permitted? primitive-fold-evaluate
         primitive-arithmetic-rewrite-names make-primitive-arithmetic-rewrite-table
         primitive-arithmetic-rewrite-ref
         current-primitive-fold-mode
         (struct-out primitive-fold-success) (struct-out primitive-fold-declined))

;; A folded #f is a success. Refusal is a distinct, payload-free result.
(struct primitive-fold-success (value) #:transparent)
(struct primitive-fold-declined () #:transparent)

(define approved-evaluators
  (hasheq 'not '(portable host-not) 'fixnum? '(target wr-signed-fixnum?)
          'boolean? '(portable host-boolean?) 'char? '(portable host-char?)
          'null? '(portable host-null?) 'pair? '(portable host-pair?)
          'string? '(portable host-string?) 'bytes? '(portable host-bytes?)
          'symbol? '(portable host-symbol?) 'vector? '(portable host-vector?)
          'box? '(portable host-box?) 'number? '(portable host-number?)
          'real? '(portable host-real?) 'rational? '(portable host-rational?)
          'integer? '(portable host-integer?)
          '+ '(portable host-add) '- '(portable host-subtract)
          '* '(portable host-multiply) '/ '(portable host-divide)))

(define primitive-fold-pilot-names (sort (hash-keys approved-evaluators) symbol<?))

(define numeric-fold-names '(+ * - /))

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

;; make-primitive-fold-table : hash? -> immutable-hash?
;;   Project only the approved evaluators with their reviewed call/result shape.
(define (make-primitive-fold-table table)
  (for/hash ([name (in-list primitive-fold-pilot-names)])
    (define key      (list 'core name))
    (define entry    (primitive-semantics-ref table key))
    (define expected (hash-ref approved-evaluators name))
    (unless entry (error 'primitive-fold "missing approved declaration: ~s" key))
    (define signature (if (memq name numeric-fold-names)
                          (reviewed-arithmetic-signature name entry)
                          (reviewed-predicate-signature entry)))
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
    (define arity-ok?
      (case name
        [(+ *) #t]
        [(- /) (pair? arguments)]
        [else (and (pair? arguments) (null? (cdr arguments)))]))
    (cond
      [(and expected (equal? plan expected) arity-ok?)
       (define evaluator (hash-ref evaluators (cadr plan) #f))
       (define result? (if (memq name numeric-fold-names) number? boolean?))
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

;; The order is the reviewed precedence when more than one rule can apply.
(define approved-arithmetic-rewrites
  '([+ unary-identity regroup-exact-integers drop-zero]
    [* unary-identity zero-annihilator regroup-exact-integers drop-one]
    [- subtract-zero regroup-subtraction]
    [/ divide-by-one regroup-division]
    [bitwise-and unary-identity zero-annihilator regroup-bitwise-constants drop-minus-one]
    [bitwise-ior unary-identity regroup-bitwise-constants drop-zero]
    [bitwise-xor unary-identity regroup-bitwise-constants drop-zero]))

(define primitive-arithmetic-rewrite-names (map car approved-arithmetic-rewrites))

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
  (for/hash ([row (in-list approved-arithmetic-rewrites)])
    (define name (car row))
    (define key (list 'core name))
    (define entry (primitive-semantics-ref table key))
    (unless entry (error 'primitive-fold "missing approved declaration: ~s" key))
    (values key
            (if (reviewed-arithmetic-signature name entry)
                (for/list ([rule (in-list (cdr row))]
                           #:when (memq rule (primitive-semantics-rewrites entry)))
                  rule)
                '()))))

(define pilot-folds (make-primitive-fold-table primitive-semantics-table))
(define arithmetic-rewrites (make-primitive-arithmetic-rewrite-table primitive-semantics-table))

;; primitive-arithmetic-rewrite-ref : any/c (-> list?) [#:rewrites hash?] -> list?
;;   Select the reviewed rules. The simplifier checks every operand before applying them.
;; Rewrites defaults to the live projection and can be overridden for validation.
(define (primitive-arithmetic-rewrite-ref key legacy #:rewrites [rewrites arithmetic-rewrites])
  (case (current-primitive-fold-mode)
    [(legacy) (legacy)]
    [(compare)
     (define previous (legacy))
     (when (hash-has-key? rewrites key)
       (define proposed (hash-ref rewrites key))
       (unless (equal? previous proposed)
         (error 'primitive-fold "arithmetic rewrite disagreement for ~s: legacy ~s, metadata ~s"
                key previous proposed)))
     previous]
    [(metadata) (hash-ref rewrites key legacy)]))
