#lang racket/base

;; See docs/primitive-semantics.md. This adapter executes only reviewed
;; unary predicate evaluators on already-admitted constant arguments.
(require racket/match
         "primitive-semantics.rkt")

(provide primitive-fold-pilot-names make-primitive-fold-table
         primitive-fold-binding-key primitive-fold-permitted? primitive-fold-evaluate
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
          'integer? '(portable host-integer?)))

(define primitive-fold-pilot-names (sort (hash-keys approved-evaluators) symbol<?))

;; make-primitive-fold-table : hash? -> immutable-hash?
;;   Project only the approved evaluators with their reviewed call/result shape.
(define (make-primitive-fold-table table)
  (for/hash ([name (in-list primitive-fold-pilot-names)])
    (define key      (list 'core name))
    (define entry    (primitive-semantics-ref table key))
    (define expected (hash-ref approved-evaluators name))
    (unless entry (error 'primitive-fold "missing approved declaration: ~s" key))
    (define signatures (primitive-semantics-signatures entry))
    (values key
            (and (pair? signatures)
                 (for/and ([signature (in-list signatures)])
                   (and (equal? (primitive-signature-arity signature) 1)
                        (equal? (map primitive-argument-type (primitive-signature-arguments signature)) '(any))
                        (not (primitive-signature-rest signature))
                        (not (primitive-signature-last signature))
                        (null? (primitive-signature-keywords signature))
                        (null? (primitive-signature-requirements signature))
                        (equal? (primitive-signature-results signature) '(values boolean))
                        (equal? (primitive-behavior-fold (primitive-signature-behavior signature)) expected)))
                 expected))))

(define pilot-folds (make-primitive-fold-table primitive-semantics-table))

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
  ;;   Apply the reviewed unary predicate, refusing errors or unexpected results.
  (define (candidate)
    (define plan (hash-ref folds key #f))
    (define name (and (pair? key) (equal? (car key) 'core) (pair? (cdr key)) (cadr key)))
    (define expected (hash-ref approved-evaluators name #f))
    (cond
      [(and expected (equal? plan expected))
       (define evaluator (hash-ref evaluators (cadr plan) #f))
       (match arguments
         [(list argument)
          (cond
            [(procedure? evaluator)
             (with-handlers ([exn:fail? (lambda (_) (primitive-fold-declined))])
               (call-with-values (lambda () (evaluator argument))
                 (case-lambda
                   [(result) (if (boolean? result) (primitive-fold-success result) (primitive-fold-declined))]
                   [results (primitive-fold-declined)])))]
            [else (primitive-fold-declined)])]
         [_ (primitive-fold-declined)])]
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
