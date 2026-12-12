#lang racket/base

;; Only the positional counts of entries explicitly using pad-missing cross
;; this boundary. The runtime supplies the actual Wasm forms for validation.
(require racket/list racket/match racket/string
         (only-in "primitive-semantics.rkt" primitive-semantics-entries primitive-semantics-name
                  primitive-semantics-arity primitive-semantics-wasm-call))
(provide primitive-padded-call-arities primitive-runtime-arity-error? check-padded-wasm-entry!)

;; primitive-padded-call-arities : (hasheq/c symbol? (listof exact-nonnegative-integer?))
;;   Project the checked positional counts for core Wasm calls that pad with $missing.
(define primitive-padded-call-arities
  (for/hasheq ([entry (in-list primitive-semantics-entries)]
               #:when (memq (primitive-semantics-wasm-call entry) '(pad-missing pad-missing/runtime-arity)))
    (values (primitive-semantics-name entry) (primitive-semantics-arity entry))))

(define runtime-arity-error-names
  (for/hasheq ([entry (in-list primitive-semantics-entries)]
               #:when (eq? (primitive-semantics-wasm-call entry) 'pad-missing/runtime-arity))
    (values (primitive-semantics-name entry) #t)))

;; primitive-runtime-arity-error? : symbol? -> boolean?
;;   Identify direct calls that evaluate their operands and raise a guest arity exception.
(define (primitive-runtime-arity-error? name)
  (hash-has-key? runtime-arity-error-names name))

;; function-type : symbol? list? -> (or/c list? #f)
;;   Resolve a function's named type, including declarations inside rec groups.
(define (function-type name declarations)
  (for/or ([decl (in-list declarations)])
    (match decl
      [`(rec ,types ...) (function-type name types)]
      [`(type ,(== name) (func ,parts ...)) parts]
      [_ #f])))

;; value-signature : list? -> list?
;;   Extract the ordered parameter and result types, stripping local parameter names.
(define (value-signature parts)
  (append-map
   (lambda (part)
     (match part
       [`(param ,(? symbol? name) ,type) #:when (string-prefix? (symbol->string name) "$")
        (list `(param ,type))]
       [`(,(and tag (or 'param 'result)) ,types ...)
        (for/list ([type (in-list types)]) (list tag type))]
       [_ '()]))
   parts))

;; indirect-call-types : datum? -> list?
;;   Read the target types used by the invoker's actual typed calls.
(define (indirect-call-types form)
  (match form
    [`(,(or 'call_ref 'return_call_ref) ,type ,_ ...) (list type)]
    [(? list?) (append-map indirect-call-types form)]
    [_ '()]))

;; check-padded-wasm-entry! : symbol? list? list? list? list? -> void?
;;   Check the registered definition or split import against its shared type and invoker.
(define (check-padded-wasm-entry! name counts declarations entry invoker)
  (define type (for/first ([part (in-list (cddr entry))]
                           #:when (match part [`(type ,_) #t] [_ #f]))
                 (cadr part)))
  (define signature (and type (function-type type declarations)))
  (unless signature
    (error 'check-padded-wasm-entry! "~a: missing or unresolved Wasm function type ~s" name type))
  (define expected (append (make-list (last counts) '(param (ref eq))) '((result (ref eq)))))
  (define inline (value-signature (cddr entry)))
  (unless (and (equal? (value-signature signature) expected)
               (or (null? inline) (equal? inline expected)))
    (error 'check-padded-wasm-entry! "~a: ~a signature disagrees with ~a padded slots and one result"
           name type (last counts)))
  (define targets (remove-duplicates (indirect-call-types invoker)))
  (unless (equal? targets (list type))
    (error 'check-padded-wasm-entry! "~a: Wasm entry type ~a disagrees with invoker target ~s" name type targets)))
