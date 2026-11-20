#lang racket/base

(provide eval-module-datum
         module-top-level-ids)

(require racket/list
         racket/match
         racket/runtime-path
         (only-in "../pkgs/webracket-lib/compiler/webify/module-adapter.rkt"
                  strip-correlated))

(define-runtime-path module-variable-path
  "../pkgs/webracket-lib/compiler/webify/module-variable.rkt")

;; plain-module-datum : any/c -> any/c
;;   Remove syntax and correlated wrappers before evaluating generated code.
(define (plain-module-datum datum)
  (strip-correlated (if (syntax? datum) (syntax->datum datum) datum)))

;; eval-module-datum : any/c any/c [#:before (listof any/c)] -> any/c
;;   Evaluate generated module code and an observation with the reference cell runtime.
(define (eval-module-datum datum observation #:before [before '()])
  (parameterize ([current-namespace (make-base-namespace)])
    (namespace-require `(file ,(path->string module-variable-path)))
    (eval `(begin ,@before ,(plain-module-datum datum) ,observation))))

;; module-top-level-ids : any/c -> (listof symbol?)
;;   Collect top-level definitions, including definitions in nested begin forms.
(define (module-top-level-ids datum)
  (match (plain-module-datum datum)
    [`(begin ,forms ...) (append-map module-top-level-ids forms)]
    [`(define ,(? symbol? id) ,_) (list id)]
    [`(define-values (,ids ...) ,_) ids]
    [_ '()]))
