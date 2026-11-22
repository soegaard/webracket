#lang racket/base

(provide wrap-expr/c macro-expr/c)

;; macro-expr/c : any/c any/c any/c -> any/c
;;   Preserve the contract passed by a normally expanded wrap-expr/c call.
(define (macro-expr/c _arg? _expr-name contract)
  contract)

;; wrap-expr/c : syntax? syntax? keyword-args ... -> syntax?
;;   Erase syntax-time contract checks while preserving expression evaluation.
(define (wrap-expr/c _ctc-expr expr
                     #:arg? [arg? #t]
                     #:positive [pos-source 'from-macro]
                     #:negative [neg-source 'use-site]
                     #:name [expr-name #f]
                     #:macro [macro-name #f]
                     #:context [ctx #f]
                     #:phase [phase 0])
  (void arg? pos-source neg-source expr-name macro-name ctx phase)
  expr)
