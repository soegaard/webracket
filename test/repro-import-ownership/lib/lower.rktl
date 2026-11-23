#lang racket/base
(require "ast.rktl")
(provide lower)

;; relation-operator : string? -> (or/c symbol? #f)
;;   Interpret scanner text using a private binding that shadows the AST accessor.
(define (relation-operator text)
  (cond [(string=? text "=") 'equal]
        [(string=? text "<") 'less-than]
        [(string=? text ">") 'greater-than]
        [(string=? text "≤") 'less-or-equal]
        [(string=? text "≥") 'greater-or-equal]
        [(string=? text "≠") 'not-equal]
        [else #f]))

;; lower : string? -> relation?
;;   Construct a relation from scanner text.
(define (lower text)
  (relation (relation-operator text) 1 2))
