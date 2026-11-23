#lang racket/base
(require "ast.rktl" "lower.rktl")
(provide resolve)

;; resolve : string? -> list?
;;   Read the public accessor while the lowerer's private names are in the graph.
(define (resolve text)
  (define ast (lower text))
  (list (relation-operator ast) (relation-left ast) (relation-right ast)))
