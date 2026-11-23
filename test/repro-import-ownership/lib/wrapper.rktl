#lang racket/base
(require "ast.rktl")
(provide result)

;; result : -> symbol?
;;   Keep a transitive .rktl dependency in the cached expansion graph.
(define (result) (relation-operator (relation 'ok 1 2)))
