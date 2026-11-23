#lang racket/base
(require "ast.rktl")
(provide text-operator)

;; relation-operator : string? -> symbol?
;;   Retain a private runtime helper referenced hygienically by an exported macro.
(define (relation-operator text)
  (if (string=? text "<") 'private-less 'private-other))

(define-syntax-rule (text-operator text) (relation-operator text))
