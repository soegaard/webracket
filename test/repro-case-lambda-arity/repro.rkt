#lang webracket/base

(provide factory)

;; A caught arity exception must not print the rejected procedure first.
(define factory (case-lambda [() 0] [(x) x]))
(displayln
 (with-handlers ([exn:fail:contract:arity? (lambda (_) 'caught)])
   (factory 1 2)))
