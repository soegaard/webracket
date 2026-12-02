#lang webracket/base

(require "provider.rkt" (prefix-in again: "provider.rkt"))
(unless (and (eq? shared again:shared) (eq? read-shared again:read-shared)
             (eq? bump! again:bump!) (eq? wr-unit-user shared)
             (equal? order '(third second first)) (eq? early? #t) (eq? values-ok? #t))
  (error 'binding-startup "initialization order, binding identity or checks changed"))
(bump!)
(again:bump!)
(define-values (got-version got-shared) (webify-linklet-proc$1))
(unless (and (= (read-shared) 2) (= (again:read-shared) 2)
             (= got-version version) (eq? got-shared shared))
  (error 'binding-startup "shared exports or multiple values changed"))
(displayln (list 'binding-startup-ok version))
