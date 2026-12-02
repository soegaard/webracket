#lang webracket/base

(require "provider.rkt" (prefix-in again: "provider.rkt"))
(unless (and (eq? shared again:shared) (eq? read-shared again:read-shared)
             (eq? last-binding again:binding191) (eq? (cdr last-binding) shared)
             (= (length order) 192) (= (car order) 191) (= (car (reverse order)) 0)
             (eq? early? #t) (eq? values-ok? #t) (even-step? 12) (not (even-step? 11)))
  (error 'initializer-splitting "initialization order, binding identity or checks changed"))
(bump!)
(again:bump!)
(unless (and (= (read-shared) 2) (= (again:read-shared) 2))
  (error 'initializer-splitting "captured mutable state changed"))
(displayln (list 'initializer-splitting-ok version))
