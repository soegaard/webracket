#lang webracket/base
(require (only-in '#%kernel [copy-file kernel-copy-file]))

;; probe : path-string? path-string? -> void?
;;   Retain the native five-argument copy call.
(define (probe src dest)
  (kernel-copy-file src dest #f #o600 #t))

(displayln (procedure? probe))
