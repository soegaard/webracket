#lang racket/base

(provide choose read-via)

;; choose : any/c [any/c] [#:left any/c] [#:right any/c] -> list?
;;   Distinguish optional positional arguments from reordered keyword arguments.
(define (choose first [second 'default] #:left [left 'left] #:right [right 'right]) ; Defaults: 'default, 'left, and 'right.
  (list first second left right))

;; read-via : procedure? path-string? -> string?
;;   Call a first-class native keyword procedure through an opaque module boundary.
(define (read-via proc path)
  (proc path (lambda (in) (read-string 3 in)) #:mode 'binary))
