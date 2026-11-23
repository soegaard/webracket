#lang racket/base

(provide render)

;; render : any/c -> string?
;;   Exercise a native format reference whose import is repaired after extraction.
(define (render x) (format "~a" x))
