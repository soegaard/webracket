#lang webracket/base
(require (only-in '#%kernel [call-with-output-file kernel-output-file]))

;; probe : path-string? procedure? -> any/c
;;   Retain the native six-argument call without opening a file during expansion.
(define (probe path proc)
  (kernel-output-file path proc 'binary 'error #o666 #f))

(displayln (procedure? probe))
