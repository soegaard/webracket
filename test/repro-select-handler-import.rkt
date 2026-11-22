#lang racket/base

;; Separate compilation used to reject the private select-handler/no-breaks import.
(displayln
 (with-handlers ([exn:fail? (lambda (_) 'caught)])
   (error 'probe "expected failure")))
