#lang racket/base

(require (prefix-in native: racket/string))

(provide native-string-checks)

;; This genuine initialization effect must survive pruning unused trim code.
(displayln "native-string-initialized")

;; native-string-checks : -> boolean?
;;   Exercise ordinary string operations expanded in an imported Racket module.
(define (native-string-checks)
  (and (eq? (native:string-contains? "alpha" "ph") #t)
       (native:string-prefix? "alpha" "al")
       (native:string-suffix? "alpha" "ha")))
