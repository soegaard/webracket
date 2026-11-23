#lang webracket/base
(require (for-syntax racket/base))
;; message : syntax? -> syntax?
;;   Use host formatting without introducing a runtime formatting dependency.
(define-syntax (message stx) (datum->syntax stx (format "~x" 255)))
(displayln (message))
