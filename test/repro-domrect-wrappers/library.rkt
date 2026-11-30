#lang racket/base

(require browser/document browser/element)
(provide make-fixture-rectangle rectangle-width)

;; rectangle-width : -> exact-positive-integer?
;;   Supply a value that can change without changing this module's interface.
(define (rectangle-width) 100)

;; make-fixture-rectangle : -> (values dom-element? dom-rect?)
;;   Return a real host rectangle wrapped by the element provider.
(define (make-fixture-rectangle)
  (define stage (document-create-element "div"))
  (element-set-attribute! stage "style"
                          (string-append "position:fixed;left:10px;top:20px;width:"
                                         (number->string (rectangle-width)) "px;height:40px"))
  (element-append! stage (document-create-text-node "rectangle"))
  (element-append! (document-body) stage)
  (values stage (element-get-bounding-client-rect stage)))
