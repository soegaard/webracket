#lang webracket/base

(require (only-in browser/document document-create-element document-body)
         (only-in browser/element element-set-attribute! element-append!
                  element-get-bounding-client-rect)
         (only-in browser/domrect dom-rect-left dom-rect-top dom-rect-width dom-rect-height))

;; Original browser repro, independent of the math editor and its assets.
(define stage (document-create-element "div"))
(element-set-attribute! stage "style"
                        "position:fixed;left:10px;top:20px;width:100px;height:40px")
(element-append! (document-body) stage)
(with-handlers ([exn:fail? (lambda (error) (displayln (list 'rectangle 'error (exn-message error))))])
  (define rect (element-get-bounding-client-rect stage))
  (displayln (list 'rectangle (dom-rect-left rect) (dom-rect-top rect)
                   (dom-rect-width rect) (dom-rect-height rect))))
