#lang webracket/base

(require web-easy
         racket/list
         racket/string
         browser/dom)

;;;
;;; web-easy Browser Group Legend Example
;;;

;; Smoke example focused on group/fieldset legend rendering.



(define @title (@ "Visual Check"))
(define @body  (@ "inside"))

(define app-renderer
  (render
   (window
    (vpanel
     (group @title
            (text @body))))))

(mount-renderer! app-renderer)
