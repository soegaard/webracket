#lang webracket/base

(require web-easy
         racket/list
         racket/string
         browser/dom)

;;;
;;; web-easy Browser Input Smoke Example
;;;

;; Minimal browser app for two-way input binding smoke tests.



(define @name (@ "alice"))

(define app-renderer
  (render
   (window
    (vpanel
     (input @name
            (lambda (new-value)
              (:= @name new-value)))
     (text @name)))))

(mount-renderer! app-renderer)
