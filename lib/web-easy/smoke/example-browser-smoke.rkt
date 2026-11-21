#lang webracket/base

(require web-easy
         racket/list
         racket/string
         browser/dom)

;;;
;;; web-easy Browser Smoke Example
;;;

;; Minimal browser smoke app that renders a counter and mounts it to the document body.

(require (only-in racket/format ~a))


(define @count (@ 0))

(define app-renderer
  (render
   (window
    (vpanel
     (text (~> @count (lambda (n) (~a n))))
     (button "inc"
             (lambda ()
               (<~ @count add1)))))))

(mount-renderer! app-renderer)
