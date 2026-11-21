#lang webracket/base

(require web-easy
         racket/list
         racket/string
         browser/dom)

;;;
;;; web-easy Browser Destroy Smoke Example
;;;

;; Minimal browser app for renderer-destroy lifecycle smoke tests.

(require (only-in racket/format ~a))


(define @count (@ 0))

(define app-renderer #f)

(set! app-renderer
  (render
   (window
    (vpanel
     (text (~> @count (lambda (n) (~a n))))
     (button "inc"
             (lambda ()
               (<~ @count add1)))
     (button "destroy"
             (lambda ()
               (renderer-destroy app-renderer)))))))

(mount-renderer! app-renderer)
