#lang webracket/base

(require (only-in racket/format ~a)
         web-easy
         racket/list
         racket/string
         browser/dom)

;;;
;;; web-easy Browser Menu Keyboard Example
;;;

;; Smoke example focused on keyboard focus/activation for menu-item widgets.



(define @count (@ 0))

(define (inc!)
  (<~ @count add1))

(define app-renderer
  (render
   (window
    (vpanel
     (text (~> @count (lambda (n) (~a "count:" n))))
     (menu-bar
      (menu "Actions"
            (menu-item "inc" inc!)))))))

(mount-renderer! app-renderer)
