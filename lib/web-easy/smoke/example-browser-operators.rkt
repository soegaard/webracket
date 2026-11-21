#lang webracket/base

(require (only-in racket/format ~a)
         web-easy
         racket/list
         racket/string
         browser/dom)

;;;
;;; web-easy Browser Operators Smoke Example
;;;

;; Minimal browser app for ~#> and λ<~ smoke tests.



(define @count (@ 0))
(define inc!   (λ<~ @count add1))
(define @even  (~#> @count even?))

(define app-renderer
  (render
   (window
    (vpanel
     (text (~> @count (lambda (n)
                        (~a "count:" n))))
     (text (~> @even (lambda (n)
                       (~a "even:" n))))
     (button "inc" inc!)))))

(mount-renderer! app-renderer)
