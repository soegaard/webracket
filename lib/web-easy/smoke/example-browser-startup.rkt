#lang webracket/base

;;;
;;; Web Easy Startup Sample
;;;

;; A small application for measuring navigation through the first rendered frame.
;; The browser benchmark also exercises both observable updates after startup.

(require (rename-in web-easy [render render/plain] [mount-renderer! mount-renderer!/plain])
         (only-in racket/include include/reader)
         (for-syntax racket/base))

(begin-for-syntax
  ;; read-syntax/skip-first-line : any/c input-port? -> any
  ;;   Include benchmark spans without their language declaration.
  (define (read-syntax/skip-first-line source in)
    (read-line in)
    (read-syntax source in)))

(include/reader "startup-spans.rkt" read-syntax/skip-first-line)

(define @count (@ 0))
(define @name  (@ "Alice"))

(define app-renderer
  (render
   (window
    (group "Startup sample" #:id "startup-sample"
     (vpanel
      (hpanel
       (text #:id "startup-count" (~> @count number->string))
       (button "Increment" #:id "startup-increment"
               (lambda () (<~ @count add1))))
      (input #:id "startup-name" @name
             (lambda (value) (:= @name value)))
      (text #:id "startup-greeting" @name))))))

(mount-renderer! app-renderer)
