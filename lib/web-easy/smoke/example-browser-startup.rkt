#lang webracket/base

;;;
;;; Web Easy Startup Sample
;;;

;; A small application for measuring navigation through the first rendered frame.
;; The browser benchmark also exercises both observable updates after startup.

(require web-easy)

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
