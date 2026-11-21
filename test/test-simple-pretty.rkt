#lang webracket/base

(require webracket/pretty)

;;;
;;; simple-pretty smoke test
;;;

;; Exercise the public webracket/pretty module.
;;
;; Build:
;;   racket ../webracket.rkt -r test-simple-pretty.rkt


(define (check-equal got want label)
  (unless (equal? got want)
    (error 'check-equal (format "~a: got ~s want ~s" label got want))))

(define results
  (list
 (list "webracket/pretty module"
       (let ()
         (check-equal (pretty-format '(1 2 3) #:mode 'write) "(1 2 3)" "format smoke test")
         #t))))

;; Emit every result explicitly: module initialization discards expression values.
(js-log (format "~s" results))
