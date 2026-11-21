#lang webracket/base

(require indexed-db
         (only-in webracket/unsafe/standard js-typeof))

;;;
;;; indexed-db.ffi
;;;

;; Focused tests for the `indexed-db` wrapper library.
;;
;; Build:
;;   racket ../webracket.rkt --browser test-indexed-db.rkt


(define (check-equal got want label)
  (unless (equal? got want)
    (error 'check-equal label)))

(define (check-true got label)
  (unless got
    (error 'check-true label)))

(define results
  (list
 (list "IndexedDB wrappers"
       (let ()
         (define db (indexed-db))
         (check-true (indexed-db? db) "indexed-db predicate")
         (check-equal (js-typeof (indexed-db-raw db))
                      "object"
                      "indexed-db raw type")
         #t))))

;; Emit every result explicitly: module initialization discards expression values.
(js-log (format "~s" results))
