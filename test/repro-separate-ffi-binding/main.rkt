#lang webracket/base
(require "alias.rkt"
         (prefix-in direct: "library.rkt")
         (prefix-in user: "shadow.rkt")
         (only-in webracket/unsafe/standard js-finite?)
         (for-syntax racket/base
                     (only-in webracket/private/ffi unsafe-ffi-primitive)))

(define-syntax (host-lookup? stx)
  (datum->syntax stx (procedure? (unsafe-ffi-primitive 'js-finite?))))
(displayln (host-lookup?))
(displayln (eq? lookup direct:lookup))
(displayln (js-finite? 1.0))
(define finite? (lookup 'js-finite?))
(displayln (not (finite? +inf.0)))
(displayln ((user:unsafe-ffi-primitive 'user-binding)))
(displayln (answer))

;; Retain the dependency for expansion without initializing an unused child.
(module+ test
  (require webracket/unsafe/document)
  (displayln (js-create-element "should-not-be-created")))
