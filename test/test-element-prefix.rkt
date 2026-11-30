#lang webracket/base

(require (only-in browser/element dom-element element-prefix)
         (only-in webracket/unsafe/standard js-eval js-null))

(define assertions 0)

;; check : any/c any/c string? -> void?
;;   Check the public result and expose actual values if an assertion fails.
(define (check actual expected label)
  (unless (equal? actual expected)
    (raise-arguments-error 'element-prefix-regression label
                           "expected" expected "actual" actual))
  (set! assertions (add1 assertions)))

;; check-prefix : external/raw (or/c #f string?) string? -> void?
;;   Exercise the same browser Element through wrapped and raw receivers.
(define (check-prefix raw expected label)
  (check (element-prefix (dom-element raw)) expected (string-append label " wrapped"))
  (check (element-prefix raw) expected (string-append label " raw")))

;; Original repro: an ordinary HTML element must return exactly #f, not '().
(check-prefix (js-eval "document.createElement('div')") #f "HTML without prefix")
(check-prefix (js-eval "document.createElementNS('http://www.w3.org/2000/svg', 'rect')")
              #f "SVG without prefix")
(check-prefix (js-eval "document.createElementNS('http://www.w3.org/2000/svg', 'svg:rect')")
              "svg" "SVG with prefix")

;; named-contract-error? : any/c -> boolean?
;;   Preserve receiver validation and the public operation's error name.
(define (named-contract-error? receiver)
  (with-handlers ([exn:fail:contract?
                   (lambda (error)
                     (define message (exn-message error))
                     (define prefix "element-prefix: contract violation")
                     (and (>= (string-length message) (string-length prefix))
                          (string=? (substring message 0 (string-length prefix)) prefix)))])
    (element-prefix receiver)
    #f))

(for ([receiver (list #f 42 "div" (dom-element #f) (js-null) (dom-element (js-null)))])
  (check (named-contract-error? receiver) #t "invalid receiver"))

(displayln (list 'element-prefix-ok assertions))
