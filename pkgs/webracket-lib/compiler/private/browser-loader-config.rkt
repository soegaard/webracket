#lang racket/base

(provide default-browser-load-concurrency browser-load-concurrency?)

;; Default number of concurrent browser artifact preparations.
(define default-browser-load-concurrency 4)

;; browser-load-concurrency? : any/c -> boolean?
;;   Accept positive integers representable exactly by the JavaScript loader.
(define (browser-load-concurrency? value)
  (and (exact-positive-integer? value) (<= value 9007199254740991)))
