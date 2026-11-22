#lang webracket/base

(provide current advance! shared get-shared apply-from-module fail!
         implementation-value unused-export)

(define current 0)
(define shared (box 'initial))
(define implementation-value 100)
(define unused-export 'retained)

;; adjust : integer? -> integer?
;;   Supply the private implementation changed by the rebuild regression.
(define (adjust n) (+ n 1))

;; advance! : -> integer?
;;   Update the exported binding so consumers must observe its live cell.
(define (advance!)
  (set! current (adjust current))
  current)

;; get-shared : -> box?
;;   Return the exact object exported through another binding.
(define (get-shared) shared)

;; apply-from-module : procedure? any/c -> any/c
;;   Invoke a consumer closure using the shared procedure representation.
(define (apply-from-module f value) (f value))

;; fail! : -> none/c
;;   Raise an exception that a consumer can handle.
(define (fail!) (error 'counter "cross-module exception"))

(js-log "counter-init")
