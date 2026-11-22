#lang webracket/base

(require racket/list
         racket/string)

;; check : any/c symbol? -> void?
;;   Fail visibly when a value crossing the provider boundary is incorrect.
(define (check value name)
  (unless value (error name "provider boundary regression")))

;; A provider calls an application closure that mutates application state.
(define comparisons (box 0))
(define less?
  (lambda (a b)
    (set-box! comparisons (add1 (unbox comparisons)))
    (< a b)))
(check (equal? (filter (lambda (n) (less? 0 n)) '(-1 1 2)) '(1 2)) 'callback)
(check (positive? (unbox comparisons)) 'callback-state)
(check (equal? (sort '(3 1 2) less?) '(1 2 3)) 'public-sort)

;; A provider returns application objects without copying their identity.
(define payload (box 'shared))
(define kept (filter (lambda (v) (eq? v payload)) (list payload (box 'other))))
(check (and (= (length kept) 1) (eq? (car kept) payload)) 'shared-value)
(set-box! (car kept) 'changed)
(check (eq? (unbox payload) 'changed) 'shared-mutation)

;; This needs initialized regexp and string providers, including their constants.
(check (equal? (string-trim "  ready  ") "ready") 'provider-initialization)
(check (equal? (string-join '("a" "b") ":") "a:b") 'provider-constants)

;; The exception crosses from provider code into an application handler.
(check (with-handlers ([exn:fail:contract? (lambda (e) #t)])
         (string-trim #f)
         #f)
       'provider-exception)
(js-log "provider-module-ok")
