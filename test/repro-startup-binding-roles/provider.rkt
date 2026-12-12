#lang webracket/base

(provide version shared read-shared bump! order early? values-ok?
         wr-unit-user webify-linklet-proc$1 make-reader)

(define version 1)
(define order '())
;; record! : symbol? -> void?
;;   Make the initialization order observable to the consumer.
(define (record! name) (set! order (cons name order)))
(record! 'first)
(define shared (box 0))
;; read-shared : -> exact-integer?
;;   Read the single shared mutable object through an exported procedure.
(define (read-shared) (unbox shared))
;; make-reader : exact-integer? -> (exact-integer? -> exact-integer?)
;;   Return a unary closure whose environment belongs to the provider.
(define (make-reader offset)
  (lambda (x) (+ (read-shared) offset x)))
;; bump! : -> void?
;;   Mutate the same object seen through every import of this module.
(define (bump!) (set-box! shared (add1 (unbox shared))))
(record! 'second)
(define early?
  (with-handlers ([exn:fail:contract:variable? (lambda (_) #t)])
    later))
(define later 9)
(define values-ok?
  (with-handlers ([exn:fail:contract:arity? (lambda (_) #t)])
    (let ([single (values 1 2)]) single)))
;; Familiar-looking user names must not confer compiler-owned roles.
(define wr-unit-user (begin (record! 'third) shared))
;; webify-linklet-proc$1 : -> (values exact-integer? box?)
;;   Keep an ordinary procedure despite its initializer-like spelling.
(define (webify-linklet-proc$1) (values version shared))
