#lang webracket/base

(require (for-syntax racket/base))
(provide version shared read-shared bump! order early? values-ok? last-binding even-step?)

(define version 1)
(define order '())
(define shared (box 0))
;; record! : exact-integer? -> void?
;;   Expose the order of every definition, including definitions in later stages.
(define (record! n) (set! order (cons n order)))
;; read-shared : -> exact-integer?
;;   Capture the same mutable object exported by this module.
(define (read-shared) (unbox shared))
;; bump! : -> void?
;;   Update that object through an exported closure.
(define (bump!) (set-box! shared (add1 (unbox shared))))

;; define-bindings : syntax? -> syntax?
;;   Keep a large, reproducible initializer in a small standalone fixture.
(define-syntax (define-bindings stx)
  (with-syntax ([(binding ...)
                 (for/list ([i (in-range 192)])
                   (datum->syntax stx (string->symbol (format "binding~a" i))))]
                [(index ...) (for/list ([i (in-range 192)]) (datum->syntax stx i))])
    #'(begin (provide binding ...)
             (define binding (begin (record! index) (cons index shared))) ...)))
(define-bindings)
(define last-binding binding191)
(define early?
  (with-handlers ([exn:fail:contract:variable? (lambda (_) #t)]) later))
(define later 9)
(define values-ok?
  (with-handlers ([exn:fail:contract:arity? (lambda (_) #t)])
    (let ([single (values 1 2)]) single)))
;; even-step? : exact-nonnegative-integer? -> boolean?
;;   Exercise recursive closures initialized alongside the exported values.
(define (even-step? n) (if (= n 0) #t (odd-step? (sub1 n))))
;; odd-step? : exact-nonnegative-integer? -> boolean?
;;   Retain the mutually recursive binding identity across initialization stages.
(define (odd-step? n) (if (= n 0) #f (even-step? (sub1 n))))

;; define-factories : syntax? -> syntax?
;;   Reproduce Web Easy's large initialization continuation after a local struct.
(define-syntax (define-factories stx)
  (with-syntax ([(factory ...)
                 (for/list ([i (in-range 192)])
                   (datum->syntax stx (string->symbol (format "factory~a" i))))]
                [(index ...) (for/list ([i (in-range 192)]) (datum->syntax stx i))])
    #'(begin
        (provide factories factory-value factory-shared factory-order)
        (define-values (factories factory-value factory-shared factory-order)
          (let ()
            (struct item (value shared marker) #:transparent)
            (define captured (box 7))
            (define steps '())
            (define factory
              (begin
                (set! steps (cons index steps))
                (case-lambda
                  [() (item index captured 'default)]
                  [(delta) (item (+ index delta) captured 'adjusted)]))) ...
            (values (vector factory ...) item-value item-shared (reverse steps)))))))
(define-factories)
