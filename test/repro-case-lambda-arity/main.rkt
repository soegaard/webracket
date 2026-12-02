#lang webracket/base

(require "repro.rkt")

;; contains? : string? string? -> boolean?
;;   Check an exception message using only bootstrap string primitives.
(define (contains? text part)
  (define n (string-length part))
  (let loop ([i 0])
    (cond
      [(> (+ i n) (string-length text)) #f]
      [(string=? (substring text i (+ i n)) part) #t]
      [else (loop (add1 i))])))

;; arity-error? : (-> any) string? -> boolean?
;;   Require a Racket arity exception with the expected argument count.
(define (arity-error? thunk given)
  (with-handlers ([exn:fail:contract:arity?
                   (lambda (e)
                     (and (contains? (exn-message e) "arity mismatch")
                          (contains? (exn-message e) given)))])
    (thunk)
    #f))

(define calls 0)
(define with-rest
  (case-lambda
    [(x) (set! calls (add1 calls)) x]
    [(x y z . more) (set! calls (add1 calls)) (list x y z more)]))

(unless (and (= (factory) 0)
             (= (factory 7) 7)
             (equal? (procedure-arity factory) '(0 1))
             (arity-error? (lambda () (factory 1 2)) "given: 2")
             (arity-error? (lambda () (apply factory '(1 2))) "given: 2")
             (arity-error? (lambda () (with-rest)) "given: 0")
             (arity-error? (lambda () (apply with-rest '(1 2))) "given: 2")
             (= calls 0)
             (= (with-rest 8) 8)
             (equal? (with-rest 1 2 3 4 5) '(1 2 3 (4 5)))
             (= calls 2))
  (error 'case-lambda-arity "exception or dispatch behavior changed"))

(displayln '(case-lambda-arity-ok))
