;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; File:         takl.sch
; Description:  TAKL benchmark from the Gabriel tests
; Author:       Richard Gabriel
; Created:      12-Apr-85
; Modified:     12-Apr-85 10:07:00 (Bob Shaw)
;               22-Jul-87 (Will Clinger)
; Language:     Scheme
; Status:       Public Domain
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; listn : natural? -> list?
;;   Represent n by a descending list of length n.
(define (listn n)
  (if (= n 0) '() (cons n (listn (- n 1)))))

;; shorterp : list? list? -> boolean?
;;   Compare lengths by walking both lists until one runs out.
(define (shorterp x y)
  (and (not (null? y))
       (or (null? x) (shorterp (cdr x) (cdr y)))))

;; mas : list? list? list? -> list?
;;   Run Takeuchi recursion on list tails, returning a suffix of an input.
(define (mas x y z)
  (if (shorterp y x)
      (mas (mas (cdr x) y z)
           (mas (cdr y) z x)
           (mas (cdr z) x y))
      z))
