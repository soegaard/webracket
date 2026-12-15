#lang racket/base

(require nanopass rackunit
         (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                  LANF+closure datum loop-advance-stride scan-direction)
         (only-in "../pkgs/webracket-lib/compiler/private/structs.rkt" variable))

(define s #'source)
(define label (variable #'loop))
(define i (variable #'i))
(define a (variable #'a))
(define b (variable #'b))
(define next (variable #'next))
(define carried (list a b))

;; edge : list? [number? variable? variable? variable?] -> Expr
;;   Construct a normalized transfer with explicit successor arguments.
(define (edge args [step 1] [target label] [input i] [output next])
  (with-output-language (LANF+closure Expr)
    `(let-values ,s ()
       (let-values ,s (((,next) (primapp ,s ,'+ ,input (quote ,s ,(datum s step)))))
         (loop-jump ,s ,target ,output ,args ...)))))

(module+ test
  (define advance (edge carried))
  (define work    (edge (list b a)))
  (check-equal? (scan-direction advance work label i carried) 'advance-true)
  (check-equal? (scan-direction work advance label i carried) 'advance-false)
  (check-not-false (loop-advance-stride (edge '() 3) label i '()))
  (for ([bad (list work (edge (list a a)) (edge (list a)) (edge carried 1.0)
                   (edge carried 2) (edge carried 1 (variable #'other))
                   (edge carried 1 label a) (edge carried 1 label i i))])
    (check-false (scan-direction bad work label i carried))))
