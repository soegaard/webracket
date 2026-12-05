#lang racket/base

(require racket/list racket/match
         (only-in "typed-comparison-cases.rkt" typed-comparison-alias))

(provide typed-count-primitives typed-count-arity-checks
         typed-count-cases module-typed-count-cases)

;; Each row supplies a primitive, arity, arguments, and an independent
;; observation of the normal result r. Characters and strings are observed
;; through their code points or content instead of the display printer.
(define examples
  '((char-upcase     1          (#\a)           (char->integer r) 65)
    (char-downcase   1          (#\A)           (char->integer r) 97)
    (char-foldcase   1          (#\A)           (char->integer r) 97)
    (char-titlecase  1          (#\a)           (char->integer r) 65)
    (integer->char   1          (#xE000)        (char->integer r) #xE000)
    (char->integer   1          (#\λ)           r 955)
    (string-ref      2          ("λβ" 1)        (char->integer r) 946)
    (string-append   variadic   ("λ" "β")       (string=? r "λβ") #t)
    (string->symbol  1          ("count-probe") r count-probe)))

(define typed-count-primitives (map car examples))

(define typed-count-arity-checks
  (for/list ([example (in-list examples)])
    (define arity (cadr example))
    (for/list ([n '(0 1 2 3 6)]) (or (eq? arity 'variadic) (equal? arity n)))))

;; typed-call-case : list? boolean? -> list?
;;   Exercise a trivial let with a direct or renamed primitive on run-time inputs.
(define (typed-call-case example renamed?)
  (match-define (list name _ inputs observation expected) example)
  (define binding (if renamed? (typed-comparison-alias name) name))
  (define args (take '(s i) (length inputs)))
  (define forward `(let ([x (,binding ,@args)]) x))
  (define result (if (eq? observation 'r) forward `(let ([r ,forward]) ,observation)))
  (list (string->symbol (format "typed-count-~a~a" name (if renamed? "-renamed" "")))
        `(runtime-apply (lambda ,args ,result) (list ,@inputs))
        `(returned ,expected)))

(define typed-count-cases
  (append
   (for/list ([example (in-list examples)]) (typed-call-case example #f))
   '((typed-count-symbol-contract
      (runtime-apply (lambda (s) (let ([x (string->symbol s)]) x)) (list #f)) contract)
     (typed-count-symbol-arity-zero (runtime-apply string->symbol '()) arity)
     (typed-count-symbol-arity-two (runtime-apply string->symbol (list "a" "b")) arity)
     (typed-count-symbol-operand-zero (let ([x (string->symbol (values))]) x) arity)
     (typed-count-symbol-operand-many (let ([x (string->symbol (values "a" "b"))]) x) arity)
     (typed-count-symbol-intern-and-effect
      (let ([count 0])
        (define sym (let ([x (string->symbol (begin (set! count (add1 count)) "count-once"))]) x))
        (list (eq? sym (string->symbol "count-once")) count)) (returned (#t 1)))
     (typed-count-symbol-unused-error (let ([unused (string->symbol #f)]) 42) contract)
     (typed-count-symbol-recursive-read (letrec ([x (let ([r (string->symbol x)]) r)]) x) contract)
     (typed-count-symbol-shadow
      (let ([calls 0])
        (define (string->symbol s) (set! calls (add1 calls)) (values 'a 'b))
        (define outcome (observe-single-result (lambda () (let ([x (string->symbol "a")]) x))))
        (list outcome calls)) (returned (arity 1))))))

(define module-typed-count-cases
  (for/list ([example (in-list examples)]) (typed-call-case example #t)))
