#lang racket/base

(require racket/list racket/match)

(provide pair-selector-primitives pair-selector-arity-checks pair-selector-arguments
         pair-literal-accessor-examples pair-literal-accessor-refusals
         pair-selector-context-cases module-pair-selector-cases pair-selector-imports)

(define pair-selector-primitives
  '(caaar caadr cadar cdaar cdadr cddar
    caaaar caaadr caadar caaddr cadaar cadadr caddar
    cdaaar cdaadr cdadar cdaddr cddaar cddadr cdddar cddddr))

(define pair-selector-arity-checks (make-list (length pair-selector-primitives) '(#f #t #f #f #f)))

;; pair-selector-arguments : symbol? -> list?
;;   Build quoted probes from the selected value outward, with a failure at each depth.
(define (pair-selector-arguments name)
  (define str (symbol->string name))
  (define letters (string->list (substring str 1 (sub1 (string-length str)))))
  ;; arguments : any/c (listof char?) -> list?
  ;;   Turn a value and its access path into a single quoted argument.
  (define (arguments leaf path)
    (define value
      (for/fold ([tree leaf]) ([step (in-list path)])
        (case step
          [(#\a) (cons tree 'other-cdr)]
          [(#\d) (cons 'other-car tree)])))
    (list `(quote ,value)))
  (list* (arguments #f letters) (arguments '(chosen . tail) letters)
         (for/list ([depth (in-range (length letters))])
           (arguments 'non-pair (take-right letters depth)))))

(define pair-literal-accessor-examples
  '((car (car '(#f . z)) #f)
    (cdr (cdr '(a . z)) z)
    (caar (caar '((#f . b) . z)) #f)
    (cdar (cdar '((a . b) . z)) b)
    (cadr (cadr '(a b)) b)
    (caddr (caddr '(a b c)) c)
    (cadddr (cadddr '(a b c d)) d)
    (cddr (cddr '(a b . z)) z)
    (cdddr (cdddr '(a b c . z)) z)
    (list-ref (list-ref '(a #f c) 1) #f)))

(define pair-literal-accessor-refusals
  '((caar (caar '(a)) contract)
    (cdar (cdar '(() . z)) contract)
    (cadr (cadr '(a b . z)) (returned b))
    (caddr (caddr '(a b)) contract)
    (cadddr (cadddr '(a b c)) contract)
    (cddr (cddr '(a . z)) contract)
    (cdddr (cdddr '(a b . z)) contract)
    (list-ref (list-ref '(a b . z) 1) (returned b))
    (list-ref (list-ref '(a) 1) contract)
    (list-ref (list-ref '(a) -1) contract)
    (list-ref (list-ref '(a) 0.0) contract)
    (list-ref (list-ref '(a) 18446744073709551616) contract)
    (car (car (quote-syntax (a . b))) contract)
    (cdr (cdr '()) contract)))

(define pair-selector-context-cases
  (append
   (for/list ([row (in-list pair-literal-accessor-examples)])
     (match-define (list name expr result) row)
     (list (string->symbol (format "pair-~a-literal" name)) expr `(returned ,result)))
   (for/list ([row (in-list pair-literal-accessor-refusals)] [n (in-naturals)])
     (list (string->symbol (format "pair-~a-literal-refusal-~a" (car row) n)) (cadr row) (caddr row)))
   '((pair-deep-selector-direct (caaar '(((a)))) (returned a))
     (pair-deep-selector-first-class (runtime-apply cddddr (list '(a b c d . z))) (returned z))
     (pair-deep-selector-checked-prefix (runtime-apply caadr (list '(a b))) contract)
     (pair-selector-operand-once
      (let ([calls 0])
        (define (produce)
          (set! calls (add1 calls))
          '(((#f))))
        (let ([selected (caaar (produce))])
          (list selected calls)))
      (returned (#f 1)))
     (pair-nested-constructor-order
      (let ([seen '()])
        (define (record v)
          (set! seen (cons v seen))
          v)
        (define chosen (caar (cons (cons (record 'inner-car) (record 'inner-cdr)) (record 'outer-cdr))))
        (list chosen (reverse seen)))
      (returned (inner-car (inner-car inner-cdr outer-cdr))))
     (pair-nested-constructor-quoted-field
      (let ([calls 0])
        (define chosen (cdar (cons '(a . b) (begin (set! calls (add1 calls)) 'tail))))
        (list chosen calls))
      (returned (b 1)))
     (pair-nested-constructor-value-count
      (caar (cons '(a . b) (values 'first 'second)))
      arity)
     (pair-selector-lexical-shadow
      (let ([cddr (lambda (xs) (values xs 'shadow))])
        (let ([selected (cddr '(a b . z))]) selected))
      arity))))

(define pair-selector-imports
  '((require (only-in racket/base [caaar renamed-caaar] [cddddr renamed-cddddr] [list-ref renamed-pair-list-ref]))))

(define module-pair-selector-cases
  '((pair-renamed-three-step (renamed-caaar '(((a)))) (returned a))
    (pair-renamed-four-step (runtime-apply renamed-cddddr (list '(a b c d . z))) (returned z))
    (pair-renamed-quoted-index (renamed-pair-list-ref '(a #f c) 1) (returned #f))))
