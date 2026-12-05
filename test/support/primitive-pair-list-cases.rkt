#lang racket/base

(require racket/list racket/match)

(provide pair-list-primitives pair-list-arities pair-list-arity-checks pair-list-alias
         unary-list*-repro multi-list*-repro known-improper-tail-repro unknown-tail-repro
         dotted-cdr-repro dotted-rest-repro pair-list-cases module-pair-list-cases)

(define pair-list-arities
  `((cons . 2) (list . ,(arity-at-least 0)) (list* . ,(arity-at-least 1))
    (car . 1) (cdr . 1) (caar . 1) (cdar . 1) (cadr . 1) (caddr . 1)
    (cddr . 1) (cadddr . 1) (cdddr . 1) (list-ref . 2) (list-tail . 2)))

(define pair-list-primitives (map car pair-list-arities))

(define pair-list-arity-checks
  (for/list ([entry (in-list pair-list-arities)])
    (define arity (cdr entry))
    (for/list ([n '(0 1 2 3 6)])
      (if (arity-at-least? arity) (>= n (arity-at-least-value arity)) (= n arity)))))

;; pair-list-alias : symbol? -> symbol?
;;   Name a real renamed import in the module fixtures.
(define (pair-list-alias name)
  (string->symbol (format "renamed-~a" name)))

(define unary-list*-repro '(lambda (x) (pair? (list* x))))
(define multi-list*-repro '(lambda (x y) (pair? (list* x y))))
(define known-improper-tail-repro '(lambda (x) (list? (cons x 7))))
(define unknown-tail-repro '(lambda (x tail) (list? (cons x tail))))
(define dotted-cdr-repro '(lambda (x) (cdr (cons x 7))))
(define dotted-rest-repro '(lambda (x) (rest (cons x 7))))

(define examples
  '((cons (5 7) (5 . 7))
    (list (5 7) (5 7))
    (list* (5 7) (5 . 7))
    (car ('(4 . 7)) 4)
    (cdr ('(4 . 7)) 7)
    (caar ('((4 . 7) . 9)) 4)
    (cdar ('((4 . 7) . 9)) 7)
    (cadr ('(1 2 . 3)) 2)
    (caddr ('(1 2 3 . 4)) 3)
    (cddr ('(1 2 . 3)) 3)
    (cadddr ('(1 2 3 4 . 5)) 4)
    (cdddr ('(1 2 3 . 4)) 4)
    (list-ref ('(1 2 3) 2) 3)
    (list-tail ('(1 2 . 3) 2) 3)))

;; pair-list-call-case : list? boolean? -> list?
;;   Exercise single-result forwarding from a direct or renamed core call.
(define (pair-list-call-case example renamed?)
  (match-define (list name inputs value) example)
  (define operator (if renamed? (pair-list-alias name) name))
  (define args (take '(a b) (length inputs)))
  (list (string->symbol (format "pair-list-~a~a" name (if renamed? "-renamed" "")))
        `(runtime-apply (lambda ,args (let ([x (,operator ,@args)]) x)) (list ,@inputs))
        `(returned ,value)))

(define pair-list-cases
  (append
   (for/list ([example (in-list examples)]) (pair-list-call-case example #f))
   `((pair-list-unary-list*-repro (runtime-apply ,unary-list*-repro (list 7)) (returned #f))
     (pair-list-multi-list*-repro (runtime-apply ,multi-list*-repro (list 1 7)) (returned #t))
     (pair-list-improper-tail-repro (runtime-apply ,known-improper-tail-repro (list 1)) (returned #f))
     (pair-list-unknown-tail-repro
      (list (runtime-apply ,unknown-tail-repro (list 1 '(2)))
            (runtime-apply ,unknown-tail-repro (list 1 7))) (returned (#t #f)))
     (pair-list-dotted-cdr-repro (runtime-apply ,dotted-cdr-repro (list 1)) (returned 7))
     (pair-list-dotted-rest-repro (runtime-apply ,dotted-rest-repro (list 1)) contract))
   '((pair-list-cons-predicates
      (runtime-apply (lambda (x)
                       (list (pair? (cons x '())) (null? (cons x 7))
                             (empty? (cons x '())) (list? (cons x '())))) (list 1))
      (returned (#t #f #f #t)))
     (pair-list-list-predicates
      (runtime-apply (lambda (x)
                       (list (pair? (list)) (pair? (list x))
                             (null? (list)) (null? (list x))
                             (empty? (list)) (empty? (list x))
                             (list? (list)) (list? (list x)))) (list 1))
      (returned (#f #t #t #f #t #f #t #t)))
     (pair-list-list*-predicates
      (runtime-apply (lambda (x)
                       (list (pair? (list* x 7)) (null? (list* x 7))
                             (empty? (list* x '())) (list? (list* x 7))
                             (list? (list* x '())))) (list 1))
      (returned (#t #f #f #f #t)))
     (pair-list-nested-tail-predicates
      (runtime-apply (lambda (x tail)
                       (list (list? (cons x (list* x (list tail))))
                             (list? (list* x (cons tail 7)))
                             (list? (cons x (list* tail))))) (list 1 2))
      (returned (#t #f #f)))
     (pair-list-first-class-rest-conventions
      (list (runtime-apply list '()) (runtime-apply list '(1 2 3 4 5 6))
            (runtime-apply list* '(7)) (runtime-apply list* '(1 2 3 4 5 6)))
      (returned (() (1 2 3 4 5 6) 7 (1 2 3 4 5 . 6))))
     (pair-list-list*-zero-arguments (runtime-apply list* '()) arity)
     (pair-list-cons-short-arity (runtime-apply cons '(1)) arity)
     (pair-list-car-wide-arity (runtime-apply car '((1) (2))) arity)
     (pair-list-dotted-index (list-ref (cons 1 7) 1) contract)
     (pair-list-out-of-range (list-tail (list 1) 2) contract)
     (pair-list-empty-caar (caar (list)) contract)
     (pair-list-operand-effects
      (let ([events '()])
        (define (mark tag value) (set! events (cons tag events)) value)
        (define answer (pair? (list* (mark 'first 1) (mark 'second 7))))
        (list answer (reverse events))) (returned (#t (first second))))
     (pair-list-operand-count-errors
      (let ([events '()])
        (define (mark tag value) (set! events (cons tag events)) value)
        (define zero
          (observe-single-result
            (lambda () (null? (cons (begin (mark 'zero 1) (values)) (mark 'skipped 7))))))
        (define many
          (observe-single-result
            (lambda () (list? (list (mark 'first 1) (begin (mark 'many 2) (values 2 3)))))))
        (list zero many (reverse events))) (returned (arity arity (zero first many))))
     (pair-list-tail-identity
      (let ([tail (list 7)])
        (define dotted (list* 1 tail))
        (list (eq? tail (list-tail dotted 1)) (eq? tail (list* tail))))
      (returned (#t #t)))
     (pair-list-shadowed-constructor
      (let ([cons (lambda (a d) 'foreign)]) (pair? (cons 1 2))) (returned #f))
     (pair-list-shadowed-predicate
      (let ([pair? (lambda (x) 'foreign)]) (pair? (cons 1 2))) (returned foreign)))))

(define module-pair-list-cases
  (append
   (for/list ([example (in-list examples)]) (pair-list-call-case example #t))
   '((pair-list-renamed-predicate-and-constructor
      (runtime-apply (lambda (x) (renamed-pair? (renamed-list* x 7))) '(1)) (returned #t))
     (pair-list-provider-rest-dotted (provider-rest (renamed-cons 1 7)) contract)
     (pair-list-foreign-constructor (pair? (pair-list-provider:cons 1 7)) (returned #f))
     (pair-list-foreign-predicate (pair-list-provider:pair? (cons 1 7)) (returned foreign)))))
