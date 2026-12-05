#lang racket/base

(require racket/list racket/match
         "unary-predicate-cases.rkt"
         (only-in "primitive-repeatability-cases.rkt" unary-repeatability-names))

(provide new-repeatable-predicates unary-boolean-comparison
         unary-comparison-cases module-unary-comparison-cases)

(define new-repeatable-predicates
  (remove* unary-repeatability-names unary-predicate-names))

;; unary-boolean-comparison : symbol? datum? -> datum?
;;   Build the repeated call whose comparison needs both proofs.
(define (unary-boolean-comparison predicate input)
  (define call `(,predicate ,input))
  `(boolean=? ,call ,call))

(define unary-comparison-cases
  (append
   (append-map
    (lambda (example)
      (match-define (list name yes no) example)
      (list
       (list (string->symbol (format "compare-~a-results" name))
             `(runtime-apply
               (lambda (x y)
                 (list ,(unary-boolean-comparison name 'x)
                       ,(unary-boolean-comparison name 'y)
                       (boolean=? (,name x) (,name y))))
               (list ,yes ,no))
             '(returned (#t #t #f)))
       (list (string->symbol (format "compare-~a-effects" name))
             `(let ([calls 0])
                 (define (produce)
                   (set! calls (add1 calls))
                   (if (= calls 1) ,yes ,no))
                 (define result
                   (runtime-apply (lambda (produce) ,(unary-boolean-comparison name '(produce)))
                                  (list produce)))
                 (list result calls))
             '(returned (#f 2)))))
    unary-predicate-examples)
   '((compare-pair-operand-zero (boolean=? (pair? (values)) (pair? (values))) arity)
     (compare-pair-operand-many (boolean=? (pair? (values 1 2)) (pair? (values 1 2))) arity)
     (compare-pair-arity
      (runtime-apply boolean=? (list (pair? #f) (pair? #f) (pair? #f))) arity)
     (compare-pair-self-read (letrec ([x (boolean=? (pair? x) (pair? x))]) x) contract)
     (compare-pair-forward-read
      (letrec ([x (boolean=? (pair? later) (pair? later))] [later #f]) x) contract)
     (compare-pair-mutated-operand
      (let ([cell (box (cons 1 2))])
        (boolean=? (pair? (begin0 (unbox cell) (set-box! cell '())))
                   (pair? (begin0 (unbox cell) (set-box! cell '()))))) (returned #f))
     (compare-pair-error-order
      (let ([events '()])
        (define result
          (observe-single-result
           (lambda ()
             (boolean=? (pair? (begin (set! events (cons 'left events)) (car #f)))
                        (pair? (begin (set! events (cons 'right events)) #f))))))
        (list result (reverse events))) (returned (contract (left))))
     (compare-pair-shadowed-type
      (let ([calls 0])
        (define (pair? x) (set! calls (add1 calls)) 'foreign)
        (define result (observe-single-result (lambda () (boolean=? (pair? #f) (pair? #f)))))
        (list result calls)) (returned (contract 2)))
     (compare-pair-shadowed-count
      (let ([calls 0])
        (define (pair? x) (set! calls (add1 calls)) (values x x))
        (define result (observe-single-result (lambda () (boolean=? (pair? #f) (pair? #f)))))
        (list result calls)) (returned (arity 1))))))

(define module-unary-comparison-cases
  (append
   (for/list ([example (in-list unary-predicate-examples)])
     (define name (car example))
     (define alias (unary-predicate-alias name))
     (list (string->symbol (format "compare-~a-renamed" name))
           `(runtime-apply (lambda (x) ,(unary-boolean-comparison alias 'x)) (list ,(cadr example)))
           '(returned #t)))
   '((compare-pair-re-export
      (runtime-apply (lambda (x) (boolean=? (unary-provider:core-pair? x) (unary-provider:core-pair? x)))
                     (list (cons 1 2))) (returned #t))
     (compare-pair-foreign
      (let ([before unary-provider:calls])
        (define result
          (observe-single-result
           (lambda () (boolean=? (unary-provider:pair? #f) (unary-provider:pair? #f)))))
        (list result (- unary-provider:calls before))) (returned (arity 1))))))
