#lang racket/base

(require racket/list racket/match)

(provide (struct-out constructor-example) constructor-examples constructor-call-alias
         constructor-single-result-cases module-constructor-single-result-cases)

(struct constructor-example (name arity observe calls) #:transparent)

;; The shapes, operands and expected results are independent of compiler metadata.
(define variadic (arity-at-least 0))
(define string-contents '(lambda (s) (map char->integer (string->list s))))
(define constructor-examples
  (list (constructor-example 'box-immutable 1 'unbox '(((17) 17)))
        (constructor-example 'vector variadic 'vector->list '((() ()) ((7) (7)) ((1 2 3 4 5 6) (1 2 3 4 5 6))))
        (constructor-example 'vector-immutable variadic 'vector->list '((() ()) ((7) (7)) ((1 2 3 4 5 6) (1 2 3 4 5 6))))
        (constructor-example 'vector->immutable-vector 1 'vector->list '((((vector 7 8)) (7 8))))
        (constructor-example 'string variadic string-contents '((() ()) ((#\λ) (955)) ((#\a #\b #\c #\d #\e #\f) (97 98 99 100 101 102))))
        (constructor-example 'make-string '(1 2) string-contents '(((2) (0 0)) ((2 #\λ) (955 955))))
        (constructor-example 'string-copy 1 string-contents '((("ab") (97 98))))
        (constructor-example 'string->immutable-string 1 string-contents '((((string #\λ)) (955))))
        (constructor-example 'string-append-immutable variadic string-contents '((() ()) (("ab") (97 98)) (("a" "b" "" "c" "d" "e") (97 98 99 100 101))))
        (constructor-example 'symbol->immutable-string 1 string-contents '((((quote λ)) (955))))
        (constructor-example 'keyword->immutable-string 1 string-contents '((((quote #:κ)) (954))))
        (constructor-example 'bytes variadic 'bytes->list '((() ()) ((255) (255)) ((0 1 2 3 4 255) (0 1 2 3 4 255))))
        (constructor-example 'make-bytes '(1 2) 'bytes->list '(((2) (0 0)) ((2 255) (255 255))))
        (constructor-example 'bytes->immutable-bytes 1 'bytes->list '((((bytes 0 255)) (0 255))))))

;; constructor-call-alias : symbol? -> symbol?
;;   Name the core rename already supplied by the module validation fixture.
(define (constructor-call-alias name)
  (case name
    [(box-immutable) 'renamed-box-immutable]
    [(vector) 'renamed-vector]
    [else (string->symbol (format "batch:~a" name))]))

;; observe-call : symbol? datum? list? -> datum?
;;   Observe the result of a trivial let without an adjacent constructor-accessor fold.
(define (observe-call name observe args)
  `(runtime-apply ,observe (list (let ([result (,name ,@args)]) result))))

;; operand-count-failure : symbol? list? list? -> datum?
;;   Detect removal of the single-value check or evaluation past a failing operand.
(define (operand-count-failure name args results)
  (define later-args
    (for/list ([arg (in-list (cdr args))])
      `(begin (set! events (cons 'later events)) ,arg)))
  `(let ([events '()])
     (define (run produce)
       (let ([result (,name (begin (set! events (cons 'first events)) (produce)) ,@later-args)])
         result))
     (define outcome
       (observe-single-result
        (lambda ()
          (runtime-apply run (list (lambda () (values ,@results))))
          (set! events (cons 'after events)))))
     (list outcome (reverse events))))

(define constructor-single-result-cases
  (append
   (append-map
    (lambda (example)
      (match-define (constructor-example name _ observe calls) example)
      (define args (car (last calls)))
      (append
       (for/list ([row (in-list calls)])
         (match-define (list operands expected) row)
         (list (string->symbol (format "~a/trivial-let-~a" name (length operands)))
               (observe-call name observe operands) `(returned ,expected)))
       (list (list (string->symbol (format "~a/operand-zero" name))
                   (operand-count-failure name args '()) '(returned (arity (first))))
             (list (string->symbol (format "~a/operand-many" name))
                   (operand-count-failure name args '(1 2)) '(returned (arity (first)))))))
    constructor-examples)
   '((make-string/unused-bad-fill (let ([unused (make-string 0 #f)]) 'after) contract)
     (make-bytes/unused-bad-fill (let ([unused (make-bytes 0 256)]) 'after) contract)
     (string-copy/shadow-zero
      (let ([string-copy (lambda (x) (values))]) (let ([r (string-copy "a")]) r)) arity)
     (make-string/shadow-many
      (let ([make-string (lambda (n) (values n n))]) (let ([r (make-string 1)]) r)) arity))))

(define module-constructor-single-result-cases
  (append
   (for/list ([example (in-list constructor-examples)])
     (match-define (constructor-example name _ observe calls) example)
     (match-define (list args expected) (last calls))
     (list (string->symbol (format "~a/renamed-trivial-let" name))
           (observe-call (constructor-call-alias name) observe args) `(returned ,expected)))
   '((make-string/foreign-two-results
      (let ([result (foreign:make-string 1 #\a)]) result) arity))))
