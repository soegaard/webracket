#lang racket/base

(require racket/list "unary-predicate-cases.rkt")

(provide repeatability-cases module-repeatability-cases
         unary-repeatability-names unary-repeat-comparison
         unary-repeatability-cases module-unary-repeatability-cases)

(define unary-repeatability-names '(boolean? char? string? symbol?))

;; unary-repeat-comparison : symbol? datum? -> datum?
;;   Exercise predicate repeatability inside the existing typed comparison rule.
(define (unary-repeat-comparison predicate input)
  (define operand `(if (,predicate ,input) #\a #\b))
  `(char=? ,operand ,operand))

(define unary-repeatability-cases
  (append
   (append-map
    (lambda (name)
      (define positive (cadr (assq name unary-predicate-examples)))
      (list
       (list (string->symbol (format "repeat-~a-core" name))
             `(runtime-apply (lambda (x) ,(unary-repeat-comparison name 'x)) (list ,positive))
             '(returned #t))
       (list (string->symbol (format "repeat-~a-effects" name))
             `(let ([calls 0])
                 (define (produce)
                   (set! calls (add1 calls))
                   (if (= calls 1) ,positive 7))
                 (define result ,(unary-repeat-comparison name '(produce)))
                 (list result calls))
             '(returned (#f 2)))))
    unary-repeatability-names)
   '((repeat-boolean-shadow
      (let ([calls 0])
        (define (boolean? x) (set! calls (add1 calls)) (= calls 1))
        (define result (char=? (if (boolean? #f) #\a #\b) (if (boolean? #f) #\a #\b)))
        (list result calls)) (returned (#f 2)))
     (repeat-symbol-operand-zero
      (char=? (if (symbol? (values)) #\a #\b) (if (symbol? (values)) #\a #\b)) arity)
     (repeat-char-operand-many
      (char=? (if (char? (values #\a #\b)) #\a #\b) (if (char? (values #\a #\b)) #\a #\b)) arity)
     (repeat-string-initialization
      (letrec ([x (char=? (if (string? x) #\a #\b) (if (string? x) #\a #\b))]) x) contract))))

(define module-unary-repeatability-cases
  (append
   (for/list ([name (in-list unary-repeatability-names)])
     (define positive (cadr (assq name unary-predicate-examples)))
     (list (string->symbol (format "repeat-~a-renamed" name))
           `(runtime-apply (lambda (x) ,(unary-repeat-comparison (unary-predicate-alias name) 'x)) (list ,positive))
           '(returned #t)))
   '((repeat-boolean-foreign
      (let ([before repeat-provider:boolean-calls])
        (define result
          (char=? (if (repeat-provider:boolean? #f) #\a #\b) (if (repeat-provider:boolean? #f) #\a #\b)))
        (list result (- repeat-provider:boolean-calls before))) (returned (#f 2))))))

;; Each row supplies a label, expression and independent expected outcome.
;; The containing suite provides observe-single-result and runtime-apply.
(define repeatability-cases
  '((repeat-not-false
     (runtime-apply (lambda (x) (boolean=? (not x) (not x))) (list #f)) (returned #t))
    (repeat-not-truthy
     (runtime-apply (lambda (x) (boolean=? (not x) (not x))) (list 'truthy)) (returned #t))
    (repeat-not-three
     (runtime-apply boolean=? (list (not #f) (not #f) (not #f))) arity)
    (repeat-not-nested
     (runtime-apply (lambda (x) (boolean=? (not (not x)) (not (not x)))) (list #f)) (returned #t))
    (repeat-not-compound
     (runtime-apply (lambda (x) (boolean=? (if x (not x) #f) (if x (not x) #f))) (list #f)) (returned #t))
    (repeat-not-binding
     (runtime-apply (lambda (x) (boolean=? (let ([y x]) (not x)) (let ([y x]) (not x)))) (list #f)) (returned #t))
    (repeat-not-mutation
     (let ([calls 0])
       (define result (boolean=? (not (begin (set! calls (add1 calls)) (= calls 1)))
                                 (not (begin (set! calls (add1 calls)) (= calls 1)))))
       (list result calls)) (returned (#f 2)))
    (repeat-not-begin0-mutation
     (let ([x #f] [calls 0])
       (define result (boolean=? (not (begin0 x (set! x #t) (set! calls (add1 calls))))
                                 (not (begin0 x (set! x #t) (set! calls (add1 calls))))))
       (list result calls)) (returned (#f 2)))
    (repeat-not-vector
     (let ([v (vector #f)])
       (define result (boolean=? (not (vector-ref v 0))
                                 (not (begin (vector-set! v 0 #t) (vector-ref v 0)))))
       (list result (vector-ref v 0))) (returned (#f #t)))
    (repeat-not-box
     (let ([b (box #f)])
       (define result (boolean=? (not (unbox b)) (not (begin (set-box! b #t) (unbox b)))))
       (list result (unbox b))) (returned (#f #t)))
    (repeat-not-callback
     (let ([calls 0])
       (define (produce) (set! calls (add1 calls)) (= calls 1))
       (define result (runtime-apply (lambda (produce) (boolean=? (not (produce)) (not (produce)))) (list produce)))
       (list result calls)) (returned (#f 2)))
    (repeat-not-output
     (let ([port (open-output-string)])
       (define result
         (parameterize ([current-output-port port])
           (boolean=? (not (begin (display "a") #f)) (not (begin (display "a") #f)))))
       (list result (map char->integer (string->list (get-output-string port))))) (returned (#t (97 97))))
    (repeat-not-zero (boolean=? (not (values)) (not (values))) arity)
    (repeat-not-many (boolean=? (not (values 1 2)) (not (values 1 2))) arity)
    (repeat-not-zero-call (runtime-apply not '()) arity)
    (repeat-not-many-call (runtime-apply not '(#f #t)) arity)
    (repeat-not-contract (boolean=? (not (car #f)) (not (car #f))) contract)
    (repeat-not-error-order
     (let ([events '()])
       (define result
         (observe-single-result
          (lambda ()
            (boolean=? (not (begin (set! events (cons 'left events)) (car #f)))
                       (not (begin (set! events (cons 'right events)) #f))))))
       (list result (reverse events))) (returned (contract (left))))
    (repeat-not-zero-callback
     (let ([calls 0])
       (define (produce) (set! calls (add1 calls)) (values))
       (define result
         (observe-single-result
          (lambda () (runtime-apply (lambda (produce) (boolean=? (not (produce)) (not (produce)))) (list produce)))))
       (list result calls)) (returned (arity 1)))
    (repeat-not-many-callback
     (let ([calls 0])
       (define (produce) (set! calls (add1 calls)) (values #f #t))
       (define result
         (observe-single-result
          (lambda () (runtime-apply (lambda (produce) (boolean=? (not (produce)) (not (produce)))) (list produce)))))
       (list result calls)) (returned (arity 1)))
    (repeat-not-shadow
     (let ([calls 0])
       (define (not x) (set! calls (add1 calls)) (= calls 1))
       (define result (boolean=? (not #f) (not #f)))
       (list result calls)) (returned (#f 2)))
    (repeat-not-shadow-truthy
     (let ([calls 0])
       (define (not x) (set! calls (add1 calls)) 'truthy)
       (define result (observe-single-result (lambda () (boolean=? (not #f) (not #f)))))
       (list result calls)) (returned (contract 2)))
    (repeat-not-shadow-many
     (let ([calls 0])
       (define (not x) (set! calls (add1 calls)) (values #f #t))
       (define result (observe-single-result (lambda () (boolean=? (not #f) (not #f)))))
       (list result calls)) (returned (arity 1)))
    (repeat-not-self-read (letrec ([x (boolean=? (not x) (not x))]) x) contract)
    (repeat-not-forward-read (letrec ([x (boolean=? (not later) (not later))] [later #f]) x) contract)
    (repeat-not-conditional-self
     (letrec ([x (boolean=? (if #t (not x) #f) (if #t (not x) #f))]) x) contract)
    (repeat-not-distinct-bindings
     (let ([left #f] [right #t]) (boolean=? (not left) (not right))) (returned #f))
    (repeat-not-fresh-operands (boolean=? (not (box #f)) (not (box #f))) (returned #t))
    (repeat-control-fixnum
     (runtime-apply (lambda (x) (boolean=? (fixnum? x) (fixnum? x))) (list #f)) (returned #t))
    (repeat-control-char
     (runtime-apply (lambda (x) (char=? (char-upcase x) (char-upcase x))) (list #\a)) (returned #t))
    (repeat-control-string
     (runtime-apply (lambda (x) (string=? (string-copy x) (string-copy x))) (list "a")) (returned #t))
    (repeat-control-symbol
     (runtime-apply (lambda (x) (symbol=? (string->symbol x) (string->symbol x))) (list "a")) (returned #t))))

(define module-repeatability-cases
  '((repeat-not-renamed
     (runtime-apply (lambda (x) (boolean=? (renamed-not x) (renamed-not x))) (list #f)) (returned #t))
    (repeat-not-renamed-effects
     (let ([calls 0])
       (define result (boolean=? (renamed-not (begin (set! calls (add1 calls)) (= calls 1)))
                                 (renamed-not (begin (set! calls (add1 calls)) (= calls 1)))))
       (list result calls)) (returned (#f 2)))
    (repeat-not-renamed-zero (boolean=? (renamed-not (values)) (renamed-not (values))) arity)
    (repeat-not-renamed-many (boolean=? (renamed-not (values #f #t)) (renamed-not (values #f #t))) arity)
    (repeat-not-provider
     (let ([before repeat-provider:calls])
       (define result (boolean=? (repeat-provider:not #f) (repeat-provider:not #f)))
       (list result (- repeat-provider:calls before))) (returned (#f 2)))
    (repeat-not-provider-three
     (let ([before repeat-provider:calls])
       (define result
         (observe-single-result
          (lambda () (runtime-apply boolean=? (list (repeat-provider:not #f) (repeat-provider:not #f)
                                                   (repeat-provider:not #f))))))
       (list result (- repeat-provider:calls before))) (returned (arity 3)))))
