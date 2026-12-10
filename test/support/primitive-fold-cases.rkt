#lang racket/base

(require racket/flonum racket/list "unary-predicate-cases.rkt")

(provide make-fold-cases syntax-quote-fold-cases
         unary-fold-names unary-fold-inputs unary-fold-evaluator-name unary-fold-evaluators
         unary-fold-cases module-unary-fold-cases
         numeric-fold-names numeric-fold-inputs numeric-fold-observation numeric-fold-cases
         literal-type-fold-names literal-type-fold-inputs literal-type-fold-evaluators)

(define syntax-quote-fold-cases
  '((fold-boolean-syntax-quote (boolean? (quote-syntax marker)) (returned #f))
    (fold-not-syntax-quote (not (quote-syntax marker)) (returned #f))))

;; Host reference procedures are independent of compiler evaluator registration.
(define unary-fold-oracles
  (hasheq 'boolean? boolean? 'char? char? 'null? null? 'pair? pair? 'string? string?
          'bytes? bytes? 'symbol? symbol? 'vector? vector? 'box? box?
          'number? number? 'real? real? 'rational? rational? 'integer? integer?))
(define unary-fold-names (sort (hash-keys unary-fold-oracles) symbol<?))

;; unary-fold-evaluator-name : symbol? -> symbol?
;;   Name the registered portable evaluator expected by the tests.
(define (unary-fold-evaluator-name name)
  (string->symbol (format "host-~a" name)))

(define unary-fold-evaluators
  (for/hasheq ([(name predicate) (in-hash unary-fold-oracles)])
    (values (unary-fold-evaluator-name name) predicate)))

(define numeric-fold-oracles
  (hasheq 'complex? complex? 'flonum? flonum?
          'exact? exact? 'inexact? inexact?
          'positive? positive? 'negative? negative?))

(define numeric-fold-names (sort (hash-keys numeric-fold-oracles) symbol<?))

(define numeric-fold-inputs
  '(#f 0 -536870913 536870912 -1/2 1/2 0.0 -0.0 +nan.0 +inf.0 -inf.0
    1+2i 1/2+1/3i 1.0+2.0i 1.0+0.0i))

;; numeric-fold-observation : symbol? list? -> (or/c list? symbol?)
;;   Check the call with native Racket, including its type and arity errors.
(define (numeric-fold-observation name args)
  (with-handlers ([exn:fail:contract:arity? (lambda (_) 'arity)]
                  [exn:fail:contract? (lambda (_) 'contract)])
    (list 'returned (apply (hash-ref numeric-fold-oracles name) args))))

(define numeric-fold-cases
  (for/list ([name (in-list numeric-fold-names)])
    (list (string->symbol (format "fold-numeric-~a" name))
          `(list ,@(for/list ([input (in-list numeric-fold-inputs)])
                     `(observe-single-result (lambda () (,name ',input)))))
          `(returned ,(for/list ([input (in-list numeric-fold-inputs)])
                        (numeric-fold-observation name (list input)))))))

(define literal-type-fold-names '(regexp? pregexp? byte-regexp? byte-pregexp? flvector?))
(define literal-type-fold-inputs
  (list #rx"x" #px"x+" #rx#"x" #px#"x+" (flvector 1.0 -0.0) #f "x" #"x"))
(define literal-type-fold-evaluators
  (hasheq 'host-regexp? regexp? 'host-pregexp? pregexp?
          'host-byte-regexp? byte-regexp? 'host-byte-pregexp? byte-pregexp? 'host-flvector? flvector?))

;; unary-fold-inputs : symbol? -> list?
;;   Cover both answers, literal representations and numeric boundaries.
(define (unary-fold-inputs name)
  (define literals '(#f #t 0 #\λ "text" #"bytes" () (1 . 2) token #:token #(1 2) #&7))
  (if (memq name '(number? real? rational? integer?))
      (append literals
              '(-536870913 -536870912 536870911 536870912 1208925819614629174706176
                0.0 -0.0 +nan.0 +inf.0 -inf.0 1.0 1.5 1/2 1+2i 2.0+0.0i 1/2+1/3i))
      literals))

;; direct-fold-row : symbol? symbol? symbol? list? -> list?
;;   Exercise literal folding and check the resulting booleans against Racket.
(define (direct-fold-row name reference label inputs)
  (list (string->symbol (format "fold-~a-~a" name label))
        `(list ,@(for/list ([input (in-list inputs)]) `(,reference (quote ,input))))
        `(returned ,(map (hash-ref unary-fold-oracles name) inputs))))

(define unary-fold-cases
  (append
   (append-map
    (lambda (name)
      (define inputs (unary-fold-inputs name))
      (list (direct-fold-row name name 'direct inputs)
            (list (string->symbol (format "fold-~a-first-class" name))
                  `(runtime-apply map (list ,name (quote ,inputs)))
                  `(returned ,(map (hash-ref unary-fold-oracles name) inputs)))))
    unary-fold-names)
   '((fold-boolean-shadowed (let ([boolean? (lambda (x) 'foreign)]) (boolean? #f)) (returned foreign))
     (fold-number-effects
      (let ([calls 0])
        (define result (number? (begin (set! calls (add1 calls)) 17)))
        (list result calls)) (returned (#t 1)))
     (fold-number-operand-many (number? (values 1 2)) arity)
     (fold-char-operand-zero (char? (values)) arity)
     (fold-symbol-operand-error (symbol? (car #f)) contract)
     (fold-number-call-zero (runtime-apply number? (list)) arity)
     (fold-boolean-call-many (runtime-apply boolean? (list #f #t)) arity))
   numeric-fold-cases))

(define module-unary-fold-cases
  (append
   (for/list ([name (in-list unary-fold-names)])
     (define inputs (unary-fold-inputs name))
     (define predicate (hash-ref unary-fold-oracles name))
     (direct-fold-row name (unary-predicate-alias name) 'renamed
                      (list (for/first ([input (in-list inputs)] #:when (predicate input)) input)
                            (for/first ([input (in-list inputs)] #:unless (predicate input)) input))))
   '((fold-pair-foreign
      (let ([before unary-provider:calls])
        (define results (call-with-values (lambda () (unary-provider:pair? #f)) list))
        (list results (- unary-provider:calls before))) (returned ((#f #f) 1))))))

;; make-fold-cases : boolean? -> list?
;;   Build direct constant calls; native Racket uses the independent target oracle.
(define (make-fold-cases native?)
  (define predicate (if native? 'target-fixnum-under-test 'fixnum?))
  (append
   `((fold-not-constants (list (not #f) (not #t) (not 0) (not '()) (not "") (not '#(1)))
                         (returned (#t #f #f #f #f #f)))
     (fold-fixnum-boundaries
      (list (,predicate -536870913) (,predicate -536870912) (,predicate 536870911) (,predicate 536870912))
      (returned (#f #t #t #f)))
     (fold-fixnum-other-values
      (list (,predicate 1208925819614629174706176) (,predicate -1208925819614629174706176)
            (,predicate 0.0) (,predicate -0.0) (,predicate +nan.0) (,predicate +inf.0)
            (,predicate 1/2) (,predicate 1+2i) (,predicate #f) (,predicate 'x))
      (returned (#f #f #f #f #f #f #f #f #f #f))))
   unary-fold-cases
   '((fold-false-branch (if (not 0) 'bad 'ok) (returned ok))
     (fold-false-value (let ([x (not #t)]) (list x (not #f))) (returned (#f #t)))
     (fold-nested (not (not #t)) (returned #t))
     (fold-shadow-not (let ([not (lambda (x) 'local)]) (not #f)) (returned local))
     (fold-shadow-fixnum (let ([fixnum? (lambda (x) 'local)]) (fixnum? 7)) (returned local))
     (fold-shadow-many (let ([not (lambda (x) (values #t #f))]) (not #f)) (returned #t #f))
     (fold-effects
      (let ([events '()])
        (define result (list (not (begin (set! events (cons 'left events)) #f))
                             (fixnum? (begin (set! events (cons 'right events)) 7))))
        (list result (reverse events))) (returned ((#t #t) (left right))))
     (fold-exception (not (car '())) contract)
     (fold-before-initialization (letrec ([x (not x)]) x) contract))
   (for*/list ([name '(not fixnum?)] [arguments '(() (#f #t))])
     (list (string->symbol (format "fold-~a-operand-values-~a" name (length arguments)))
           `(,name (values ,@arguments)) 'arity))
   (for*/list ([name '(not fixnum?)] [arguments '(() (#f #t))])
     (list (string->symbol (format "fold-~a-call-arity-~a" name (length arguments)))
           `(runtime-apply ,name (list ,@arguments)) 'arity))))
