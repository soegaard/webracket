#lang racket/base

(provide procedure-repros procedure-cases-for procedure-imports native-procedure-imports
         procedure-arities procedure-arity-checks procedure-primitives procedure-boolean-primitives
         procedure-single-primitives procedure-single-refinements procedure-arguments
         procedure-library-definition procedure-consumer-check procedure-consumer-expected)

(define procedure-arities
  `((arity-at-least . 1) (make-arity-at-least . 1)
    (arity-at-least? . 1) (arity-at-least-value . 1)
    (procedure? . 1) (procedure-arity? . 1) (primitive? . 1) (primitive-closure? . 1)
    (procedure-arity . 1) (procedure-arity-mask . 1) (procedure-arity-includes? . (2 3))
    (procedure-reduce-arity . (2 3 4)) (procedure-reduce-arity-mask . (2 3 4))
    (apply . ,(arity-at-least 2)) (compose . ,(arity-at-least 0)) (compose1 . ,(arity-at-least 0))
    (procedure-rename . (2 3)) (procedure-realm . 1) (procedure-specialize . 1) (identity . 1)))

(define procedure-primitives (map car procedure-arities))
(define procedure-single-primitives (remq 'apply procedure-primitives))
(define procedure-single-refinements
  '(arity-at-least-value procedure-arity procedure-arity-mask procedure-reduce-arity procedure-reduce-arity-mask
    compose compose1 procedure-rename procedure-realm identity))
(define procedure-boolean-primitives
  '(arity-at-least? procedure? procedure-arity? primitive? primitive-closure? procedure-arity-includes?))

(define procedure-arity-checks
  (for/list ([spec (in-list procedure-arities)])
    (define arity (cdr spec))
    (for/list ([count '(0 1 2 3 6)])
      (cond [(arity-at-least? arity) (<= (arity-at-least-value arity) count)]
            [(list? arity) (and (memv count arity) #t)]
            [else (= count arity)]))))

;; procedure-arguments : symbol? -> (listof list?)
;;   Exercise positional widths, valid results, and rejected input types.
(define (procedure-arguments name)
  (case name
    [(arity-at-least make-arity-at-least) '((0) (536870912) (-1) (#f))]
    [(arity-at-least? arity-at-least-value) '(((arity-at-least 3)) ((arity-at-least 536870912)) (17) (#f))]
    [(procedure? primitive? primitive-closure?)
     '((add1) (values) ((lambda (x) x)) ((case-lambda [() 0] [(x) x])) (#f))]
    [(procedure-arity?) '((0) (-1) ((arity-at-least 1)) ((list 1 (arity-at-least 3))) ('(0 -2)) ('(1 . 2)))]
    [(procedure-arity procedure-arity-mask) '((add1) (values) ((case-lambda [() 0] [(a b) b])) (42))]
    [(procedure-arity-includes?)
     '((add1) (add1 1) (add1 0 #f) (add1 1 'allow) (add1 0 #f #f) (add1 #f) (values 536870912) (42 0))]
    [(procedure-reduce-arity)
     '((add1) (add1 1) (add1 1 'renamed) (add1 1 'renamed 'sample) (add1 1 #f 'sample #f)
       (add1 '(0 1)) (add1 1 #f 17) (add1 -1) (values (list 2 (arity-at-least 32))))]
    [(procedure-reduce-arity-mask)
     '((add1) (add1 2) (add1 2 'renamed) (add1 2 'renamed 'sample) (add1 2 #f 'sample #f)
       (add1 1) (add1 2 #f 17) (values 4294967300) (values -4294967296) (values #f))]
    [(apply) '(() (values) (values '()) (values '(1)) (values 1 2 '(3)) (add1 '(2)) (list 7 '(8 9))
                 (values '(1 . 2)) (42 '()))]
    [(compose compose1) '(() (values) (add1 values) (add1 add1 add1) (#f) (add1 17))]
    [(procedure-rename) '((add1) (add1 'named) (add1 'named 'sample) (add1 'named 'sample #f)
                          (add1 #f) (add1 'named #f) (42 'named))]
    [(procedure-realm procedure-specialize) '((add1) ((lambda (x) x)) (#f))]
    [(identity) '((#f) ('name) ((box 1)) (values))]))

(define procedure-repros
  '((apply-public-arity
     (let ([arity (procedure-arity core-apply)])
       (list (arity-at-least-value arity)
             (procedure-arity-includes? core-apply 1)
             (procedure-arity-includes? core-apply 2)))
     (returned (2 #f #t)))
    (apply-missing-final-list
     (runtime-apply core-apply (list values))
     arity)
    (fixed-arity-mask-near-fixnum-boundary
     (list (procedure-arity-mask (procedure-reduce-arity values 29))
           (procedure-arity-mask (procedure-reduce-arity values 30))
           (procedure-arity-mask (procedure-reduce-arity values 31))
           (procedure-arity-mask (procedure-reduce-arity values 32)))
     (returned (536870912 1073741824 2147483648 4294967296)))
    (reduce-arity-does-not-wrap
     (begin (procedure-reduce-arity (procedure-reduce-arity values 0) 32) 'accepted)
     contract)
    (reduce-arity-sparse-mask
     (procedure-arity (procedure-reduce-arity-mask values 4294967300))
     (returned (2 32)))
    (reduce-arity-negative-mask
     (let ([arity (procedure-arity (procedure-reduce-arity-mask values -4294967296))])
       (arity-at-least-value arity))
     (returned 32))
    (rename-rejects-nonsymbol-name
     (begin (procedure-rename add1 17) 'accepted)
     contract)
    (rename-rejects-nonsymbol-realm
     (begin (procedure-rename add1 'named #f) 'accepted)
     contract)
    (rename-callable-struct
     (let ()
       (struct callable (f) #:property prop:procedure 0)
       (define proc (procedure-rename (callable add1) 'named 'other))
       (list (proc 4) (object-name proc) (procedure-realm proc) (procedure-arity proc)))
     (returned (5 named other 1)))
    (renamed-primitive-is-an-ordinary-procedure
     (let ([proc (procedure-rename add1 'named)])
       (list (primitive? proc) (primitive-closure? proc) (proc 4)))
     (returned (#f #f 5)))
    (first-class-arity-includes-uses-the-optional-argument-abi
     (list (runtime-apply procedure-arity-includes? (list add1 1))
           (runtime-apply procedure-arity-includes? (list add1 0 #t)))
     (returned (#t #f)))
    (reduce-arity-validates-realm-without-name
     (begin (procedure-reduce-arity add1 1 #f 17) 'accepted)
     contract)
    (reduce-mask-validates-realm-without-name
     (begin (procedure-reduce-arity-mask add1 2 #f 17) 'accepted)
     contract)))

(define procedure-context-cases
  '((rename-excludes-the-method-receiver
     (let ()
       (define-values (type new predicate ref set)
         (make-struct-type 'method #f 0 0 #f '() #f (lambda (self x) (+ x 2))))
       (define proc (procedure-rename (new) 'named))
       (list (procedure-arity proc) (procedure-arity-mask proc) (proc 5)))
     (returned (1 2 7)))
    (renamed-method-keeps-rest-arity
     (let ()
       (define-values (type new predicate ref set)
         (make-struct-type 'rest-method #f 0 0 #f '() #f
                           (case-lambda [() #f] [(self) 'empty] [(self a b . rest) rest])))
       (define proc (procedure-rename (new) 'named))
       (define arity (procedure-arity proc))
       (list (car arity) (arity-at-least-value (cadr arity)) (proc) (proc 'a 'b 'c)))
     (returned (0 2 empty (c))))
    (renamed-case-lambda-keeps-positional-dispatch
     (let ([proc (procedure-rename (case-lambda [() 'empty] [(a b) (values a b)] [(a b . tail) tail])
                                   'selected 'sample)])
       (list (procedure-realm proc) (object-name proc) (proc)
             (call-with-values (lambda () (proc 1 2)) list)
             (proc 1 2 3 4)))
     (returned (sample selected empty (1 2) (3 4))))
    (reduction-keeps-realm-without-a-new-name
     (let* ([proc (procedure-rename add1 'named 'old)]
            [narrowed (procedure-reduce-arity proc 1 #f 'other)]
            [masked (procedure-reduce-arity-mask proc 2 #f 'other)])
       (list (object-name narrowed) (procedure-realm narrowed) (narrowed 5)
             (object-name masked) (procedure-realm masked) (masked 6)))
     (returned (named old 6 named old 7)))
    (sparse-negative-mask-round-trip
     (let* ([proc (procedure-reduce-arity-mask values -4294967292)]
            [arity (procedure-arity proc)])
       (list (procedure-arity-mask proc) (car arity) (arity-at-least-value (cadr arity))
             (procedure-arity-includes? proc 2) (procedure-arity-includes? proc 31)
             (procedure-arity-includes? proc 32) (proc 'left 'right)))
     arity)
    (sparse-negative-mask-includes-exact-and-rest-arities
     (let* ([proc (procedure-reduce-arity-mask list -4294967292)]
            [arity (procedure-arity proc)])
       (list (procedure-arity-mask proc) (car arity) (arity-at-least-value (cadr arity))
             (procedure-arity-includes? proc 2) (procedure-arity-includes? proc 31)
             (procedure-arity-includes? proc 32) (proc 'left 'right)))
     (returned (-4294967292 2 32 #t #f #t (left right))))
    (reduce-arity-checks-the-rest-suffix
     (begin (procedure-reduce-arity (procedure-reduce-arity values '(1 3)) (arity-at-least 1)) 'accepted)
     contract)
    (fixed-arities-can-fill-gap-before-a-rest-suffix
     (let* ([proc (case-lambda [(a) 1] [(a b) 2] [(a b c . tail) (+ 3 (length tail))])]
            [narrowed (procedure-reduce-arity proc (arity-at-least 1))])
       (list (procedure-arity-mask narrowed) (narrowed 10) (narrowed 10 20) (narrowed 10 20 30 40)))
     (returned (-2 1 2 4)))
    (arity-membership-accepts-an-index-wider-than-i32
     (let ([n 4294967296])
       (list (procedure-arity-includes? values n)
             (procedure-arity-includes? add1 n)
             (procedure-arity-includes? (procedure-reduce-arity values (arity-at-least 32)) n)))
     (returned (#t #f #t)))
    (wide-arity-lists-still-validate-later-entries
     (begin (procedure-reduce-arity values '(536870912 invalid)) 'accepted)
     contract)
    (apply-forwards-zero-one-and-many-values
     (list (call-with-values (lambda () (core-apply values '())) list)
           (call-with-values (lambda () (core-apply values '(one))) list)
           (call-with-values
            (lambda () (runtime-apply core-apply (list values 'first 'second '(third fourth))))
            list))
     (returned (() (one) (first second third fourth))))
    (apply-keeps-trailing-list-check-and-evaluation-order
     (let ([events '()])
       (define (record tag value) (set! events (cons tag events)) value)
       (define result
         (with-handlers ([exn:fail:contract? (lambda (_) 'contract)])
           (core-apply (record 'operator values) (record 'value 7) (record 'tail '(8 . 9)))))
       (list result (reverse events)))
     (returned (contract (operator value tail))))
    (apply-still-checks-the-callee-result-count
     (let ([one (core-apply values '(1 2))]) one)
     arity)
    (compose-retains-callee-results
     (list ((core-compose list values) 1 2)
           ((core-compose1 add1 (lambda (x) (values x))) 2)
           (call-with-values (lambda () ((core-compose values add1) 3)) list))
     (returned ((1 2) 3 (4))))
    (procedure-predicate-runs-its-operand-once
     (let ([calls 0])
       (define result
         (if (procedure? (begin (set! calls (add1 calls)) values)) 'yes 'no))
       (list result calls))
     (returned (yes 1)))
    (lexical-procedure-predicate-keeps-result-check
     (let ([procedure? (lambda (value) (values value value))])
       (let ([result (procedure? 'input)]) result))
     arity)))

(define native-procedure-imports
  '((require (only-in (quote #%kernel) [apply core-apply])
             (only-in racket/function identity [identity library-identity])
             (only-in racket/base [compose core-compose] [compose1 core-compose1])
             (only-in racket/base [compose library-compose] [compose1 library-compose1]
                      [procedure-arity-includes? renamed-arity-includes?]))))

(define procedure-imports
  '((require (only-in (quote #%kernel) [apply core-apply])
             (only-in webracket/primitives identity [compose core-compose] [compose1 core-compose1])
             (only-in webracket/function [identity library-identity]
                      [compose library-compose] [compose1 library-compose1])
             (only-in racket/base [procedure-arity-includes? renamed-arity-includes?]))))

(define procedure-module-cases
  '((core-and-provider-composition
     (list (identity 'core) (library-identity 'provider)
           ((library-compose list values) 'a 'b)
           ((library-compose1 add1 add1) 5))
     (returned (core provider (a b) 7)))
    (renamed-arity-predicate
     (let ([result (if (renamed-arity-includes? (runtime-apply procedure-reduce-arity (list values 32)) 32)
                       'included 'missing)])
       result)
     (returned included))))

(define procedure-bootstrap-cases
  '((core-composition-rejects-nonprocedures
     (begin (core-compose #f) 'accepted)
     contract)
    (first-class-core-composition-rejects-nonprocedures
     (begin (runtime-apply core-compose1 (list add1 17)) 'accepted)
     contract)))

;; procedure-cases-for : boolean? -> list?
;;   Exercise provider bindings in modules and core composition contracts in bootstrap.
(define (procedure-cases-for module?)
  (append procedure-repros procedure-context-cases (if module? procedure-module-cases procedure-bootstrap-cases)))

(define procedure-library-definition
  '(define published-arity-procedure
     (procedure-reduce-arity-mask (procedure-rename list 'published-arity 'library-realm) -4294967292)))

(define procedure-consumer-check
  '(let* ([proc published-arity-procedure]
          [arity (procedure-arity proc)])
     (list (object-name proc) (procedure-realm proc) (procedure-arity-mask proc)
           (car arity) (arity-at-least-value (cadr arity)) (proc 'left 'right))))

(define procedure-consumer-expected '(published-arity library-realm -4294967292 2 32 (left right)))
