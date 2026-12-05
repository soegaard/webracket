#lang racket/base

(require racket/list racket/match)

(provide arithmetic-primitives arithmetic-arities arithmetic-arity-checks arithmetic-alias
         exact-integer-repro inexact-integer-repro
         arithmetic-cases module-arithmetic-cases)

(define arithmetic-arities
  `((+ . ,(arity-at-least 0)) (- . ,(arity-at-least 1))
    (* . ,(arity-at-least 0)) (/ . ,(arity-at-least 1))
    (add1 . 1) (sub1 . 1) (abs . 1)
    (bitwise-and . ,(arity-at-least 0)) (bitwise-ior . ,(arity-at-least 0))
    (bitwise-xor . ,(arity-at-least 0))))

(define arithmetic-primitives (map car arithmetic-arities))

(define arithmetic-arity-checks
  (for/list ([entry (in-list arithmetic-arities)])
    (define arity (cdr entry))
    (for/list ([n '(0 1 2 3 6)])
      (if (arity-at-least? arity) (>= n (arity-at-least-value arity)) (= n arity)))))

;; arithmetic-alias : symbol? -> symbol?
;;   Name a real renamed import in the module fixtures.
(define (arithmetic-alias name)
  (string->symbol (format "renamed-~a" name)))

(define exact-integer-repro
  '(lambda (b) (bitwise-ior (add1 (if b 1 2)))))
(define inexact-integer-repro
  '(lambda (b) (bitwise-ior (add1 (if b 1.0 2.0)))))

(define examples
  '((+ (5 2) 7) (- (5 2) 3) (* (5 2) 10) (/ (5 2) 5/2)
    (add1 (536870911) 536870912) (sub1 (-536870912) -536870913) (abs (-5/2) 5/2)
    (bitwise-and (7 3) 3) (bitwise-ior (7 8) 15) (bitwise-xor (7 3) 4)))

;; arithmetic-call-case : list? boolean? -> list?
;;   Exercise single-result forwarding from a direct or renamed core call.
(define (arithmetic-call-case example renamed?)
  (match-define (list name inputs value) example)
  (define operator (if renamed? (arithmetic-alias name) name))
  (define args (take '(a b) (length inputs)))
  (list (string->symbol (format "arithmetic-~a~a" name (if renamed? "-renamed" "")))
        `(runtime-apply (lambda ,args (let ([x (,operator ,@args)]) x)) (list ,@inputs))
        `(returned ,value)))

(define arithmetic-cases
  (append
   (for/list ([example (in-list examples)]) (arithmetic-call-case example #f))
   `((arithmetic-exact-repro (runtime-apply ,exact-integer-repro (list #t)) (returned 2))
     (arithmetic-inexact-repro (runtime-apply ,inexact-integer-repro (list #f)) contract))
   '((arithmetic-exact-sub1
      (runtime-apply (lambda (b) (bitwise-xor (sub1 (if b 7 11)))) (list #t)) (returned 6))
     (arithmetic-inexact-sub1
      (runtime-apply (lambda (b) (bitwise-xor (sub1 (if b 7.0 11.0)))) (list #f)) contract)
     (arithmetic-division-is-not-an-exact-integer
      (runtime-apply (lambda (b) (bitwise-ior (/ (if b 1 2) 3))) (list #t)) contract)
     (arithmetic-zero-argument-identities (list (+) (*)) (returned (0 1)))
     (arithmetic-bitwise-abi-direct-nullary
      (list (bitwise-and) (bitwise-ior) (bitwise-xor)) (returned (-1 0 0)))
     (arithmetic-bitwise-abi-indirect-nullary
      (list (runtime-apply bitwise-and '()) (runtime-apply bitwise-ior '())
            (runtime-apply bitwise-xor '()))
      (returned (-1 0 0)))
     (arithmetic-bitwise-abi-indirect-nonempty
      (map (lambda (p)
             (map (lambda (args) (runtime-apply p args)) '((7) (7 3) (1 2 3 4 5 6))))
           (list bitwise-and bitwise-ior bitwise-xor))
      (returned ((7 3 0) (7 7 7) (7 4 7))))
     (arithmetic-bitwise-abi-indirect-wrong-type
      (map (lambda (p)
             (list (observe-single-result (lambda () (runtime-apply p '(7.0))))
                   (observe-single-result (lambda () (runtime-apply p '(7 #f))))))
           (list bitwise-and bitwise-ior bitwise-xor))
      (returned ((contract contract) (contract contract) (contract contract))))
     (arithmetic-empty-subtraction (runtime-apply - '()) arity)
     (arithmetic-empty-division (runtime-apply / '()) arity)
     (arithmetic-add1-arity (runtime-apply add1 (list 7 8)) arity)
     (arithmetic-rhs-zero-values (let ([x (+ (values) 2)]) x) arity)
     (arithmetic-rhs-many-values (let ([x (bitwise-xor (values 7 9))]) x) arity)
     (arithmetic-signed-zero
      (let ([v (runtime-apply (lambda (b) (- (if b -0.0 0.0) 0)) (list #t))])
        (list (exact? v) v (/ 1.0 v))) (returned (#f -0.0 -inf.0)))
     (arithmetic-division-effect-order
      (let ([events '()])
        (define (mark tag value) (set! events (cons tag events)) value)
        (define result
          (with-handlers ([exn:fail:contract:divide-by-zero? (lambda (_) 'divide-by-zero)])
            (/ (mark 'first 7) (mark 'second 0) (mark 'third 2))))
        (list result (reverse events))) (returned (divide-by-zero (first second third))))
     (arithmetic-zero-keeps-operand
      (let ([calls 0])
        (define result (* 0 (add1 (if (begin (set! calls (add1 calls)) #t) 7 8))))
        (list result calls)) (returned (0 1)))
     (arithmetic-shadowed-numeric
      (let ([add1 (lambda (x) 'foreign)]) (+ (add1 5) 0)) contract)
     (arithmetic-shadowed-exact
      (let ([sub1 (lambda (x) 5.0)]) (bitwise-ior (sub1 4))) contract))))

(define module-arithmetic-cases
  (append
   (for/list ([example (in-list examples)]) (arithmetic-call-case example #t))
   '((arithmetic-renamed-exact-proof
      (runtime-apply (lambda (b) (renamed-bitwise-ior (renamed-add1 (if b 1 2)))) (list #f))
      (returned 3))
     (arithmetic-renamed-inexact-proof
      (runtime-apply (lambda (b) (renamed-bitwise-ior (renamed-add1 (if b 1.0 2.0)))) (list #t))
      contract)
     (arithmetic-bitwise-abi-renamed-nullary
      (list (renamed-bitwise-and) (renamed-bitwise-ior) (renamed-bitwise-xor))
      (returned (-1 0 0)))
     (arithmetic-foreign-add1
      (runtime-apply (lambda (b) (bitwise-ior (arithmetic-provider:add1 (if b 1 2)))) (list #t))
      contract))))
