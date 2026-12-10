#lang racket/base

(provide remaining-fold-resource-predicates remaining-fold-stencil-policies
         remaining-fold-predicate-cases remaining-fold-general-cases remaining-fold-equality-probes
         remaining-fold-provider-imports remaining-fold-provider-form remaining-fold-provider-expected
         remaining-fold-cache-cases)

;; The third column is the answer for the constructed value. The literal
;; controls use representations shared by all these predicates.
(define predicate-witnesses
  '((bytes-converter? (bytes-open-converter "UTF-8" "UTF-8") #t)
    (continuation-mark-key? (make-continuation-mark-key) #t)
    (continuation-mark-set? (current-continuation-marks) #t)
    (continuation-prompt-tag? (unsafe-root-continuation-prompt-tag) #t)
    (security-guard? (current-security-guard) #t)
    (custodian? (current-custodian) #t)
    (custodian-box? (make-custodian-box (current-custodian) #f) #t)
    (date? (date* 0 0 0 1 1 2000 6 0 #f 0 0 "UTC") #t)
    (date*? (date* 0 0 0 1 1 2000 6 0 #f 0 0 "UTC") #t)
    (procedure? (lambda () 'sample) #t)
    ($stencil-vector? ($system-stencil-vector 1 'sample) #t)
    ($system-stencil-vector? ($system-stencil-vector 1 'sample) #t)
    (stencil-vector? (stencil-vector 1 'sample) #t)
    (thread? (current-thread) #t)
    (thread-group? (current-thread-group) #t)
    (treelist? (treelist 'sample) #t)
    (will-executor? (make-will-executor) #t)
    (chaperone? (vector 'sample) #f)
    (continuation? (lambda () 'sample) #f)
    (fxvector? (vector 'sample) #f)
    (subprocess? (current-thread) #f)))

(define remaining-fold-resource-predicates
  (for/list ([witness (in-list predicate-witnesses)]
             #:unless (memq (car witness) '($stencil-vector? $system-stencil-vector? stencil-vector?
                                            chaperone? continuation? fxvector? subprocess?)))
    (car witness)))

(define remaining-fold-stencil-policies
  '([$stencil-vector? (target wr-any-stencil-vector?)]
    [$system-stencil-vector? (target wr-system-stencil-vector?)]
    [stencil-vector? (target wr-stencil-vector?)]
    [stencil-vector-mask-width (target wr-stencil-vector-mask-width)]))

(define remaining-fold-predicate-cases
  (for/list ([witness (in-list predicate-witnesses)])
    (define name (car witness))
    (define input (cadr witness))
    (define expected (caddr witness))
    (list name
          `(let ([v ,input] [count 0])
             (list (,name #f)
                   (,name '#(1 2))
                   (,name '#s(fold-probe 1))
                   (,name (quote-syntax marker))
                   (,name v)
                   (runtime-call ,name v)
                   (,name (begin (set! count (add1 count)) #f))
                   count
                   (wrong-arity (lambda () (apply ,name '())))
                   (wrong-arity (lambda () (apply ,name '(#f #t))))))
          `(#f #f #f #f ,expected ,expected #f 1 arity arity))))

(define remaining-fold-general-cases
  '((identity
     (let ([count 0] [v (box 'same)])
       (list (identity #f) (identity '(1 . 2)) (identity '#(1 2))
             (prefab-struct-key (identity '#s(fold-probe 1))) (identity 1/2) (identity -0.0)
             (identity (begin (set! count (add1 count)) 'ran)) count
             (eq? v (runtime-call identity v))
             (wrong-arity (lambda () (apply identity '())))
             (wrong-arity (lambda () (apply identity '(#f #t))))))
     (#f (1 . 2) #(1 2) fold-probe 1/2 -0.0 ran 1 #t arity arity))
    (stencil-vector-mask-width
     (list (stencil-vector-mask-width)
           (apply stencil-vector-mask-width '())
           (wrong-arity (lambda () (apply stencil-vector-mask-width '(1)))))
     (26 26 arity))
    (stencil-domains
     (let ([plain (stencil-vector 1 'sample)] [system ($system-stencil-vector 1 'sample)])
       (list ($stencil-vector? plain) ($stencil-vector? system)
             (stencil-vector? plain) (stencil-vector? system)
             ($system-stencil-vector? plain) ($system-stencil-vector? system)))
     (#t #t #t #f #f #t))))

;; Compare the actual two-literal invocation with independent runtime dispatch.
(define remaining-fold-equality-probes
  '((small-fixnum 42 42)
    (target-bignum 536870912 536870912)
    (large-bignum 1208925819614629174706176 1208925819614629174706176)
    (different-kinds 1 1.0)
    (same-flonum 1.5 1.5)
    (signed-zero 0.0 -0.0)
    (nan +nan.0 +nan.0)
    (symbol same same)
    (keyword #:same #:same)
    (string "same" "same")
    (bytes #"same" #"same")
    (pair (1 . 2) (1 . 2))
    (vector #(1 2) #(1 2))
    (box #&1 #&1)
    (prefab #s(fold-probe 1) #s(fold-probe 1))
    (hash #hash((key . 1)) #hash((key . 1)))
    (hash-eq-bytes #hasheq((#"same" . 1)) #hasheq((#"same" . 1)))
    (hash-eqv-bytes #hasheqv((#"same" . 1)) #hasheqv((#"same" . 1)))
    (rational 1/2 1/2)
    (complex 1+2i 1+2i)))

(define remaining-fold-provider-imports
  '((require (only-in webracket/primitives [identity core-identity])
             (only-in webracket/function [identity provider-identity]))))

(define remaining-fold-provider-form
  '(let ([trace '()])
     (list (core-identity #f) (provider-identity #f)
           (core-identity '#(1 2)) (provider-identity '#(1 2))
           (core-identity (begin (set! trace (cons 'core trace)) 'value))
           (provider-identity (begin (set! trace (cons 'provider trace)) 'value))
           trace
           (runtime-call core-identity 'core)
           (runtime-call provider-identity 'provider)
           (let ([identity (lambda (v) (list 'shadow v))]) (identity #f)))))

(define remaining-fold-provider-expected '(#f #f #(1 2) #(1 2) value value (provider core) core provider (shadow #f)))

;; The published dependency contains every migrated fold. A source-free
;; consumer can execute the folded results after the dependency is removed.
(define remaining-fold-cache-cases
  (let ([unary-names (append remaining-fold-resource-predicates
                             '($stencil-vector? $system-stencil-vector? stencil-vector?))])
    (list
     (list 'remaining-folds
           `(list ,@(for/list ([name (in-list unary-names)]) `(,name #f))
                  (identity '(1 . 2)) (stencil-vector-mask-width))
           `(returned (,@(for/list ([name (in-list unary-names)]) #f) (1 . 2) 26))))))
