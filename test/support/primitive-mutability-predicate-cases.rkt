#lang racket/base

(require racket/match)

(provide mutability-predicate-primitives mutability-predicate-arity-checks hash-kind-predicates
         mutability-predicate-arguments literal-mutability-examples literal-mutability-refusals
         mutability-predicate-cases module-mutability-predicate-cases mutability-predicate-imports)

(define hash-kind-predicates '(hash-eq? hash-eqv? hash-equal? hash-equal-always?))

(define literal-mutability-examples
  '((immutable? (immutable? '#hasheq((key . 1))) #t)
    (mutable-box? (mutable-box? '#&1) #f)
    (immutable-box? (immutable-box? '#&1) #t)
    (mutable-vector? (mutable-vector? '#(1)) #f)
    (immutable-vector? (immutable-vector? '#(1)) #t)
    (mutable-string? (mutable-string? "x") #f)
    (immutable-string? (immutable-string? "x") #t)
    (mutable-bytes? (mutable-bytes? #"x") #f)
    (immutable-bytes? (immutable-bytes? #"x") #t)))

(define mutability-predicate-primitives
  (append (map car literal-mutability-examples)
          '(mutable-hash? immutable-hash? hash?)
          hash-kind-predicates))

(define mutability-predicate-arity-checks
  (for/list ([_ (in-list mutability-predicate-primitives)]) '(#f #t #f #f #f)))

(define hash-inputs
  '((hasheq 'key 1) (make-hasheq '((key . 1)))
    (hasheqv 'key 1) (make-hasheqv '((key . 1)))
    (hash 'key 1) (make-hash '((key . 1)))
    (hashalw 'key 1) (make-hashalw '((key . 1)))))

(define non-hash-struct '(let () (struct ordinary (value) #:transparent) (ordinary 9)))

;; mutability-predicate-arguments : symbol? -> (listof list?)
;;   Supply constructors and literal inputs independently of the declarations.
(define (mutability-predicate-arguments name)
  (map list
       (case name
         [(immutable?)
          '(#f '(one two) (box 1) '#&1 (vector 1) '#(1) (string #\a) "a" (bytes 65) #"a"
               (hash 'key 1) (make-hash))]
         [(mutable-box? immutable-box?) '(#f (box 1) '#&1 '#(1))]
         [(mutable-vector? immutable-vector?) '(#f (vector 1) '#(1) '#&1)]
         [(mutable-string? immutable-string?) '(#f (string #\a) "a" #"a")]
         [(mutable-bytes? immutable-bytes?) '(#f (bytes 65) #"a" "a")]
         [else (append hash-inputs (list #f non-hash-struct))])))

(define literal-mutability-refusals
  '((immutable? (immutable? (quote-syntax "x")) (returned #f))
    (mutable-box? (mutable-box? (quote-syntax #&1)) (returned #f))
    (immutable-vector? (immutable-vector? (quote-syntax #(1))) (returned #f))
    (hash-eq? (hash-eq? #f) contract)
    (immutable-hash? (immutable-hash? '#hasheq((key . 1))) (returned #t))))

(define mutability-predicate-cases
  (append
   (for/list ([row (in-list literal-mutability-examples)])
     (match-define (list name expr result) row)
     (list (string->symbol (format "mutability-literal-~a" name)) expr `(returned ,result)))
   (for/list ([row (in-list literal-mutability-refusals)] [n (in-naturals)])
     (match-define (list name expr result) row)
     (list (string->symbol (format "mutability-refused-~a-~a" name n)) expr result))
   '((mutability-literal-pair (immutable? '(1 2)) (returned #f))
     (mutability-constructor-contract (immutable? (make-string -1)) contract)
     (mutability-discarded-hash-contract (begin (hash-eq? #f) 'done) contract)
     (mutability-typed-hash-single-result
      (runtime-apply (lambda (h) (let ([r (hash-eq? h)]) r)) (list (hasheq 'a 1))) (returned #t))
     (mutability-typed-hash-single-result-error
      (runtime-apply (lambda (h) (let ([r (hash-eq? h)]) r)) (list #f)) contract)
     (mutability-hash-contract-operand-once
      (let ([calls 0])
        (define result
          (observe-single-result (lambda () (hash-eq? (begin (set! calls (add1 calls)) #f)))))
        (list result calls))
      (returned (contract 1)))
     (mutability-predicate-operand-value-count
      (let ([result (immutable? (values 1 2))]) result)
      arity)
     (mutability-shadowed-predicate
      (let ([immutable? (lambda (x) (values x 'extra))])
        (let ([result (immutable? '#(1))]) result))
      arity))))

;; mutability-predicate-imports : boolean? -> list?
;;   Rename the same core bindings through each language's supported exports.
(define (mutability-predicate-imports native?)
  `((require (only-in ,(if native? 'racket/mutability 'webracket/primitives)
                       [mutable-box? renamed-mutable-box-predicate?] [immutable-hash? renamed-immutable-hash?])
             (only-in racket/base [hash-eq? renamed-hash-eq?]))))

(define module-mutability-predicate-cases
  '((mutability-renamed-box (renamed-mutable-box-predicate? '#&1) (returned #f))
    (mutability-renamed-immutable-hash (renamed-immutable-hash? (hasheq 'a 1)) (returned #t))
    (mutability-renamed-hash-kind (runtime-apply renamed-hash-eq? (list #f)) contract)))
