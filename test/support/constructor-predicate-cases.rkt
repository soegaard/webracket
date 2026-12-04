#lang racket/base

(require racket/list racket/match)

(provide (struct-out constructor-fold) constructor-folds
         constructor-predicate-cases module-constructor-predicate-cases
         constructor-case-imports constructor-provider-source)

(struct constructor-fold (constructor predicate answer good-calls bad-calls) #:transparent)

;; The expected answers and inputs are independent of compiler metadata.
(define constructor-folds
  (for*/list
      ([row (in-list
             '([vector-immutable (() (7) (1 2 3 4 5 6)) ()
                                  [immutable? #t]]
               [vector->immutable-vector (((vector 7)) ((quote #(7)))) ((wrong-type (#f) contract))
                                         [immutable? #t]]
               [string (() (#\λ) (#\a #\β) (#\a #\b #\c #\d #\e #\f)) ((wrong-char (#\a #f) contract))
                       [immutable? #f] [mutable-string? #t] [immutable-string? #f]]
               [make-string ((0) (2) (2 #\λ))
                            ((wrong-length (-1) contract) (bad-fill (0 #f) contract) (too-large (18446744073709551616) failure))
                            [immutable? #f] [mutable-string? #t] [immutable-string? #f]]
               [string-copy (("abc") ((string #\λ))) ((wrong-type (#f) contract))
                            [immutable? #f] [mutable-string? #t] [immutable-string? #f]]
               [string->immutable-string (("abc") ((string #\λ))) ((wrong-type (#f) contract))
                                         [immutable? #t] [mutable-string? #f] [immutable-string? #t]]
               [string-append-immutable (() ("a") ("a" "β") ("a" "b" "" "d" "e" "f")) ((wrong-type ("a" #f) contract))
                                        [immutable? #t]]
               [symbol->immutable-string (((quote λ))) ((wrong-type ("a") contract)) [immutable? #t]]
               [keyword->immutable-string (((quote #:κ))) ((wrong-type ("a") contract)) [immutable? #t]]
               [bytes (() (255) (0 255) (1 2 3 4 5 6)) ((wrong-type (0 #f) contract) (out-of-range (0 256) contract))
                      [immutable? #f] [mutable-bytes? #t] [immutable-bytes? #f]]
               [make-bytes ((0) (2) (2 255))
                           ((wrong-length (-1) contract) (bad-fill (0 256) contract) (too-large (18446744073709551616) failure))
                           [immutable? #f]]
               [bytes->immutable-bytes ((#"abc") ((bytes 0 255))) ((wrong-type (#f) contract))
                                       [immutable? #t]]))]
       [predicate+answer (in-list (cdddr row))])
    (match-define (list constructor good-calls bad-calls _ ...) row)
    (match-define (list predicate answer) predicate+answer)
    (constructor-fold constructor predicate answer good-calls bad-calls)))

;; label-cases : constructor-fold? list? -> list?
;;   Identify each case by its predicate, constructor and scenario.
(define (label-cases fold rows)
  (for/list ([row (in-list rows)])
    (cons (string->symbol (format "~a/~a/~a" (constructor-fold-predicate fold)
                                 (constructor-fold-constructor fold) (car row)))
          (cdr row))))

;; output-case : symbol? symbol? list? -> datum?
;;   Observe operand output and ensure a failing operand stops subsequent work.
(define (output-case predicate constructor args)
  (define recorded
    (for/list ([arg (in-list args)] [i (in-naturals)])
      `(begin (write-char (integer->char ,(+ 97 i))) ,arg)))
  `(let ([port (open-output-string)])
     (define result
       (observe-single-result
        (lambda ()
          (parameterize ([current-output-port port])
            (let ([answer (,predicate (,constructor ,@recorded))])
              (write-char #\z)
              answer)))))
     (list result (map char->integer (string->list (get-output-string port))))))

;; cases-for : constructor-fold? -> list?
;;   Exercise every fold with values, errors, ordered effects and shadows.
(define (cases-for fold)
  (match-define (constructor-fold constructor predicate answer good-calls bad-calls) fold)
  (define args (last good-calls))
  (label-cases
   fold
   (append
    (for/list ([operands (in-list good-calls)] [i (in-naturals)])
      (list (string->symbol (format "good-~a" i)) `(,predicate (,constructor ,@operands)) `(returned ,answer)))
    (for/list ([row (in-list bad-calls)])
      (match-define (list label operands result) row)
      (list label `(begin (,predicate (,constructor ,@operands)) 'after) result))
    `((effects ,(output-case predicate constructor args)
                (returned ((returned ,answer) ,(append (build-list (length args) (lambda (i) (+ i 97))) '(122)))))
      (operand-zero ,(output-case predicate constructor (cons '(values) (cdr args))) (returned (arity (97))))
      (operand-many ,(output-case predicate constructor (cons '(values 1 2) (cdr args))) (returned (arity (97))))
      (operand-error ,(output-case predicate constructor (cons '(car #f) (cdr args))) (returned (contract (97))))
      (unknown-producer
       (runtime-apply (lambda (produce) (,predicate (,constructor (produce) ,@(cdr args))))
                      (list (lambda () ,(car args)))) (returned ,answer))
      (forward-read (letrec ([x (,predicate (,constructor later ,@(cdr args)))] [later ,(car args)]) x) contract)
      (shadow-constructor
       (let ([,constructor (lambda args (values 1 2))]) (,predicate (,constructor ,@args))) arity)
      (shadow-predicate
       (let ([,predicate (lambda (value) 'foreign-predicate)]) (,predicate (,constructor ,@args)))
       (returned foreign-predicate))))))

(define constructor-predicate-cases
  (append
   (append-map cases-for constructor-folds)
   '((make-string/default-fill
      (char->integer (string-ref (make-string 2) 1)) (returned 0))
     (make-bytes/default-fill
      (bytes-ref (make-bytes 2) 1) (returned 0))
     (make-string/validate-after-operands
      (let ([events '()])
        (define result
          (observe-single-result
           (lambda () (immutable? (make-string (begin (set! events '(length)) -1)
                                               (begin (set! events (cons 'fill events)) #\a))))))
        (list result (reverse events))) (returned (contract (length fill))))
     (string-copy/copy-isolated
      (let* ([source (string #\a)] [copy (string-copy source)])
        (string-set! copy 0 #\b)
        (list (eq? source copy) (immutable? copy) (string=? source "a") (string=? copy "b")))
      (returned (#f #f #t #t)))
     (string->immutable-string/identity-and-copy
      (let* ([literal "a"] [source (string #\a)] [copy (string->immutable-string source)])
        (string-set! source 0 #\b)
        (list (eq? literal (string->immutable-string literal)) (eq? source copy)
              (immutable? copy) (string=? copy literal)
              (observe-single-result (lambda () (string-set! copy 0 #\b))))) (returned (#t #f #t #t contract)))
     (bytes->immutable-bytes/identity-and-copy
      (let* ([literal #"a"] [source (bytes 97)] [copy (bytes->immutable-bytes source)])
        (bytes-set! source 0 98)
        (list (eq? literal (bytes->immutable-bytes literal)) (eq? source copy)
              (immutable? copy) (bytes-ref copy 0)
              (observe-single-result (lambda () (bytes-set! copy 0 98))))) (returned (#t #f #t 97 contract)))
     (vector->immutable-vector/identity-and-copy
      (let* ([literal '#(7)] [element (box 7)] [source (vector element)] [copy (vector->immutable-vector source)])
        (vector-set! source 0 8)
        (list (eq? literal (vector->immutable-vector literal)) (eq? source copy)
              (immutable? copy) (eq? element (vector-ref copy 0))
              (observe-single-result (lambda () (vector-set! copy 0 8))))) (returned (#t #f #t #t contract)))
     (string-append-immutable/copy-isolated
      (let* ([source (string #\a)] [copy (string-append-immutable source "b")])
        (string-set! source 0 #\c)
        (list (immutable? copy) (string=? copy "ab"))) (returned (#t #t))))))

;; renamed : symbol? -> symbol?
;;   Use distinct names even when the matrix already imports a renamed primitive.
(define (renamed name) (string->symbol (format "batch:~a" name)))

(define module-constructor-predicate-cases
  (append-map
   (lambda (fold)
     (match-define (constructor-fold constructor predicate answer good-calls _) fold)
     (define args (last good-calls))
     (label-cases
      fold
      (append
       `((renamed (,(renamed predicate) (,(renamed constructor) ,@args)) (returned ,answer))
         (renamed-operand-many (,(renamed predicate) (,(renamed constructor) (values 1 2) ,@(cdr args))) arity))
       (if (memq constructor '(string bytes vector-immutable))
           `((provider-constructor (,predicate (,(string->symbol (format "constructor-provider:~a" constructor)) ,@args))
                                   (returned ,(not answer))))
           '())
       (if (memq constructor '(string bytes))
           `((provider-predicate (,(string->symbol (format "constructor-provider:~a" predicate)) (,constructor ,@args))
                                 (returned foreign-predicate)))
           '()))))
   constructor-folds))

;; constructor-case-imports : boolean? -> list?
;;   Create real core renames and unrelated imports for the module fixtures.
(define (constructor-case-imports native?)
  (define predicates '(immutable-string? mutable-string? immutable-bytes? mutable-bytes?))
  (define constructors '(vector-immutable vector->immutable-vector string make-string string-copy
                          string->immutable-string string-append-immutable bytes make-bytes bytes->immutable-bytes))
  (define native-symbol/keyword
    '((only-in racket/symbol symbol->immutable-string [symbol->immutable-string batch:symbol->immutable-string])
      (only-in racket/keyword keyword->immutable-string [keyword->immutable-string batch:keyword->immutable-string])))
  `((require (only-in racket/base ,@(for/list ([name (in-list (cons 'immutable? constructors))]) (list name (renamed name))))
             (only-in ,(if native? 'racket/mutability 'webracket/primitives)
                      ,@predicates ,@(for/list ([name (in-list predicates)]) (list name (renamed name))))
             ,@(if native? native-symbol/keyword
                   '((only-in webracket/primitives symbol->immutable-string keyword->immutable-string
                              [symbol->immutable-string batch:symbol->immutable-string]
                              [keyword->immutable-string batch:keyword->immutable-string])))
             (prefix-in constructor-provider: "constructor-provider.rkt"))))

(define constructor-provider-source
  "#lang racket/base
(provide string bytes vector-immutable immutable? immutable-string? mutable-string? immutable-bytes? mutable-bytes?)
(define (string . args) (string->immutable-string \"foreign\"))
(define (bytes . args) (bytes->immutable-bytes #\"foreign\"))
(define (vector-immutable . args) (vector 7))
(define (immutable? value) 'foreign-predicate)
(define immutable-string? immutable?)
(define mutable-string? immutable?)
(define immutable-bytes? immutable?)
(define mutable-bytes? immutable?)")
