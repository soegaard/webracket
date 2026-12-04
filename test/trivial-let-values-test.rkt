#lang racket

(require rackunit
         (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                  simplify-LFE parse unexpand unparse-all unparse-LFE current-simplify-profile-stats)
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand))

(define required-bindings
  (list #'(let ([x (values)]) x)
        #'(let ([x (values 1 2)]) x)
        #'(let ([x (values)]) (if #t x #f))
        #'(let ([x (values 1 2)]) (if #t x #f))
        #'(lambda (produce) (let ([x (produce)]) x))
        #'(lambda (produce) (let ([x (produce)]) (if #t x #f)))
        #'(lambda (produce) (let ([x (values (produce))]) (if #t x #f)))
        #'(let ([x (integer-sqrt/remainder 5)]) x)
        #'(lambda (car) (let ([x (car #f)]) x))
        #'(lambda (values) (let ([x (values 1)]) (if #t x #f)))
        #'(lambda (not) (let ([x (not #f)]) x))
        #'(lambda (box) (let ([x (box 7)]) x))
        #'(lambda (v i) (let ([x (vector-ref v i)]) x))
        #'(let ([x (box (values))]) x)
        #'(let ([x (not (values 1 2))]) x)))

(define redundant-bindings
  (list #'(let ([x 7]) x)
        #'(let ([x #f]) x)
        #'(let ([x '()]) x)
        #'(lambda (y) (let ([x y]) x))
        #'(lambda (y) (let ([x (add1 y)]) x))
        #'(lambda (y) (let ([x (add1 y)]) (if #t x #f)))
        #'(let ([x (if #t 7 (values))]) x)
        #'(let ([x (lambda () 7)]) x)
        #'(lambda (y) (let ([x (not y)]) x))
        #'(lambda (y) (let ([x (fixnum? y)]) x))
        #'(lambda (n) (let ([x (make-vector n)]) x))
        #'(lambda (y) (let ([x (box y)]) x))
        #'(let ([x (current-output-port)]) x)
        #'(lambda (p) (let ([x (current-output-port p)]) x))))

;; simplify/profile : syntax? boolean? -> (values any/c hash?)
;;   Observe whether a value-count check remains and whether trivial elimination fired.
(define (simplify/profile stx profile?)
  (define stats (make-hasheq (list (cons 'rule-fires (make-hasheq)) (cons 'rule-deltas (make-hasheq)))))
  (define result
    (parameterize ([current-simplify-profile-stats (and profile? stats)])
      (simplify-LFE (parse (unexpand (topexpand stx))))))
  (values result stats))

(for* ([profile? '(#f #t)] [stx (in-list required-bindings)])
  (test-case (format "retain value-count check; profiling ~a: ~s" profile? (syntax->datum stx))
    (define-values (result stats) (simplify/profile stx profile?))
    (check-not-false (member 'let-values (flatten (unparse-all (unparse-LFE result)))))
    ;; Reprocessing the simplified body must not expose another unchecked path.
    (check-not-false (member 'let-values (flatten (unparse-all (unparse-LFE (simplify-LFE result))))))
    (when profile?
      (check-equal? (hash-ref (hash-ref stats 'rule-fires) 'let-trivial 0) 0))))

(for* ([profile? '(#f #t)] [stx (in-list redundant-bindings)])
  (test-case (format "eliminate proven single-valued binding; profiling ~a: ~s" profile? (syntax->datum stx))
    (define-values (result stats) (simplify/profile stx profile?))
    (check-false (member 'let-values (flatten (unparse-all (unparse-LFE result)))))
    (when profile?
      (check-true (positive? (hash-ref (hash-ref stats 'rule-fires) 'let-trivial 0))))))
