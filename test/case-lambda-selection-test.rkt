#lang racket

(require rackunit
         (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                  simplify-LFE parse unexpand unparse-all unparse-LFE current-simplify-profile-stats)
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand))

(define matching-cases
  (list
   (list "rest before fixed" #'((case-lambda [xs 'first] [(x) 'second]) 42) 'first)
   (list "dotted before fixed" #'((case-lambda [(x . xs) 'first] [(x y) 'second]) 1 2) 'first)
   (list "duplicate fixed arities" #'((case-lambda [(x) 'first] [(y) 'second]) 1) 'first)
   (list "matching fixed before rest" #'((case-lambda [(x) 'first] [xs 'second]) 1) 'first)
   (list "nonmatching fixed before rest" #'((case-lambda [(x) 'first] [xs 'second]) 1 2) 'second)
   (list "dotted at its minimum" #'((case-lambda [(x y . xs) 'first] [(x y) 'second]) 1 2) 'first)
   (list "dotted above its minimum" #'((case-lambda [(x y . xs) 'first] [xs 'second]) 1 2 3) 'first)
   (list "too few for dotted" #'((case-lambda [(x y . xs) 'first] [(x) 'second]) 1) 'second)
   (list "overlapping dotted clauses" #'((case-lambda [(x . xs) 'first] [(x y . ys) 'second]) 1 2 3) 'first)
   (list "rest with no arguments" #'((case-lambda [xs 'first] [() 'second])) 'first)
   (list "fixed zero before rest" #'((case-lambda [() 'first] [xs 'second])) 'first)
   (list "skip several nonmatching clauses"
         #'((case-lambda [(x) 'second] [(x y z . xs) 'second] [(x y) 'first]) 1 2) 'first)))

;; simplify/profile : syntax? boolean? -> (values any/c hash?)
;;   Inspect the actual simplified expression and whether clause selection fired.
(define (simplify/profile stx profile?)
  (define stats (make-hasheq (list (cons 'rule-fires (make-hasheq)) (cons 'rule-deltas (make-hasheq)))))
  (define result
    (parameterize ([current-simplify-profile-stats (and profile? stats)])
      (simplify-LFE (parse (unexpand (topexpand stx))))))
  (values (unparse-all (unparse-LFE result)) stats))

(for* ([profile? '(#f #t)] [entry (in-list matching-cases)])
  (test-case (format "~a; profiling ~a" (first entry) profile?)
    (define-values (result stats) (simplify/profile (second entry) profile?))
    (define symbols (flatten result))
    (define chosen (third entry))
    (check-not-false (member chosen symbols))
    (check-false (member (if (eq? chosen 'first) 'second 'first) symbols))
    (check-false (member 'case-lambda symbols))
    (when profile?
      (check-equal? (hash-ref (hash-ref stats 'rule-fires) 'case-lambda-arm-selection 0) 1))))

(for* ([profile? '(#f #t)]
       [stx (in-list (list #'((case-lambda [(x) 'first] [(x y z) 'second]) 1 2)
                          #'((case-lambda [(x y . xs) 'first] [(x y z . xs) 'second]) 1)
                          #'((case-lambda))))])
  (test-case (format "unmatched call retains dispatch; profiling ~a: ~s" profile? (syntax->datum stx))
    (define-values (result stats) (simplify/profile stx profile?))
    (check-not-false (member 'case-lambda (flatten result)))
    (when profile?
      (check-equal? (hash-ref (hash-ref stats 'rule-fires) 'case-lambda-arm-selection 0) 0))))

(for ([profile? '(#f #t)])
  (test-case (format "simplify each case-lambda clause body; profiling ~a" profile?)
    (define-values (result stats)
      (simplify/profile #'(case-lambda
                            [(x . rest) (mpair? x) (+ 1 2)]
                            [(x) (mpair? x) (+ 3 4)])
                        profile?))
    (check-equal? result '(case-lambda ((x . rest) (quote 3)) ((x) (quote 7))))
    (when profile?
      (define fires (hash-ref stats 'rule-fires))
      (check-equal? (hash-ref fires 'dead-pure-begin 0) 2)
      (check-equal? (hash-ref fires 'case-lambda-arm-selection 0) 0))))

(test-case "a case-lambda clause retains reads of a recursive binding"
  (define-values (result stats)
    (simplify/profile #'(lambda (invoke)
                          (letrec ([x (invoke (case-lambda
                                                [() (mpair? x) 'unreachable]
                                                [(y) y]))])
                            x))
                      #f))
  (check-not-false (memq 'mpair? (flatten result))))
