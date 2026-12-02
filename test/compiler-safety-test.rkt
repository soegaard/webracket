#lang racket

(require rackunit
         (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                  parse unexpand simplify-LFE unparse-all unparse-LFE current-simplify-profile-stats)
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand))

;; simplify : any/c boolean? -> list?
;;   Exercise real expansion and both profiling paths, then expose readable IR.
(define (simplify expression profile?)
  (define stats (make-hasheq (list (cons 'rule-fires (make-hasheq)) (cons 'rule-deltas (make-hasheq)))))
  (parameterize ([current-simplify-profile-stats (and profile? stats)])
    (unparse-all (unparse-LFE (simplify-LFE (parse (unexpand (topexpand (datum->syntax #f expression)))))))))

(define retained
  '((boolean=? (lambda (b) (boolean=? (if (box-cas! b #f #t) #t #f) (if (box-cas! b #f #t) #t #f))))
    (char=? (lambda (b) (char=? (if (box-cas! b #f #t) #\a #\b) (if (box-cas! b #f #t) #\a #\b))))
    (string=? (lambda (b) (string=? (string (if (box-cas! b #f #t) #\a #\b))
                                    (string (if (box-cas! b #f #t) #\a #\b)))))
    (symbol=? (lambda (b) (symbol=? (if (box-cas! b #f #t) 'a 'b) (if (box-cas! b #f #t) 'a 'b))))
    (rest (rest (cons 1 2)))
    (rest (rest (list* 1 2 3)))
    (rest (rest '(1 . 2)))
    (rest (lambda (x) (rest (cons 1 x))))
    (/ (/ 1 0))
    (/ (lambda () (/ 1 0)))
    (/ (lambda (x) (/ 1 0 (if x 2 3))))
    (boolean=? (boolean=? #t))
    (boolean=? (boolean=? #t #t #t))
    (symbol=? (symbol=? 'a))
    (symbol=? (symbol=? 'a 'a 'a))))

(for* ([profile? '(#f #t)] [entry (in-list retained)])
  (test-case (format "retain ~s; profiling ~a" (second entry) profile?)
    (check-not-false (member (first entry) (flatten (simplify (second entry) profile?))))))

(for* ([profile? '(#f #t)]
       [entry (in-list
               '(((fixnum? 536870912) #f)
                 ((fixnum? -536870913) #f)
                 ((fixnum? (+ 536870911 1)) #f)
                 ((fixnum? 536870911) #t)
                 ((fixnum? -536870912) #t)
                 ((immutable? '#hash((a . 1))) #t)
                 ((immutable? '#hasheq((a . 1))) #t)))])
  (test-case (format "target-aware literal ~s; profiling ~a" (first entry) profile?)
    (define symbols (flatten (simplify (first entry) profile?)))
    (check-false (member (caar entry) symbols))
    (check-not-false (member (second entry) symbols))))

(for* ([profile? '(#f #t)]
       [entry (in-list
               '((string=? (lambda (x) (string=? (string-copy x) (string-copy x))))
                 (char=? (lambda (x) (char=? (char-upcase x) (char-upcase x))))
                 (symbol=? (lambda (x) (symbol=? (string->symbol x) (string->symbol x))))
                 (boolean=? (lambda (x) (boolean=? (if x #t #f) (if x #t #f))))
                 (rest (rest (cons 1 '(2 3))))
                 (rest (rest (list* 1 2 '(3))))))])
  (test-case (format "safe fold ~s; profiling ~a" (second entry) profile?)
    (check-false (member (first entry) (flatten (simplify (second entry) profile?))))))
