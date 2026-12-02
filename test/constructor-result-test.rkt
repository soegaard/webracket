#lang racket

(require rackunit racket/mutability
         (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                  simplify-LFE parse unexpand unparse-all unparse-LFE current-simplify-profile-stats)
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand))

(define checked-folds
  (append
   (for/list ([entry '((vector->immutable-vector x)
                      (make-vector x y)
                      (bytes x y)
                      (make-bytes x y)
                      (bytes->immutable-bytes x)
                      (string x y)
                      (make-string x y)
                      (string-copy x)
                      (string->immutable-string x)
                      (string-append-immutable x y)
                      (symbol->immutable-string x)
                      (keyword->immutable-string x))])
     (list 'immutable? entry))
   (for*/list ([predicate '(immutable-string? mutable-string?)]
               [entry '((string x y) (make-string x y) (string-copy x) (string->immutable-string x))])
     (list predicate entry))
   (for/list ([predicate '(immutable-bytes? mutable-bytes?)])
     (list predicate '(bytes x y)))
   (for/list ([constructor '(make-vector make-string make-bytes)])
     (list 'immutable? (list constructor)))))

(define safe-folds
  '((immutable? (box x) #f)
    (immutable? (box-immutable x) #t)
    (immutable? (vector x y) #f)
    (immutable? (vector-immutable x y) #t)
    (pair? (cons x y) #t)
    (vector-length (vector x y) 2)))

;; simplify/profile : any/c boolean? -> LFE Expr
;;   Exercise real expansion and simplification with either profiling setting.
(define (simplify/profile expression profile?)
  (define stats (make-hasheq (list (cons 'rule-fires (make-hasheq)) (cons 'rule-deltas (make-hasheq)))))
  (parameterize ([current-simplify-profile-stats (and profile? stats)])
    (simplify-LFE (parse (unexpand (topexpand (datum->syntax #f expression)))))))

(for* ([profile? '(#f #t)] [entry (in-list checked-folds)])
  (define predicate (first entry))
  (define call (second entry))
  (test-case (format "retain ~a under ~a; profiling ~a" call predicate profile?)
    (define result (simplify/profile `(lambda (x y) (,predicate ,call)) profile?))
    (for ([expression (in-list (list result (simplify-LFE result)))])
      (define symbols (flatten (unparse-all (unparse-LFE expression))))
      (check-equal? (count (lambda (x) (eq? x (first call))) symbols) 1)
      (check-false (member predicate symbols)))))

(for* ([profile? '(#f #t)] [entry (in-list safe-folds)])
  (define predicate (first entry))
  (define call (second entry))
  (test-case (format "safe elimination of ~a under ~a; profiling ~a" call predicate profile?)
    (define result (simplify/profile `(lambda (x y) (,predicate ,call)) profile?))
    (define symbols (flatten (unparse-all (unparse-LFE result))))
    (check-false (member predicate symbols))
    (check-false (member (first call) symbols))
    (check-not-false (member (third entry) symbols))))
