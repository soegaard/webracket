#lang racket

(require rackunit
         (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                  simplify-LFE parse unexpand unparse-all unparse-LFE current-simplify-profile-stats)
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand))

(define checked-operations '(memf assf findf remf filter andmap ormap))
(define kept-calls
  (append
   (for*/list ([operation (in-list checked-operations)]
               [predicate '(p 17 (quote ()) (lambda (x) #t))])
     `(,operation ,predicate '()))
   '((andmap '() '(#t)) (ormap '() '(#t)))))
(define safe-operations '(member assoc assq assv memq memv remove remq remv))

;; simplify/profile : any/c boolean? -> LFE Expr
;;   Exercise real expansion and simplification with either profiling setting.
(define (simplify/profile expression profile?)
  (define stats (make-hasheq (list (cons 'rule-fires (make-hasheq)) (cons 'rule-deltas (make-hasheq)))))
  (parameterize ([current-simplify-profile-stats (and profile? stats)])
    (simplify-LFE (parse (unexpand (topexpand (datum->syntax #f expression)))))))

(for* ([profile? '(#f #t)] [call (in-list kept-calls)])
  (test-case (format "retain ~a; profiling ~a" call profile?)
    ;; Validation is required even when the caller ignores the result.
    (for ([body (in-list (list call `(begin ,call 'done) `(let ([unused ,call]) 'done)))])
      (define result (simplify/profile `(lambda (p) ,body) profile?))
      (for ([expression (in-list (list result (simplify-LFE result)))])
        (define symbols (flatten (unparse-all (unparse-LFE expression))))
        (check-equal? (count (lambda (x) (eq? x (first call))) symbols) 1)))))

(for* ([profile? '(#f #t)] [operation (in-list safe-operations)])
  (test-case (format "safe empty-list fold for ~a; profiling ~a" operation profile?)
    (define result (simplify/profile `(lambda (x) (,operation x '())) profile?))
    (for ([expression (in-list (list result (simplify-LFE result)))])
      (define datum (unparse-all (unparse-LFE expression)))
      (check-false (member operation (flatten datum)))
      (check-equal? ((eval datum (make-base-namespace)) 17)
                    (if (memq operation '(remove remq remv)) '() #f)))))
