#lang racket

(require rackunit
         (only-in "../pkgs/webracket/list.rkt" [rest provider-rest]))

(for ([v (in-list (list '() 1 #f '(1 . 2) '(1 2 . 3) (cons 1 (box 2))
                        (read (open-input-string "#0=(1 . #0#)"))))])
  (test-case (format "rest rejects nonempty-improper or empty input: ~s" v)
    (for ([proc (in-list (list rest provider-rest))])
      (check-exn (lambda (e)
                   (and (exn:fail:contract? e)
                        (string-prefix? (exn-message e) "rest:")))
                 (lambda () (proc v))))))

(for ([xs '((1) (1 2) (1 2 3) (#f (nested) #()))])
  (test-case (format "rest returns the original proper-list tail: ~s" xs)
    (check-eq? (provider-rest xs) (cdr xs))
    (check-equal? (provider-rest xs) (rest xs))))

(test-case "rest has unary procedure arity"
  (check-equal? (procedure-arity provider-rest) 1)
  (check-exn exn:fail:contract:arity? (lambda () (provider-rest)))
  (check-exn exn:fail:contract:arity? (lambda () (provider-rest '(1) '(2)))))
