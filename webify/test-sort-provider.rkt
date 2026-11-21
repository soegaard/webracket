#lang racket/base

(require rackunit
         (prefix-in provider: "../pkgs/webracket/list.rkt")
         (only-in "../pkgs/webracket/private/sort-public.rkt" sort/raw))

(test-case "public sort keeps its two-argument interface and keywords"
  (check-equal? (provider:sort '(3 1 2) <) '(1 2 3))
  (check-equal? (provider:sort '((3 c) (1 a) (1 b)) < #:key car)
                '((1 a) (1 b) (3 c)))
  (check-true (procedure-arity-includes? provider:sort 2))
  (check-false (procedure-arity-includes? provider:sort 4))
  (check-exn exn:fail:contract:arity?
             (lambda () (provider:sort '(3 1 2) < #f #f))))

(test-case "private list sort engine preserves positional key and cache arguments"
  (check-equal? (sort/raw '(3 1 2) <) '(1 2 3))
  (check-equal? (sort/raw '((3 c) (1 a) (1 b)) < car #f)
                '((1 a) (1 b) (3 c)))
  (define key-count 0)
  (check-equal? (sort/raw '((3 c) (1 a) (2 b)) <
                         (lambda (value)
                           (set! key-count (add1 key-count))
                           (car value))
                         #t)
                '((1 a) (2 b) (3 c)))
  (check-equal? key-count 3))
