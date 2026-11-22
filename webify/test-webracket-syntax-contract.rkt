#lang racket/base

(require rackunit
         (prefix-in erased: "../pkgs/webracket/syntax/contract.rkt"))

(test-case "normally expanded macro contracts preserve the supplied contract"
  (check-equal? (procedure-arity erased:macro-expr/c) 3)
  (define contract (lambda (_value) #f))
  (for* ([argument? (in-list '(#t #f))]
         [name (in-list '(#f queue-expression "queue expression"))])
    (check-eq? (erased:macro-expr/c argument? name contract) contract)))

(test-case "expansion-time contract erasure still preserves the expression"
  (define expr #'(side-effecting-expression))
  (check-eq? (erased:wrap-expr/c #'integer? expr) expr)
  (check-eq? (erased:wrap-expr/c #'integer? expr
                               #:arg? #f #:name 'result #:macro 'example)
             expr))
