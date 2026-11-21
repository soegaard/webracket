#lang racket/base

(require rackunit
         (prefix-in provider: "../pkgs/webracket/string.rkt")
         (only-in racket/string [string-contains? host-string-contains?]))

(test-case "string provider returns booleans while string-find retains indexes"
  (for ([args (in-list '(("alpha" "a") ("alpha" "ph") ("alpha" "missing")
                         ("alpha" "") ("" "") ("" "a")))])
    (define result (apply provider:string-contains? args))
    (check-true (boolean? result))
    (check-eq? result (apply host-string-contains? args)))
  (check-equal? (provider:string-find "alpha" "a") 0)
  (check-equal? (provider:string-find "alpha" "ph") 2)
  (check-false (provider:string-find "alpha" "missing")))
