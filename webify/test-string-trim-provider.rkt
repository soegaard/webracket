#lang racket/base

(require rackunit
         (prefix-in host: racket/string)
         (prefix-in provider: "../pkgs/webracket/string.rkt")
         (only-in "../pkgs/webracket/private/string-trim-public.rkt" string-trim/raw)
         (only-in racket/unsafe/undefined unsafe-undefined)
         "../test/string-trim-provider-cases.rkt")

(test-case "installed Racket establishes separator, keyword, and error expectations"
  (check-equal? (check-string-trim-provider host:string-trim) 33))

(test-case "module provider implements the public string-trim interface"
  (check-equal? (check-string-trim-provider provider:string-trim) 33))

(test-case "internal helper keeps the host argument order and omitted-separator sentinel"
  (check-equal? (string-trim/raw #t #f #t "  Save  " unsafe-undefined) "Save")
  (check-equal? (string-trim/raw #f #t #t "xxSavexxxx" "xx") "xxSave")
  (check-equal? (string-trim/raw #t #f #t "ababa" "aba") ""))
