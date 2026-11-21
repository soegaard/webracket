#lang webracket/base

(require (only-in racket/string [string-trim renamed-trim])
         "string-trim-provider-included.rkt"
         "string-trim-provider-cases.rkt")

(define public-count (check-string-trim-provider renamed-trim))
(define native-count (check-string-trim-provider native-trim))
(unless (and (equal? (renamed-trim "xxSavexx" "xx" #:left? #f) "xxSave")
             (equal? (trim-included/options "xxSavexxxx" "xx" #f #t #t) "xxSave")
             (equal? (trim-included/options "ababa" "aba" #t #t #f) "")
             (equal? (trim-included/options "ABSaveab" #px"(?i:ab)" #t #f #f) "Saveab"))
  (error 'string-trim-provider "direct or included keyword call failed"))
(unless (= public-count native-count 33)
  (error 'string-trim-provider "unexpected case count"))
(js-log "string-trim-provider-ok: 70 checks")
