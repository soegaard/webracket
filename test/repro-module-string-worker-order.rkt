#lang webracket/base

(require "string-worker-provider-included.rkt")

;; check : any/c any/c -> void?
;;   Compare the provider result with the result established by native Racket.
(define (check actual expected)
  (unless (equal? actual expected)
    (error 'string-worker-provider "expected ~s, got ~s" expected actual)))

(check (split-class-tokens "we-menu-item is-disabled") '("we-menu-item" "is-disabled"))
(check (split-options "::a::::b::" "::" #t #f) '("a" "" "b"))
(check (split-options "::a::::b::" "::" #f #f) '("" "a" "" "b" ""))
(check (split-options "::a::::b::" "::" #t 'yes) '("a" "b"))
(check (split-options "::a::::b::" "::" #f #t) '("" "a" "b" ""))
(check (split-options "ababa" "aba" #t #f) '())
(check (split-options "" "::" #f #f) '())
(check (split-options "ab" "" #t #f) '("" "a" "b" ""))
(check (split-options "a.*b.*c" ".*" #f #f) '("a" "b" "c"))
(check (split-default " \talpha\n beta\r " #t) '("alpha" "beta"))
(check (split-default " \talpha\n beta\r " #f) '("" "alpha" "beta" ""))
(check (split-default "\u00a0alpha\u00a0" #t) '("\u00a0alpha\u00a0"))
(check (split-default "" #f) '())
(check (split-default " \t " #f) '("" ""))
(check (split-default " \t " #t) '())
(check (join-class-tokens '("we-menu-item" "is-disabled")) "we-menu-item is-disabled")
(check (join-class-tokens '()) "")
(check (join-class-tokens '("one")) "one")
(check (join-options '("a" "b" "c") ", " "[" " and " "]") "[a, b and c]")
(check (join-options '("a" "b") ", " "[" " and " "]") "[a and b]")
(check (join-options '("a") ", " "[" " and " "]") "[a]")
(check (join-options '() ", " "[" " and " "]") "[]")
(js-log "string-worker-order-ok: 22 checks")
