#lang webracket/base

(require racket/string
         (only-in racket/string [string-contains? renamed-contains?])
         (prefix-in owned: webracket/string)
         "string-no-regexp-native.rkt")

;; Repro: requiring the full string surface must not retain unused trim code.
(define contains-as-value renamed-contains?)
(define checks
  (list (eq? (string-contains? "alpha" "a") #t)
        (eq? (string-contains? "alpha" "missing") #f)
        (string-prefix? "alpha" "al")
        (string-suffix? "alpha" "ha")
        (non-empty-string? "alpha")
        (equal? (string-join '("a" "b") ",") "a,b")
        (equal? (string-append* '("a" "b" "c")) "abc")
        (eq? (contains-as-value "alpha" "ph") #t)
        (eq? (owned:string-contains? "alpha" "ph") #t)
        (equal? (owned:string-find "alpha" "ph") 2)
        (native-string-checks)))
(unless (and (= (length checks) 11) (andmap (lambda (v) (eq? v #t)) checks))
  (error 'string-no-regexp "unexpected results: ~s" checks))
;; Use the same output port as the native module's initialization message.
(displayln "string-no-regexp-all-ok: 11 checks")
