#lang webracket/base

(require racket/string)

;; check-contains : string? string? boolean? -> void?
;;   Require an actual boolean, including matches at index zero and later indexes.
(define (check-contains text needle expected)
  (define result (string-contains? text needle))
  (unless (eq? result expected)
    (error 'string-contains-repro "expected ~s, got ~s" expected result)))

;; Minimal repro: the module provider returned 0 for this call.
(check-contains "alpha" "a" #t)
(check-contains "alpha" "ph" #t)
(check-contains "alpha" "missing" #f)
(check-contains "alpha" "" #t)
(check-contains "" "" #t)
(check-contains "" "a" #f)
(js-log "module-string-contains-ok")
