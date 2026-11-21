#lang webracket/base

(require (only-in racket/string string-contains?))

;; Repro: this single non-regexp operation used to pull in the regexp provider.
(unless (eq? (string-contains? "alpha" "ph") #t)
  (error 'string-no-regexp "containment did not return #t"))
(js-log "string-no-regexp-selective-ok")
