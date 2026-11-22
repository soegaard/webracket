#lang webracket/base

(require (only-in racket/string string-trim))

;; Repro: string-trim correctly rejects byte regexps; its diagnostic must retain
;; the operation, contract, and rejected value while printing that value.
(define caught
  (with-handlers ([exn:fail? values])
    (string-trim "Save" #rx#"x")))
(unless (and (exn:fail:contract? caught)
             (not (exn:fail:contract:variable? caught))
             (equal? (exn-message caught)
                     "string-trim: contract violation\n  expected: (or/c string? regexp?)\n  given: #rx#\"x\""))
  (error 'byte-regexp-trim-error "unexpected exception: ~s"
         (if (exn? caught) (exn-message caught) caught)))
(js-log "byte-regexp-trim-error-ok")
