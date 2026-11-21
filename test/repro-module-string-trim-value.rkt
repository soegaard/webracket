#lang webracket/base

(require (only-in racket/string [string-trim renamed-trim])
         (only-in webracket/private/string-trim-public [string-trim direct-trim])
         "string-trim-provider-included.rkt")

;; No regexp literal or primitive in this fixture can trigger regexp discovery.
;; Public procedure values must retain their implementation and metadata.
(for ([trim (in-list (list renamed-trim native-trim direct-trim))])
  (unless (and (equal? (apply trim '("  Save  ")) "Save")
               (equal? (keyword-apply trim '(#:left? #:repeat?) '(#f #t)
                                      '("xxSavexxxx" "xx"))
                       "xxSave")
               (equal? (procedure-arity trim) '(1 2)))
    (error 'string-trim-value "procedure value lost its behavior or arity"))
  (define-values (required allowed) (procedure-keywords trim))
  (unless (and (null? required) (equal? allowed '(#:left? #:repeat? #:right?)))
    (error 'string-trim-value "procedure value lost its keyword metadata")))
;; This direct keyword call also imports the adapter's generated raw helper.
;; The public value must stay distinct when both generated exports are present.
(unless (equal? (direct-trim "xxSavexx" "xx" #:right? #f) "Savexx")
  (error 'string-trim-value "direct keyword call used the wrong binding"))
(js-log "string-trim-value-ok")
