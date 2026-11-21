#lang webracket/base

(require "string-trim-provider-included.rkt")

(define actual (trim-included "  Save  "))
(unless (equal? actual "Save")
  (error 'string-trim-order "expected ~s, got ~s" "Save" actual))
(js-log "string-trim-order-ok")
