#lang webracket/base
(require "shared.rkt")
(provide right (rename-out [shared same]))
;; right : -> exact-integer?
;;   Use the same dependency through another branch.
(define (right) (+ (answer) 1))
(js-log "right-init")
