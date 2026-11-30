#lang webracket/base
(require "left.rkt" "right.rkt" "macros.rkt")
(js-log "main-init")
(js-log (identity-value (left)))
(js-log (right))
(js-log (eq? shared same))
(module+ test
  (require webracket/unsafe/document)
  (error 'dormant "unused test must not run"))
(module+ worker
  (js-log "selected-child"))
