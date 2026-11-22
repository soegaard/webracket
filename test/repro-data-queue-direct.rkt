#lang webracket/base

(require data/queue)

;; Direct calls import the generated helper with an extra caller argument.
(void (make-queue))
(js-log "queue-direct-ok")
