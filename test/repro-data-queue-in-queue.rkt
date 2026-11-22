#lang webracket/base

(require data/queue)

(define q (make-queue))
(enqueue! q 'item)
;; The host's in-queue macro imports make-apply-contract and macro-expr/c.
(unless (equal? (for/list ([value (in-queue q)]) value) '(item))
  (error 'queue-sequence "incorrect sequence result"))
(js-log "queue-sequence-ok")
