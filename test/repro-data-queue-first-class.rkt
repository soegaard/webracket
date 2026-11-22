#lang webracket/base

(require data/queue)

;; Using the contracted procedure as a value imports its wrapper factory.
(define factory make-queue)
(define q (factory))
(when (void? q)
  (error 'queue-first-class "factory returned void instead of a queue"))
(enqueue! q 'item)
(unless (eq? (dequeue! q) 'item)
  (error 'queue-first-class "factory did not produce a usable queue"))
(js-log "queue-first-class-ok")
