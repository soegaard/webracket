#lang webracket/base

(require data/queue)

;; check : any/c symbol? -> void?
;;   Fail visibly when a queue operation has the wrong result.
(define (check result name)
  (unless result (error name "queue provider regression")))

(define q (make-queue))
(check (queue? q) 'constructor)
(check (queue-empty? q) 'initial-empty)
(check (= (queue-length q) 0) 'initial-length)
(enqueue! q 'first)
(enqueue! q 'second)
(check (not (queue-empty? q)) 'nonempty)
(check (= (queue-length q) 2) 'queued-length)
(check (equal? (queue->list q) '(first second)) 'queue-list)
(check (equal? (for/list ([value (in-queue q)]) value) '(first second))
       'queue-sequence)
(check (eq? (dequeue! q) 'first) 'first-out)
(check (eq? (dequeue! q) 'second) 'second-out)
(check (queue-empty? q) 'drained-empty)
(check (= (queue-length q) 0) 'drained-length)
(check (null? (for/list ([value (in-queue q)]) value)) 'empty-sequence)

;; These references exercise the wrapper-factory exports as well as direct calls.
(define factory make-queue)
(define empty? queue-empty?)
(define other (factory))
(check (queue? other) 'first-class-constructor)
(check (empty? other) 'first-class-empty)
(enqueue! other 'third)
(check (eq? (dequeue! other) 'third) 'first-class-fifo)
(check (empty? other) 'first-class-drained)
(js-log "queue-behavior-ok")
