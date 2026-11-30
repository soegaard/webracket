#lang racket
(provide expansion-probe)
(require "parallel-worker-probe.rkt")
(define context (make-parameter 'base))

;; expansion-probe : hash? procedure? -> hash?
;;   Exercise suspension, isolated parameters, and exactly-once worker execution.
(define (expansion-probe job ask)
  (unless (eq? (context) 'base) (error 'probe "inherited another job's parameters"))
  (define name (hash-ref job 'module))
  (when (hash-ref job 'effects #f)
    (display-to-file "entered\n" (hash-ref job 'effects) #:exists 'append))
  (case (hash-ref job 'mode #f)
    [(raise-value) (raise 'intentional-raised-value)]
    [(break) (break-thread (current-thread)) (sleep 0)])
  (define result (probe job))
  (define answers
    (parameterize ([context name])
      (for/list ([query (in-list (hash-ref job 'queries '()))])
        (define answer (apply ask query))
        (unless (equal? (context) name) (error 'probe "lost suspended parameters"))
        answer)))
  (hash-set result 'answers answers))
