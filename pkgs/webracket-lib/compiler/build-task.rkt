#lang racket

;; Cooperative graph tasks keep every coordinator mutation on one Racket thread.
;; Only dependency waits yield; worker processes perform the parallel CPU work.
(provide call-with-build-tasks start-build-task make-build-task complete-build-task!
         await-build-task build-task-ready?)
(require racket/control)

(struct build-task (name [result #:mutable] [waiters #:mutable]) #:transparent)
(struct scheduler (tag [ready #:mutable]) #:transparent)
(define current-scheduler (make-parameter #f))

;; make-build-task : any/c -> build-task?
;;   Allocate a completion that a worker or coordinator task can supply later.
(define (make-build-task name) (build-task name #f '()))

;; build-task-ready? : build-task? -> boolean?
;;   Report whether a task has completed, including completion with an exception.
(define (build-task-ready? task) (and (build-task-result task) #t))

;; enqueue! : (-> any) -> void?
;;   Schedule one continuation after already runnable coordinator tasks.
(define (enqueue! thunk)
  (define s (current-scheduler))
  (set-scheduler-ready! s (append (scheduler-ready s) (list thunk))))

;; complete-build-task! : build-task? list? -> void?
;;   Resolve a task with (cons 'values results) or (list 'error exception).
(define (complete-build-task! task result)
  (when (build-task-ready? task) (error 'build-tasks "task completed twice: ~a" (build-task-name task)))
  (set-build-task-result! task result)
  (for ([resume (in-list (reverse (build-task-waiters task)))]) (enqueue! resume))
  (set-build-task-waiters! task '()))

;; start-build-task : any/c (-> any) -> build-task?
;;   Preserve dynamic parameters and run a graph operation until it needs to wait.
(define (start-build-task name thunk)
  (define task (make-build-task name))
  (define parameters (current-parameterization))
  (define tag (scheduler-tag (current-scheduler)))
  (enqueue!
   (lambda ()
     (call-with-parameterization parameters
       (lambda ()
         (reset-at tag
           (with-handlers ([exn:fail? (lambda (e) (complete-build-task! task (list 'error e)))])
             (complete-build-task! task (cons 'values (call-with-values thunk list)))))))))
  task)

;; await-build-task : build-task? -> any
;;   Suspend a graph continuation without restarting it or holding a worker slot.
(define (await-build-task task)
  (unless (build-task-ready? task)
    (define tag (scheduler-tag (current-scheduler)))
    (shift-at tag resume
      (set-build-task-waiters! task
        (cons (lambda () (resume (void))) (build-task-waiters task)))))
  (match (build-task-result task)
    [(cons 'values results) (apply values results)]
    [(list 'error exception) (raise exception)]))

;; call-with-build-tasks : (-> any) (boolean? -> void?) -> any
;;   Drive graph continuations and external completions until the root finishes.
(define (call-with-build-tasks thunk poll!)
  (parameterize ([current-scheduler (scheduler (make-continuation-prompt-tag 'build-task) '())])
    (define root (start-build-task 'root thunk))
    (let loop ()
      (cond
        [(build-task-ready? root) (await-build-task root)]
        [else
         (define s (current-scheduler))
         (cond
           [(pair? (scheduler-ready s))
            (define next (car (scheduler-ready s)))
            (set-scheduler-ready! s (cdr (scheduler-ready s)))
            (next)
            (poll! #f)]
           [else (poll! #t)])
         (loop)]))))
