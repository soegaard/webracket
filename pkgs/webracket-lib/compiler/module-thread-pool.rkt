#lang racket

;; This module is loaded only for the opt-in backend on Racket CS with parallel
;; threads. Compiler declarations are shared; mutable module instances are not.
(provide run-module-thread-pool)
(require racket/async-channel racket/future)
(define-namespace-anchor anchor)
(struct worker (thread inbox spawned [job #:mutable]) #:transparent)

;; run-module-thread-pool : list? exact-positive-integer? path? path? symbol? procedure? -> (values list? hash?)
;;   Emit prepared jobs in isolated compiler instances on a bounded thread pool.
(define (run-module-thread-pool jobs count directory worker-module worker-export observer)
  (unless (and (eq? (system-type 'vm) 'chez-scheme) (futures-enabled?))
    (error 'module-thread-pool "parallel threads require Racket CS with parallelism enabled"))
  (define started (current-inexact-milliseconds))
  (define owner (make-custodian))
  (define messages (make-async-channel))
  (define workers '())
  (define pool #f)
  (define pending (for/list ([job (in-list jobs)] [i (in-naturals)]) (cons i job)))
  (define answers (make-vector (length jobs)))
  (define completed 0)
  (define running 0)
  (define peak 0)
  (define startup 0)
  (define startup-wall 0)
  (define events '())
  ;; observe! : string? integer? pair? real? -> void?
  ;;   Keep scheduling observations and their callbacks on the coordinator.
  (define (observe! kind id job time)
    (define event (hasheq 'kind kind 'job (car job) 'module (hash-ref (cdr job) 'module)
                          'worker id 'milliseconds time))
    (set! events (cons event events))
    (observer event))
  ;; dispatch! : worker? -> void?
  ;;   Send at most one job to each persistent worker.
  (define (dispatch! w)
    (unless (null? pending)
      (set-worker-job! w (car pending))
      (async-channel-put (worker-inbox w) (car pending))
      (set! pending (cdr pending))))
  (dynamic-wind
    void
    (lambda ()
      (unless (null? jobs)
        (make-directory* directory)
        (parameterize ([current-custodian owner] [current-subprocess-custodian-mode 'kill])
          (set! pool (make-parallel-thread-pool (min count (length jobs))))
          (define source (namespace-anchor->namespace anchor))
          (parameterize ([current-namespace source]) (dynamic-require worker-module #f))
          (for ([id (in-range 1 (add1 (min count (length jobs))))])
            (define spawned (current-inexact-milliseconds))
            (define namespace (make-base-empty-namespace))
            ;; Attaching instances would share counters, primitive registries,
            ;; constant tables, and parameter defaults between compilations.
            (namespace-attach-module-declaration source worker-module namespace)
            (define inbox (make-async-channel))
            (define t
              (parameterize ([current-namespace namespace]
                             [current-environment-variables
                              (environment-variables-copy (current-environment-variables))]
                             [exit-handler (lambda (status) (error 'module-thread-worker "worker requested exit: ~a" status))])
                (thread
                 (lambda ()
                   ;; reply : any/c -> void?
                   ;;   Transfer results directly, preserving generated binding identity.
                   (define (reply message) (async-channel-put messages (cons id message)))
                   (with-handlers ([(lambda (_) #t)
                                    (lambda (failure)
                                      (reply (list 'failed (if (exn? failure) (exn-message failure)
                                                              (format "uncaught exception: ~s" failure))))
                                      ;; Keep death from racing the diagnostic message.
                                      (sync never-evt))])
                     (define emit (dynamic-require worker-module worker-export))
                     (reply (list 'ready (current-inexact-milliseconds)))
                     (let loop ()
                       (define job (async-channel-get inbox))
                       (define log (build-path directory (format "job-~a.log" (car job))))
                       (reply (list 'start (current-inexact-milliseconds)))
                       (define result
                         (call-with-output-file log
                           (lambda (out)
                             (parameterize ([current-output-port out] [current-error-port out])
                               (emit (cdr job)))) #:exists 'replace))
                       (reply (list 'done result (current-inexact-milliseconds)))
                       (loop))))
                 #:pool pool)))
            (set! workers (append workers (list (worker t inbox spawned #f))))))
        (let loop ()
          (unless (= completed (length jobs))
            (define message
              (apply sync messages
                     (for/list ([w (in-list workers)] [id (in-naturals 1)])
                       (handle-evt (thread-dead-evt (worker-thread w)) (lambda (_) (list id 'dead))))))
            (define id (car message))
            (define w (list-ref workers (sub1 id)))
            (match (cdr message)
              [(list 'ready time)
               (set! startup (+ startup (- time (worker-spawned w))))
               (set! startup-wall (max startup-wall (- time started)))
               (dispatch! w)]
              [(list 'start time)
               (set! running (add1 running))
               (set! peak (max peak running))
               (observe! "start" id (worker-job w) time)]
              [(list 'done result time)
               (set! running (sub1 running))
               (observe! "finish" id (worker-job w) time)
               (vector-set! answers (car (worker-job w)) result)
               (set! completed (add1 completed))
               (set-worker-job! w #f)
               (dispatch! w)]
              [failure
               (error 'module-thread-pool "module ~a: ~a; worker logs: ~a"
                      (if (worker-job w) (hash-ref (cdr (worker-job w)) 'module) "<startup>")
                      (match failure [(list 'failed text) text] [_ "worker terminated unexpectedly"])
                      directory)])
            (loop)))))
    (lambda ()
      ;; The custodian closes its pool and stops its threads together.
      (custodian-shutdown-all owner)
      (for ([w (in-list workers)]) (thread-wait (worker-thread w)))))
  (values (vector->list answers)
          (hasheq 'jobs count 'workerBackend "threads" 'workerProcesses 0 'workerThreads (length workers)
                  'peakWorkers peak 'workerStartupMilliseconds startup 'workerStartupWallMilliseconds startup-wall
                  'workerPoolMilliseconds (if (null? jobs) 0 (- (current-inexact-milliseconds) started))
                  'workerEvents (reverse events))))
