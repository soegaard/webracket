#lang racket

;; Only the coordinator owns the graph and publishes artifacts. Workers receive
;; prepared values, never a request to recursively build another module.
(provide run-module-worker-pool current-module-worker-wrapper current-module-worker-observer
         write-worker-value read-worker-value)
(require racket/fasl racket/async-channel racket/runtime-path)

(define-runtime-path worker-path "module-worker-pool.rkt")
(define-runtime-path emitter-path "compile-module.rkt")
(define-runtime-path thread-pool-path "module-thread-pool.rkt")

;; Tests may supply (wrapper-module isolation-file) to guard children like the
;; coordinator. The worker module is inserted before the isolation argument.
(define current-module-worker-wrapper (make-parameter '()))
(define current-module-worker-observer (make-parameter void))

;; write-worker-value : path-string? any/c -> void?
;;   Preserve shared and uninterned symbols within a complete job envelope.
(define (write-worker-value path value)
  (call-with-output-file path
    (lambda (out) (write-bytes (s-exp->fasl value) out)) #:exists 'truncate/replace)
  (void))

;; read-worker-value : path-string? -> any/c
;;   Decode one immutable request or response without textual symbol interning.
(define (read-worker-value path)
  (fasl->s-exp (file->bytes path)))

(struct worker (process input output log spawned [job #:mutable]) #:transparent)

;; run-module-worker-pool : list? exact-positive-integer? path? #:emit procedure? -> (values list? hash?)
;;   Select the opt-in thread backend without changing artifact semantics.
(define (run-module-worker-pool jobs count directory #:emit emit
                                #:worker-module [worker-module emitter-path]
                                #:worker-export [worker-export 'emit-prepared-module-unit!]
                                #:backend [backend 'processes])
  ; Defaults: process workers and the production emitter.
  (unless (exact-positive-integer? count)
    (raise-argument-error 'module-worker-pool "exact-positive-integer?" count))
  (unless (memq backend '(processes threads))
    (raise-argument-error 'module-worker-pool "(or/c 'processes 'threads)" backend))
  (case backend
    [(threads)
     (unless (dynamic-require 'racket/base 'make-parallel-thread-pool (lambda () #f))
       (error 'module-worker-pool "thread workers require Racket 8.18.0.2 or later"))
     ((dynamic-require thread-pool-path 'run-module-thread-pool)
      jobs count directory worker-module worker-export (current-module-worker-observer))]
    [else (run-process-worker-pool jobs count directory emit worker-module worker-export)]))

;; run-process-worker-pool : list? exact-positive-integer? path? procedure? path? symbol? -> (values list? hash?)
;;   Bound subprocess concurrency and return results in submission order.
(define (run-process-worker-pool jobs count directory emit worker-module worker-export)
  (define start (current-inexact-milliseconds))
  (define timeline '())
  (define peak 0)
  (define running 0)
  (define startup 0)
  (define startup-wall 0)
  (define process-count 0)
  ;; observe! : hash? -> void?
  ;;   Retain measured scheduling events and allow deterministic test barriers.
  (define (observe! event)
    (set! timeline (cons event timeline))
    ((current-module-worker-observer) event))
  (define results
    (cond
      [(null? jobs) '()]
      [(= count 1)
       (set! peak 1)
       (define owner (make-custodian))
       (dynamic-wind
         void
         (lambda ()
           (parameterize ([current-custodian owner] [current-subprocess-custodian-mode 'kill])
             (for/list ([job (in-list jobs)] [index (in-naturals)])
               (define begin (current-inexact-milliseconds))
               (observe! (hasheq 'kind "start" 'job index 'module (hash-ref job 'module)
                                'worker 0 'milliseconds begin))
               (define result (emit job))
               (observe! (hasheq 'kind "finish" 'job index 'module (hash-ref job 'module)
                                'worker 0 'milliseconds (current-inexact-milliseconds)))
               result)))
         (lambda () (custodian-shutdown-all owner)))]
      [else
       (make-directory* directory)
       (define pending (for/list ([job (in-list jobs)] [i (in-naturals)]) (cons i job)))
       (define answers (make-vector (length jobs)))
       (define completed 0)
       (define workers '())
       (define owner (make-custodian))
       ;; send! : worker? any/c -> void?
       ;;   Reserve stdout for short control messages; payloads use binary files.
       (define (send! w value)
         (write value (worker-input w)) (newline (worker-input w)) (flush-output (worker-input w)))
       ;; dispatch! : worker? -> void?
       ;;   Assign at most one prepared job to a ready worker.
       (define (dispatch! w)
         (unless (null? pending)
           (define next (car pending))
           (set! pending (cdr pending))
           (set-worker-job! w next)
           (define request (build-path directory (format "job-~a.fasl" (car next))))
           (define response (build-path directory (format "result-~a.fasl" (car next))))
           (define log (build-path directory (format "job-~a.log" (car next))))
           (write-worker-value request (cdr next))
           (send! w (list 'run (car next) (path->string request) (path->string response) (path->string log)))))
       (dynamic-wind
         void
         (lambda ()
           (parameterize ([current-custodian owner] [current-subprocess-custodian-mode 'kill])
             (for ([i (in-range (min count (length jobs)))])
               (define log (open-output-file (build-path directory (format "worker-~a.log" i)) #:exists 'replace))
               (define spawned (current-inexact-milliseconds))
               (define wrapper (current-module-worker-wrapper))
               (define-values (process output input _err)
                 (apply subprocess #f #f log 'new (find-system-path 'exec-file)
                        (append '("-y") (if (null? wrapper) '() (list (car wrapper)))
                                (list (path->string worker-path))
                                (if (null? wrapper) '() (cdr wrapper))
                                (list (path->string worker-module)
                                      (symbol->string worker-export)))))
               (set! workers (cons (worker process input output log spawned #f) workers))
               (set! process-count (add1 process-count)))
             (let loop ()
               (unless (= completed (length jobs))
                 (define message
                   (apply sync
                     (for/list ([w (in-list workers)])
                       (handle-evt (worker-output w)
                         (lambda (port)
                           (define line (read-line port 'any))
                           (cons w (if (eof-object? line) line (call-with-input-string line read))))))))
                 (define w (car message))
                 (define payload (cdr message))
                 (define pid (subprocess-pid (worker-process w)))
                 (match payload
                   ['ready
                    (set! startup (+ startup (- (current-inexact-milliseconds) (worker-spawned w))))
                    (set! startup-wall (- (current-inexact-milliseconds) start))
                    (dispatch! w)]
                   [(list 'started index time)
                    (unless (and (worker-job w) (= index (car (worker-job w))))
                      (error 'module-worker-pool "unexpected worker job: ~s" payload))
                    (set! running (add1 running))
                    (set! peak (max peak running))
                    (observe! (hasheq 'kind "start" 'job index 'module (hash-ref (cdr (worker-job w)) 'module)
                                     'worker pid 'milliseconds time))]
                   [(list 'done index response time)
                    (unless (and (worker-job w) (= index (car (worker-job w))))
                      (error 'module-worker-pool "unexpected worker result: ~s" payload))
                    (define name (hash-ref (cdr (worker-job w)) 'module))
                    (define result (read-worker-value response))
                    (unless (hash-ref result 'ok?)
                      (error 'module-worker-pool "module ~a: ~a\n  worker log: ~a" name
                             (hash-ref result 'message) (hash-ref result 'log)))
                    (set! running (sub1 running))
                    (observe! (hasheq 'kind "finish" 'job index 'module name 'worker pid 'milliseconds time))
                    (vector-set! answers index (hash-ref result 'value))
                    (set! completed (add1 completed))
                    (set-worker-job! w #f)
                    (dispatch! w)]
                   [_ (error 'module-worker-pool "worker exited or sent invalid data while compiling ~a: ~s\n  worker log: ~a"
                             (if (worker-job w) (hash-ref (cdr (worker-job w)) 'module) "<startup>")
                             payload (object-name (worker-log w)))])
                 (loop)))))
         (lambda ()
           ;; Kill each process group before observing its termination, so an
           ;; assembler cannot survive a worker error or coordinator break.
           (for ([w (in-list workers)])
             (subprocess-kill (worker-process w) #t))
           (for ([w (in-list workers)]) (subprocess-wait (worker-process w)))
           (custodian-shutdown-all owner)))
       (vector->list answers)]))
  (values results
          (hasheq 'jobs count 'workerBackend "processes" 'workerProcesses process-count 'workerThreads 0 'peakWorkers peak
                  'workerStartupMilliseconds startup
                  'workerStartupWallMilliseconds startup-wall
                  'workerPoolMilliseconds (if (null? jobs) 0 (- (current-inexact-milliseconds) start))
                  'workerEvents (reverse timeline))))

(module+ main
  (define args (current-command-line-arguments))
  (define control (current-output-port))
  (define commands (make-async-channel))
  (define job-owner (make-custodian))
  ;; reply : any/c -> void?
  ;;   Keep compiler diagnostics separate from the coordinator protocol.
  (define (reply value) (write value control) (newline control) (flush-output control))
  ;; An abruptly terminated coordinator closes stdin. Monitor it even while a
  ;; job is running and stop that job's subprocesses before exiting the worker.
  (define watcher
    (thread
     (lambda ()
       (let loop ()
         (define command (read))
         (cond [(eof-object? command) (custodian-shutdown-all job-owner) (exit 1)]
               [else (async-channel-put commands command) (loop)])))))
  (define emit (dynamic-require (string->path (vector-ref args 0)) (string->symbol (vector-ref args 1))))
  (reply 'ready)
  (let loop ()
    (match (async-channel-get commands)
      [(list 'run index request response log)
       (define result
         (with-handlers ([exn:fail? (lambda (e) (hasheq 'ok? #f 'message (exn-message e) 'log log))])
           (call-with-output-file log
             (lambda (out)
               (parameterize ([current-output-port out] [current-error-port out]
                              [current-custodian job-owner] [current-subprocess-custodian-mode 'kill])
                 (define job (read-worker-value request))
                 (reply (list 'started index (current-inexact-milliseconds)))
                 (hasheq 'ok? #t 'value (emit job)))) #:exists 'replace)))
       (write-worker-value response result)
       (reply (list 'done index response (current-inexact-milliseconds)))
       (loop)]
      [_ (error 'module-worker "invalid coordinator request")])))
