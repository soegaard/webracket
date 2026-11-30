#lang racket

(provide call-with-expansion-workers)
(require racket/async-channel racket/runtime-path
         "build-task.rkt" "module-worker-pool.rkt")
(define-runtime-path worker-path "expansion-worker-pool.rkt")
(define-runtime-path emitter-path "expand-module-worker.rkt")

(struct slot (process input output log spawned [jobs #:mutable] [active #:mutable] [reserved #:mutable]) #:transparent)
(struct request (number data handler parameters completion) #:transparent)

;; call-with-expansion-workers : integer? (-> path?) ((procedure?) -> any) -> (values any hash?)
;;   Expand with isolated processes and suspend dependency requests without replay.
(define (call-with-expansion-workers count directory-thunk thunk
                                     #:worker-module [worker-module emitter-path]
                                     #:worker-export [worker-export 'expand-module-worker])
  ; Defaults: the production expansion worker and its dependency-request protocol.
  (unless (exact-positive-integer? count)
    (raise-argument-error 'expansion-workers "exact-positive-integer?" count))
  (define directory #f)
  (define workers '())
  (define requests (make-hasheqv))
  (define waiting (make-hasheqv))
  (define pending '())
  (define next-number 0)
  (define active 0)
  (define peak 0)
  (define startup 0)
  (define events '())
  (define owner (make-custodian))
  (define started #f)
  ;; observe! : string? slot? integer? real? -> void?
  ;;   Distinguish active expansion from time suspended on dependencies.
  (define (observe! kind w number time)
    (define e (hasheq 'kind kind 'job number 'worker (subprocess-pid (slot-process w))
                     'module (hash-ref (request-data (hash-ref requests number)) 'module)
                     'milliseconds time))
    (set! events (cons e events))
    ((current-module-worker-observer) (hash-set e 'stage "expansion")))
  ;; send! : slot? any/c -> void?
  ;;   Send a short control message; identity-sensitive payloads use FASL files.
  (define (send! w message)
    (write message (slot-input w)) (newline (slot-input w)) (flush-output (slot-input w)))
  ;; start! : slot? request? -> void?
  ;;   Start one job while the process's other expansion contexts remain suspended.
  (define (start! w job)
    (define n (request-number job))
    (define input (build-path directory (format "job-~a.fasl" n)))
    (write-worker-value input (request-data job))
    (set-slot-jobs! w (cons n (slot-jobs w)))
    (set-slot-active! w n)
    (send! w (list 'run n (path->string input)
                   (path->string (build-path directory (format "result-~a.fasl" n)))
                   (path->string (build-path directory (format "job-~a.log" n))))))
  ;; spawn! : request? -> void?
  ;;   Reserve one pending job while a new worker loads its compiler.
  (define (spawn! job)
    (define index (length workers))
    (define log (open-output-file (build-path directory (format "worker-~a.log" index)) #:exists 'replace))
    (define wrapper (current-module-worker-wrapper))
    (define spawned (current-inexact-milliseconds))
    (define-values (process output input _err)
      (parameterize ([current-custodian owner] [current-subprocess-custodian-mode 'kill])
        (apply subprocess #f #f log 'new (find-system-path 'exec-file)
               (append '("-y") (if (null? wrapper) '() (list (car wrapper)))
                       (list (path->string worker-path)) (if (null? wrapper) '() (cdr wrapper))
                       (list (path->string worker-module) (symbol->string worker-export)
                             (path->string (build-path directory (format "host-~a" index))))))))
    (set! workers (append workers (list (slot process input output log spawned '() 'starting job)))))
  ;; dispatch! : -> void?
  ;;   Resume ready requests first; a blocked worker may run a dependency job.
  (define (dispatch!)
    (for ([w (in-list workers)] #:unless (slot-active w))
      (define n
        (for/first ([n (in-list (slot-jobs w))]
                    #:when (let ([reply (hash-ref waiting n #f)]) (and reply (cdr reply)))) n))
      (when n
        (define reply (hash-ref waiting n))
        (define path (build-path directory (format "reply-~a-~a.fasl" n (car reply))))
        (write-worker-value path (cdr reply))
        (hash-remove! waiting n)
        (set-slot-active! w n)
        (send! w (list 'reply n (car reply) (path->string path)))))
    (let loop ()
      (when (pair? pending)
        (define empty (findf (lambda (w) (and (not (slot-active w)) (null? (slot-jobs w)))) workers))
        (define blocked (findf (lambda (w) (not (slot-active w)))
                               (sort workers < #:key (lambda (w) (length (slot-jobs w))))))
        (define job (car pending))
        (cond
          [empty (set! pending (cdr pending)) (start! empty job) (loop)]
          [(< (length workers) count) (set! pending (cdr pending)) (spawn! job) (loop)]
          [blocked (set! pending (cdr pending)) (start! blocked job) (loop)]))))
  ;; submit : hash? procedure? -> any
  ;;   Queue one source family and suspend its coordinator continuation.
  (define (submit data handler)
    (unless directory
      (set! directory (directory-thunk)) (make-directory* directory)
      (set! started (current-inexact-milliseconds)))
    (define n next-number)
    (set! next-number (add1 next-number))
    (define completion (make-build-task (hash-ref data 'module)))
    (define job (request n data handler (current-parameterization) completion))
    (hash-set! requests n job)
    (set! pending (append pending (list job)))
    (dispatch!)
    (await-build-task completion))
  ;; receive! : slot? any/c -> void?
  ;;   Update worker state and schedule dependency callbacks on the coordinator.
  (define (receive! w message)
    (match message
      ['ready
       (set! startup (+ startup (- (current-inexact-milliseconds) (slot-spawned w))))
       (define job (slot-reserved w))
       (set-slot-reserved! w #f)
       (start! w job)]
      [(list (and kind (or 'started 'resumed)) n time)
       (unless (equal? (slot-active w) n) (error 'expansion-workers "unexpected active job: ~s" message))
       (set! active (add1 active)) (set! peak (max peak active))
       (observe! (if (eq? kind 'started) "start" "resume") w n time)]
      [(list 'request n q path time)
       (unless (equal? (slot-active w) n)
         (error 'expansion-workers "unexpected dependency request: ~s; active ~s; jobs ~s"
                message (slot-active w) (slot-jobs w)))
       (set! active (sub1 active)) (set-slot-active! w #f)
       (observe! "suspend" w n time)
       (hash-set! waiting n (cons q #f))
       (define job (hash-ref requests n))
       (define arguments (read-worker-value path))
       (start-build-task (list 'request n q)
         (lambda ()
           (define answer
             (with-handlers ([exn:fail? (lambda (e) (hasheq 'ok? #f 'message (exn-message e)))])
               (call-with-parameterization (request-parameters job)
                 (lambda ()
                   (hasheq 'ok? #t 'value (apply (request-handler job) arguments))))))
           (hash-set! waiting n (cons q answer))))]
      [(list 'done n path time)
       (unless (and (equal? (slot-active w) n) (member n (slot-jobs w)))
         (error 'expansion-workers "unexpected completed job: ~s" message))
       (set! active (sub1 active)) (set-slot-active! w #f)
       (set-slot-jobs! w (remove n (slot-jobs w)))
       (observe! "finish" w n time)
       (define result (read-worker-value path))
       (define job (hash-ref requests n))
       (complete-build-task! (request-completion job)
         (if (hash-ref result 'ok?) (list 'values (hash-ref result 'value))
             (list 'error (exn:fail
                           (format "expansion of ~a: ~a\n  worker log: ~a"
                                   (hash-ref (request-data job) 'module) (hash-ref result 'message)
                                   (hash-ref result 'log))
                           (current-continuation-marks)))))]
      [_ (error 'expansion-workers "worker exited or sent invalid data: ~s\n  worker log: ~a"
                message (object-name (slot-log w)))]))
  ;; poll! : boolean? -> void?
  ;;   Service external completions after each cooperative graph step.
  (define (poll! block?)
    (dispatch!)
    (define events
      (for/list ([w (in-list workers)])
        (handle-evt (slot-output w)
          (lambda (port)
            (define line (read-line port 'any))
            (cons w (if (eof-object? line) line (call-with-input-string line read)))))))
    (when (and block? (null? events)) (error 'expansion-workers "no worker can finish the pending graph task"))
    (define message (and (pair? events) (apply sync/timeout (if block? #f 0) events)))
    (when message (receive! (car message) (cdr message))))
  (define result
    (dynamic-wind void
      (lambda () (call-with-build-tasks (lambda () (thunk submit)) poll!))
      (lambda ()
        (for ([w (in-list workers)]) (subprocess-kill (slot-process w) #t))
        (for ([w (in-list workers)]) (subprocess-wait (slot-process w)))
        (for ([w (in-list workers)])
          (close-input-port (slot-output w))
          (close-output-port (slot-input w))
          (close-output-port (slot-log w)))
        (custodian-shutdown-all owner))))
  (values result
          (hasheq 'expansionWorkerProcesses (length workers) 'peakExpansionWorkers peak
                  'expansionWorkerStartupMilliseconds startup
                  'expansionPoolMilliseconds (if started (- (current-inexact-milliseconds) started) 0)
                  'expansionWorkerEvents (reverse events))))

(module+ main
  (define args (current-command-line-arguments))
  (define control (current-output-port))
  (define commands (make-async-channel))
  (define owner (make-custodian))
  (define host-cache (string->path (vector-ref args 2)))
  (define next-query 0)
  (define replies (make-hasheqv))
  ;; reply : any/c -> void?
  ;;   Keep compiler output out of the coordinator control channel.
  (define (reply value) (write value control) (newline control) (flush-output control))
  (define watcher
    (thread
     (lambda ()
       (let loop ()
         (define command (read))
         (cond [(eof-object? command) (custodian-shutdown-all owner) (exit 1)]
               [else (async-channel-put commands command) (loop)])))))
  (define emit (dynamic-require (string->path (vector-ref args 0)) (string->symbol (vector-ref args 1))))
  (define base-parameters (current-parameterization))
  ;; run-job : integer? path-string? path-string? path-string? async-channel? -> void?
  ;;   Retain each waiting expansion on its own thread with isolated parameters.
  ;;   Only the coordinator starts/resumes work, so one job is active per process.
  (define (run-job n input output log inbox)
    (reply (list 'started n (current-inexact-milliseconds)))
    (define result
      ;; A macro may raise a value other than exn:fail. Since the job runs on a
      ;; thread, letting that value escape would leave the coordinator waiting
      ;; for a completion from an otherwise live worker process.
      (with-handlers ([(lambda (_) #t)
                       (lambda (e)
                         (hasheq 'ok? #f 'message (if (exn? e) (exn-message e) (format "uncaught exception: ~s" e))
                                 'log log))])
        (call-with-output-file log
          (lambda (out)
            (call-with-parameterization base-parameters
              (lambda ()
                (parameterize ([current-output-port out] [current-error-port out]
                               [current-custodian owner] [current-subprocess-custodian-mode 'kill]
                               [current-compiled-file-roots (cons host-cache (current-compiled-file-roots))])
                  ;; ask : any/c ... -> any
                  ;;   Suspend this exact expansion; never replay its macro work.
                  (define (ask . arguments)
                    (define q next-query)
                    (set! next-query (add1 q))
                    (define path (build-path (path-only (string->path input)) (format "query-~a-~a.fasl" n q)))
                    (write-worker-value path arguments)
                    (reply (list 'request n q (path->string path) (current-inexact-milliseconds)))
                    (define response (async-channel-get inbox))
                    (unless (= (car response) q) (error 'expansion-worker "unexpected dependency reply"))
                    (define answer (read-worker-value (cdr response)))
                    (reply (list 'resumed n (current-inexact-milliseconds)))
                    (unless (hash-ref answer 'ok?) (error 'expansion-dependency "~a" (hash-ref answer 'message)))
                    (hash-ref answer 'value))
                  (hasheq 'ok? #t 'value (emit (read-worker-value input) ask)))))) #:exists 'replace)))
    (write-worker-value output result)
    (hash-remove! replies n)
    (reply (list 'done n output (current-inexact-milliseconds))))
  ;; serve : -> void?
  ;;   Resume any ready job, including an older dependency of a newer waiting job.
  (define (serve)
    (match (async-channel-get commands)
      [(list 'run n input output log)
       (define inbox (make-async-channel))
       (hash-set! replies n inbox)
       (parameterize ([current-custodian owner])
         (thread (lambda () (run-job n input output log inbox))))]
      [(list 'reply n q path) (async-channel-put (hash-ref replies n) (cons q path))]
      [_ (error 'expansion-worker "invalid coordinator command")])
    (serve))
  (reply 'ready)
  (serve))
