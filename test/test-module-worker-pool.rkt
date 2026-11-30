#lang racket
(require rackunit racket/runtime-path
         "parallel-worker-probe.rkt"
         "../pkgs/webracket-lib/compiler/module-worker-pool.rkt")
(define-runtime-path repo "..")
(define-runtime-path probe-path "parallel-worker-probe.rkt")
(define work (make-temporary-file "worker-pool-~a" 'directory (build-path repo "local")))

;; job : integer? integer? path? [symbol?] -> hash?
;;   Put shared generated identities and a deterministic barrier in one request.
(define (job index count barrier [mode 'ok]) ; Default: successful completion.
  (define generated (string->uninterned-symbol "generated-binding"))
  (hasheq 'module (format "fixture/~a" index) 'index index 'count count 'barrier barrier
          'identity (list generated generated (hasheq generated generated)) 'mode mode))

;; alive? : integer? -> boolean?
;;   Probe process existence without sending a signal.
(define (alive? pid)
  (parameterize ([current-output-port (open-output-string)] [current-error-port (open-output-string)])
    (zero? (system*/exit-code "/bin/kill" "-0" (number->string pid)))))

(for ([count '(1 2 4)])
  (test-case (format "~a workers overlap, remain bounded, reuse processes, and preserve identity" count)
    (define barrier (build-path work (format "barrier-~a" count)))
    (make-directory* barrier)
    (define jobs (for/list ([i (in-range 7)]) (job i count barrier)))
    (define-values (results stats)
      (run-module-worker-pool jobs count (build-path work (format "pool-~a" count))
                              #:emit probe #:worker-module probe-path #:worker-export 'probe))
    (check-equal? (map (lambda (r) (hash-ref r 'index)) results) (range 7))
    (check-equal? (hash-ref stats 'peakWorkers) count)
    (check-equal? (hash-ref stats 'workerProcesses) (if (= count 1) 0 count))
    (define events (hash-ref stats 'workerEvents))
    (check-equal? (length (filter (lambda (e) (equal? (hash-ref e 'kind) "start")) events)) 7)
    (for ([pid (remove-duplicates (map (lambda (e) (hash-ref e 'worker)) events))] #:unless (zero? pid))
      (check-false (alive? pid)))))

(test-case "no work creates no worker or scratch directory"
  (define directory (build-path work "no-op"))
  (define-values (result stats) (run-module-worker-pool '() 4 directory #:emit probe))
  (check-equal? result '())
  (check-equal? (hash-ref stats 'workerProcesses) 0)
  (check-equal? (hash-ref stats 'workerPoolMilliseconds) 0)
  (check-false (directory-exists? directory)))

(for ([mode '(fail crash)])
  (test-case (format "~a terminates workers and their assembler-like children" mode)
    (define barrier (build-path work (symbol->string mode)))
    (make-directory* barrier)
    (define child (build-path barrier "child.pid"))
    (define pids '())
    (parameterize ([current-module-worker-observer
                    (lambda (e) (set! pids (cons (hash-ref e 'worker) pids)))])
      (check-exn exn:fail?
        (lambda ()
          (run-module-worker-pool (list (hash-set (job 0 2 barrier mode) 'child child)
                                       (job 1 2 barrier 'block))
                                  2 (build-path barrier "pool") #:emit probe
                                  #:worker-module probe-path #:worker-export 'probe))))
    (check-true (file-exists? child))
    (for ([pid (remove-duplicates (cons (call-with-input-file child read) pids))])
      (let wait ([attempts 100])
        (when (and (alive? pid) (positive? attempts)) (sleep 0.01) (wait (sub1 attempts))))
      (check-false (alive? pid)))))

(test-case "cancellation cleans a running pool"
  (define barrier (build-path work "cancel"))
  (make-directory* barrier)
  (define pids '())
  (parameterize ([current-module-worker-observer
                  (lambda (e)
                    (set! pids (cons (hash-ref e 'worker) pids))
                    (when (= (length pids) 2) (break-thread (current-thread))))])
    (check-exn exn:break?
      (lambda ()
        (run-module-worker-pool (list (job 0 2 barrier 'block) (job 1 2 barrier 'block))
                                2 (build-path barrier "pool") #:emit probe
                                #:worker-module probe-path #:worker-export 'probe))))
  (for ([pid (remove-duplicates pids)]) (check-false (alive? pid))))

(test-case "invalid worker counts are rejected"
  (for ([n '(0 -1 1.5 #f)])
    (check-exn exn:fail:contract? (lambda () (run-module-worker-pool '() n work #:emit probe)))))

(test-case "a worker inherits the source-free test's denied paths"
  (define forbidden (build-path work "unavailable.rkt"))
  (display-to-file "must not be read" forbidden)
  (define guard (build-path work "isolation.rktd"))
  (display-to-file (format "~s" (hasheq 'entry 'body 'denied (list (path->string forbidden)))) guard)
  (parameterize ([current-module-worker-wrapper
                  (list (path->string (build-path repo "test/module-artifact-worker.rkt"))
                        (path->string guard))])
    (check-exn #rx"forbidden dependency read"
      (lambda ()
        (run-module-worker-pool
          (list (hash-set (job 0 1 #f 'read) 'forbidden forbidden))
          2 (build-path work "guarded-pool") #:emit probe
          #:worker-module probe-path #:worker-export 'probe)))))

(printf "Worker pool evidence: ~a\n" work)
