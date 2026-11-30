#lang racket
(require rackunit racket/runtime-path
         "../pkgs/webracket-lib/compiler/module-worker-pool.rkt")
(define-runtime-path repo "..")
(define-runtime-path probe-path "thread-worker-probe.rkt")
(define work (make-temporary-file "thread-pool-~a" 'directory (build-path repo "local")))

;; job : integer? integer? (or/c path? #f) [symbol?] -> hash?
;;   Retain an uninterned binding identity and an optional overlap barrier.
(define (job index count barrier [mode 'ok]) ; Default: normal completion.
  (define binding (string->uninterned-symbol "generated-binding"))
  (hasheq 'module (format "fixture/~a" index) 'index index 'count count 'barrier barrier
          'identity (list binding binding (hasheq binding binding)) 'mode mode))

;; run : list? integer? path? -> (values list? hash?)
;;   Exercise the public backend selector, including a single parallel worker.
(define (run jobs count directory)
  (run-module-worker-pool jobs count directory #:backend 'threads
    #:emit (lambda (_) (error 'test "shared emitter must not run"))
    #:worker-module probe-path #:worker-export 'probe))

;; alive? : integer? -> boolean?
;;   Check an assembler-like child's existence without sending a signal.
(define (alive? pid)
  (parameterize ([current-output-port (open-output-string)] [current-error-port (open-output-string)])
    (zero? (system*/exit-code "/bin/kill" "-0" (number->string pid)))))

(for ([count '(1 2 4 8)])
  (test-case (format "~a threads overlap, isolate imported state, preserve identity, and shut down" count)
    (define directory (build-path work (format "pool-~a" count)))
    (define barrier (build-path directory "barrier"))
    (make-directory* barrier)
    (define jobs (for/list ([i (in-range (+ count 3))]) (job i count barrier)))
    (define-values (results stats) (run jobs count directory))
    (check-equal? (map (lambda (r) (hash-ref r 'index)) results) (range (+ count 3)))
    (check-equal? (hash-ref stats 'peakWorkers) count)
    (check-equal? (hash-ref stats 'workerThreads) count)
    (check-equal? (hash-ref stats 'workerProcesses) 0)
    (check-equal? (map (lambda (r) (hash-ref r 'call)) (take results count)) (make-list count 1))
    (check-equal? (length (remove-duplicates (map (lambda (r) (hash-ref r 'thread)) results))) count)
    (for ([r (in-list results)] [j (in-list jobs)] [i (in-naturals)])
      (check-true (thread-dead? (hash-ref r 'thread)))
      (check-eq? (hash-ref r 'identity) (hash-ref j 'identity))
      (check-equal? (file->string (build-path directory (format "job-~a.log" i))) (format "~a\n" i)))))

(test-case "empty thread pool starts nothing and creates no directory"
  (define directory (build-path work "empty"))
  (define-values (results stats) (run '() 8 directory))
  (check-equal? results '())
  (for ([key '(workerProcesses workerThreads peakWorkers workerStartupMilliseconds workerStartupWallMilliseconds workerPoolMilliseconds)])
    (check-equal? (hash-ref stats key) 0))
  (check-false (directory-exists? directory)))

(for* ([attempt (in-range 8)] [mode '(fail raise exit die)])
  (test-case (format "~a attempt ~a reports failure and cleans worker children" mode attempt)
    (define directory (build-path work (format "~a-~a" mode attempt)))
    (make-directory* directory)
    (define child (build-path directory "child.pid"))
    (check-exn (case mode [(fail) #rx"intentional thread failure"] [(raise) #rx"non-exception-failure"]
                         [(exit) #rx"worker requested exit: 77"] [else #rx"terminated unexpectedly"])
      (lambda () (run (list (hash-set (job 0 2 directory mode) 'child child)
                           (job 1 2 directory 'block)) 2 directory)))
    (check-true (file-exists? child))
    (define pid (call-with-input-file child read))
    (let wait ([n 100]) (when (and (alive? pid) (positive? n)) (sleep 0.01) (wait (sub1 n))))
    (check-false (alive? pid))))

(test-case "coordinator cancellation shuts down active thread jobs"
  (define directory (build-path work "cancel"))
  (define starts 0)
  (parameterize ([current-module-worker-observer
                  (lambda (event)
                    (when (equal? (hash-ref event 'kind) "start")
                      (set! starts (add1 starts))
                      (when (= starts 2) (break-thread (current-thread)))))])
    (check-exn exn:break?
      (lambda () (run (list (job 0 2 #f 'block) (job 1 2 #f 'block)) 2 directory))))
  ;; A fresh invocation must remain usable after cancellation.
  (define-values (results stats) (run (list (job 0 1 #f)) 1 (build-path work "retry")))
  (check-equal? (hash-ref (car results) 'call) 1))

(test-case "threads inherit the source-free security guard"
  (define forbidden (build-path work "unavailable.rkt"))
  (display-to-file "must not be read" forbidden)
  (define guard
    (make-security-guard (current-security-guard)
      (lambda (who path modes)
        (when (and path (equal? path forbidden) (memq 'read modes)) (error 'test "forbidden dependency read")))
      (lambda args (void))))
  (parameterize ([current-security-guard guard])
    (check-exn #rx"forbidden dependency read"
      (lambda () (run (list (hash-set (job 0 1 #f 'read) 'forbidden forbidden)) 2 (build-path work "guarded"))))))

(test-case "unknown worker backend is rejected even with no jobs"
  (check-exn exn:fail:contract?
    (lambda () (run-module-worker-pool '() 2 work #:emit values #:backend 'unknown))))

(printf "Thread pool evidence: ~a\n" work)
