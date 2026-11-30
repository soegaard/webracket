#lang racket
(require rackunit racket/runtime-path
         "../pkgs/webracket-lib/compiler/build-task.rkt"
         "../pkgs/webracket-lib/compiler/expansion-worker-pool.rkt"
         "../pkgs/webracket-lib/compiler/module-worker-pool.rkt")
(define-runtime-path repo "..")
(define-runtime-path probe "parallel-expansion-probe.rkt")
(define work (make-temporary-file "expansion-pool-~a" 'directory (build-path repo "local")))

;; job : symbol? [list?] -> hash?
;;   Preserve a generated binding and count entry into each worker operation.
(define (job name [queries '()]) ; Default: no dependency requests.
  (define generated (string->uninterned-symbol "generated-binding"))
  (hasheq 'module (symbol->string name) 'index 0 'queries queries
          'identity (list generated generated (hasheq generated generated))
          'effects (build-path work (format "~a.effects" name))))

;; run : integer? string? procedure? -> (values any hash?)
;;   Give a broken scheduler a deadline, including while all jobs are suspended.
(define (run count label body)
  (define owner (current-thread))
  (define timeout (thread (lambda () (sleep 10) (break-thread owner))))
  (dynamic-wind void
    (lambda ()
      (call-with-expansion-workers count (lambda () (build-path work label)) body
                                   #:worker-module probe #:worker-export 'expansion-probe))
    (lambda () (kill-thread timeout))))

;; alive? : integer? -> boolean?
;;   Check cleanup without sending a signal to the process.
(define (alive? pid)
  (parameterize ([current-output-port (open-output-string)] [current-error-port (open-output-string)])
    (zero? (system*/exit-code "/bin/kill" "-0" (number->string pid)))))

(for ([count '(1 2 4)])
  (test-case (format "~a expansion workers overlap, stay bounded, and reuse processes" count)
    (define barrier (build-path work (format "barrier-~a" count)))
    (make-directory* barrier)
    (define-values (results stats)
      (run count (format "overlap-~a" count)
        (lambda (submit)
          (define tasks
            (for/list ([i (in-range 7)])
              (start-build-task i
                (lambda ()
                  (submit (hash-set* (job (string->symbol (format "overlap-~a-~a" count i)))
                                     'index i 'barrier barrier 'count count)
                          (lambda _ (error 'test "unexpected dependency request")))))))
          (map await-build-task tasks))))
    (check-equal? (map (lambda (r) (hash-ref r 'index)) results) (range 7))
    (check-equal? (hash-ref stats 'peakExpansionWorkers) count)
    (check-equal? (hash-ref stats 'expansionWorkerProcesses) count)
    (for ([pid (remove-duplicates (map (lambda (e) (hash-ref e 'worker)) (hash-ref stats 'expansionWorkerEvents)))])
      (check-false (alive? pid)))))

(test-case "blocked workers can resume an older job that a newer job depends on"
  ;; With one process, a waits for b, then c starts and waits for a. A stack-only
  ;; scheduler deadlocks after b completes, despite this graph being acyclic.
  (define tasks (make-hasheq))
  (define dependencies (hasheq 'a '((b)) 'b '() 'c '((a))))
  (define-values (result stats)
    (run 1 "resume-older"
      (lambda (submit)
        ;; ensure : symbol? -> build-task?
        ;;   Share each node while discovering its dependency lazily.
        (define (ensure name)
          (hash-ref! tasks name
            (lambda ()
              (start-build-task name
                (lambda ()
                  (submit (job name (hash-ref dependencies name))
                          (lambda (dependency) (await-build-task (ensure dependency)))))))))
        (define a (ensure 'a))
        (define c (ensure 'c))
        (list (await-build-task a) (await-build-task c)))))
  (check-equal? (map (lambda (r) (hash-ref r 'module)) result) '("a" "c"))
  (check-equal? (hash-ref stats 'peakExpansionWorkers) 1)
  (for ([name '(a b c)])
    (check-equal? (file->string (build-path work (format "~a.effects" name))) "entered\n")))

(test-case "all slots can wait for one coalesced diamond dependency without replay"
  (define shared #f)
  (define barrier (build-path work "diamond-barrier"))
  (make-directory* barrier)
  (define-values (results stats)
    (run 4 "diamond"
      (lambda (submit)
        ;; dependency : symbol? -> hash?
        ;;   Let all waiting consumers observe one worker completion.
        (define (dependency name)
          (unless shared
            (set! shared (start-build-task name (lambda () (submit (job name) void)))))
          (await-build-task shared))
        (define tasks
          (for/list ([i (in-range 4)])
            (start-build-task i
              (lambda ()
                (submit (hash-set* (job (string->symbol (format "diamond-~a" i)) '((shared)))
                                   'index i 'count 4 'barrier barrier)
                        dependency)))))
        (map await-build-task tasks))))
  (check-equal? (length results) 4)
  (check-equal? (hash-ref stats 'expansionWorkerProcesses) 4)
  (for ([r (in-list results)])
    (check-equal? (hash-ref (car (hash-ref r 'answers)) 'module) "shared"))
  (for ([name '(diamond-0 diamond-1 diamond-2 diamond-3 shared)])
    (check-equal? (file->string (build-path work (format "~a.effects" name))) "entered\n")))

(test-case "no work creates no process or scratch directory"
  (define-values (result stats) (run 4 "no-op" (lambda (_) 42)))
  (check-equal? result 42)
  (check-equal? (hash-ref stats 'expansionWorkerProcesses) 0)
  (check-equal? (hash-ref stats 'expansionPoolMilliseconds) 0)
  (check-false (directory-exists? (build-path work "no-op"))))

(for ([mode '(fail crash)])
  (test-case (format "~a stops expansion workers and their child processes" mode)
    (define barrier (build-path work (format "~a-barrier" mode)))
    (make-directory* barrier)
    (define child (build-path barrier "child.pid"))
    (define pids '())
    (parameterize ([current-module-worker-observer (lambda (e) (set! pids (cons (hash-ref e 'worker) pids)))])
      (check-exn exn:fail?
        (lambda ()
          (run 2 (symbol->string mode)
            (lambda (submit)
              (define tasks
                (for/list ([i '(0 1)])
                  (start-build-task i
                    (lambda ()
                      (submit (hash-set* (job (string->symbol (format "~a-~a" mode i)))
                                         'index i 'barrier barrier 'count 2
                                         'mode (if (zero? i) mode 'block)
                                         'child (and (zero? i) child)) void)))))
              (map await-build-task tasks))))))
    (check-true (file-exists? child))
    (for ([pid (remove-duplicates (cons (call-with-input-file child read) pids))])
      (let wait ([attempts 100])
        (when (and (alive? pid) (positive? attempts)) (sleep 0.01) (wait (sub1 attempts))))
      (check-false (alive? pid)))))

(test-case "dependency callback errors identify the requesting module"
  (check-exn #rx"expansion of callback.*intentional callback failure"
    (lambda ()
      (run 2 "callback-error"
        (lambda (submit)
          (submit (job 'callback '((missing)))
                  (lambda (_) (error 'test "intentional callback failure"))))))))

(for ([mode '(raise-value break)])
  (test-case (format "a worker job's ~a becomes a reported failure instead of a hung process" mode)
    (check-exn #rx"expansion of unusual-exception"
      (lambda ()
        (run 2 (symbol->string mode)
          (lambda (submit) (submit (hash-set (job 'unusual-exception) 'mode mode) void)))))))

(test-case "cancellation cleans running and waiting expansion processes"
  (define pids '())
  (parameterize ([current-module-worker-observer
                  (lambda (e)
                    (set! pids (cons (hash-ref e 'worker) pids))
                    (when (= (length pids) 2) (break-thread (current-thread))))])
    (check-exn exn:break?
      (lambda ()
        (run 2 "cancel"
          (lambda (submit)
            (define tasks
              (for/list ([name '(cancel-a cancel-b)])
                (start-build-task name (lambda () (submit (hash-set (job name) 'mode 'block) void)))))
            (map await-build-task tasks))))))
  (for ([pid (remove-duplicates pids)]) (check-false (alive? pid))))

(test-case "expansion workers inherit the source-free test's denied paths"
  (define forbidden (build-path work "unavailable.rkt"))
  (display-to-file "must not be read" forbidden)
  (define guard (build-path work "isolation.rktd"))
  (display-to-file (format "~s" (hasheq 'entry 'body 'denied (list (path->string forbidden)))) guard)
  (parameterize ([current-module-worker-wrapper
                  (list (path->string (build-path repo "test/module-artifact-worker.rkt")) (path->string guard))])
    (check-exn #rx"forbidden dependency read"
      (lambda ()
        (run 2 "source-guard"
          (lambda (submit)
            (submit (hash-set* (job 'guarded) 'mode 'read 'forbidden forbidden) void)))))))

(test-case "invalid expansion worker counts are rejected"
  (for ([n '(0 -1 1.5 #f)])
    (check-exn exn:fail:contract? (lambda () (run n "invalid" void)))))

(printf "Expansion pool evidence: ~a\n" work)
