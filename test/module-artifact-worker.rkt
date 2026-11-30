#lang racket/base

;; Fresh-process test driver. The guard makes dependency isolation observable:
;; even an attempted read from an earlier build fails, including cached bytecode.
(require racket/file racket/list racket/path racket/string racket/runtime-path)

(define-runtime-path wrapper "module-artifact-worker.rkt")
(define-runtime-path pool "../pkgs/webracket-lib/compiler/module-worker-pool.rkt")
(define-runtime-path expansion-pool "../pkgs/webracket-lib/compiler/expansion-worker-pool.rkt")

(define args (vector->list (current-command-line-arguments)))
(define tool (path->complete-path (car args)))
(define isolation (call-with-input-file (cadr args) read))
(define denied
  (map (lambda (path) (simplify-path (path->complete-path path) #f))
       (if (hash? isolation) (hash-ref isolation 'denied) isolation)))
(define compiled-host
  (for/hash ([row (in-list (if (hash? isolation) (hash-ref isolation 'compiled-host '()) '()))])
    (values (simplify-path (path->complete-path (car row)) #f) (cadr row))))
(define base-load/use-compiled (current-load/use-compiled))
(define tool-arguments (cddr args))
(define test-jobs (getenv "WEBRACKET_TEST_JOBS"))
(define test-backend (getenv "WEBRACKET_TEST_WASM_WORKER_BACKEND"))
(define backend-arguments
  (if (and test-backend (equal? (file-name-from-path tool) (string->path "build-modules.rkt"))
           (not (member "--wasm-worker-backend" tool-arguments)))
      (append (list "--wasm-worker-backend" test-backend) tool-arguments)
      tool-arguments))
(define effective-arguments
  (if (and test-jobs (equal? (file-name-from-path tool) (string->path "build-modules.rkt"))
           (not (member "--jobs" tool-arguments)))
      (append (list "--jobs" test-jobs) backend-arguments)
      backend-arguments))
;; load-without-host-source : path? any/c -> any/c
;;   Use installed host bytecode without even probing an unavailable source's
;;   timestamp. Application dependencies must still come from their artifacts.
(define (load-without-host-source path expected)
  (define file (simplify-path (path->complete-path path) #f))
  (cond [(hash-ref compiled-host file #f)
         => (lambda (bytecode)
              (parameterize ([current-load-relative-directory (path-only file)])
                ((current-load) bytecode expected)))]
        [else (base-load/use-compiled path expected)]))
(define parent (current-security-guard))
(define guard
  (make-security-guard
   parent
   (lambda (who path modes)
     (when (and path (memq 'read modes))
       (define actual (path->string (simplify-path (path->complete-path path) #f)))
       (for ([directory (in-list denied)])
         (define prefix (path->string directory))
         (when (or (equal? actual prefix) (string-prefix? actual (string-append prefix "/")))
           (error 'artifact-isolation "forbidden dependency read by ~a: ~a" who path)))))
   (lambda args (void))))

(parameterize ([current-security-guard guard]
               [current-load/use-compiled load-without-host-source]
               [current-command-line-arguments (list->vector effective-arguments)])
  ;; Child processes need their own guard; the coordinator's security guard is
  ;; not inherited through an OS process boundary.
  ((dynamic-require pool 'current-module-worker-wrapper)
   (list (path->string wrapper) (path->string (path->complete-path (cadr args)))))
  (dynamic-require (if (and (not (member (simplify-path tool) (map simplify-path (list pool expansion-pool))))
                           (hash? isolation) (eq? (hash-ref isolation 'entry 'main) 'body))
                      tool
                      `(submod ,tool main))
                   #f))
