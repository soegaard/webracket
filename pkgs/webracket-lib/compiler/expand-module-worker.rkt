#lang racket

(provide expand-module-worker)
(require "cli-lib.rkt" "compile-module.rkt" "expansion-artifact.rkt"
         (only-in "driver.rkt" provider-report->cache-datum))

;; expand-module-worker : hash? procedure? -> hash?
;;   Produce one complete expansion family using coordinator-owned dependencies.
(define (expand-module-worker job request)
  (define directory (string->path (hash-ref job 'directory)))
  (define cfg
    (struct-copy webracket-compile-config (datum->compile-config (hash-ref job 'config))
                 [provider-cache-dir (path->string (build-path directory ".provider-cache"))]))
  (define family '())
  (define inputs (make-hash))
  (define started (current-inexact-milliseconds))
  (define waiting 0)
  ;; ask : any/c ... -> any
  ;;   Exclude dependency suspension from the source family's elapsed work.
  (define (ask . arguments)
    (define before (current-inexact-milliseconds))
    (define result (apply request arguments))
    (set! waiting (+ waiting (- (current-inexact-milliseconds) before)))
    result)
  (define-values (_report _descriptor result)
    (parameterize ([current-expansion-host-digests inputs]
                   [current-logger (make-logger 'expansion (current-logger))]
                   [current-compile-target-machine (system-type 'target-machine)])
      (call-with-artifact-config cfg
        (lambda ()
          (compile-expansion-artifact
           (string->path (hash-ref job 'source)) (hash-ref job 'id) directory
           '() (hasheq) (hash-ref job 'aliases) #:cache? #f
           #:discover (lambda (spec owner host-only?) (ask 'discover spec owner host-only?))
           #:lookup (lambda (spec owner) (ask 'lookup spec owner))
           #:prefetch (lambda (specs owner) (ask 'prefetch specs owner))
           #:family
           (lambda (rows)
             (set! family
                   (for/list ([row (in-list rows)])
                     (list (provider-report->cache-datum (car row)) (cadr row) (caddr row))))))))))
  (hasheq 'result result 'family family 'inputs (hash->list inputs)
          'exclusiveMilliseconds (- (current-inexact-milliseconds) started waiting)))
