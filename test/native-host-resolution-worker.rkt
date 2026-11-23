#lang racket

;; Run under module-artifact-worker's source/cache guard in a fresh process.
(require json
         "../pkgs/webracket-lib/compiler/expansion-artifact.rkt"
         "../pkgs/webracket-lib/compiler/module-artifact.rkt"
         (only-in "../pkgs/webracket-lib/compiler/driver.rkt" provider-report->cache-datum))

(define config (call-with-input-file (vector-ref (current-command-line-arguments) 0) read))
(define interfaces (hash-ref config 'interfaces))
(define-values (report descriptor metrics)
  (case (hash-ref config 'operation)
    [(expand)
     (define source (hash-ref config 'source))
     (define id (hash-ref config 'id))
     (compile-expansion-artifact source id (hash-ref config 'dest) interfaces (hasheq) (hasheq id source))]
    [(recover)
     (recover-expansion-artifact (hash-ref config 'interface) interfaces #:cache-directory (hash-ref config 'dest))]
    [else (error 'native-host-resolution-worker "unknown operation")]))
(write-json (hash-set metrics 'reportHash (artifact-digest (provider-report->cache-datum report))))
(newline)
