#lang racket/base

(require rackunit
         racket/file
         racket/list
         racket/port
         racket/runtime-path
         (only-in "../pkgs/webracket-lib/compiler/driver.rkt"
                  webracket/base-file->local-module-graph
                  webracket/base-reports->module-graph
                  webracket/base-local-module-graph-registry
                  current-provider-cache-dir)
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-provider-owned-primitive-aliases
                  current-runtime-cache-dir current-split-runtime?)
         (only-in "../test/no-stdlib-result-tree-support.rkt" check-result-tree-output)
         "test-module-support.rkt")

(define-runtime-path local-root "../local")
(define-runtime-path test-root "../test")

;; call-with-printing-cache : boolean? (path? -> any/c) -> any/c
;;   Isolate provider and runtime caches for cold/warm printing checks.
(define (call-with-printing-cache split? proc)
  (make-directory* local-root)
  (define cache (make-temporary-file "regexp-printing-~a" 'directory local-root))
  (dynamic-wind
    void
    (lambda ()
      (parameterize ([current-provider-cache-dir (build-path cache "providers")]
                     [current-runtime-cache-dir (build-path cache "runtime")]
                     [current-split-runtime? split?])
        (call-with-webracket-collection-path (lambda () (proc cache)))))
    (lambda () (delete-directory/files cache))))

(for ([split? (in-list '(#f #t))])
  (for ([fixture (in-list '("repro-module-byte-regexp-error.rkt"
                           "repro-module-byte-regexp-trim-error.rkt"))])
    (test-case (format "regexp imports its printer: ~a split=~a" fixture split?)
      (call-with-printing-cache
       split?
       (lambda (_cache)
         (for ([build (in-list '(cold warm))])
           (define graph
             (webracket/base-file->local-module-graph (build-path test-root fixture)))
           (define registry (webracket/base-local-module-graph-registry graph))
           (define regexp-entry (webify-module-registry-ref registry 'regexp))
           (define write-import (assq 'write (webify-module-registry-entry-imports regexp-entry)))
           (check-not-false write-import)
           (when write-import
             (define printer (cadr write-import))
             (check-not-false (memq printer '(io/print racket-src/io/print/main-web)))
             (define plan (webify-module-registry-plan registry '(regexp)))
             (check-true (< (index-of plan printer) (index-of plan 'regexp)))
             (check-not-false
              (memq (caddr write-import)
                    (webify-module-registry-entry-exports
                     (webify-module-registry-ref registry printer)))))
           (printf "regexp-printing: ~a split=~a ~a import=~s\n"
                   fixture split? build write-import))))))
  (test-case (format "printing alone does not demand regexp split=~a" split?)
    (call-with-printing-cache
     split?
     (lambda (_cache)
       (parameterize ([current-provider-owned-primitive-aliases '(write)])
         (define report
           (webify-compile-module-report
            '(module print-only racket/base
               (provide answer)
               (define out (open-output-string))
               (write 'plain out)
               (define answer (get-output-string out)))))
         (define graph (webracket/base-reports->module-graph 'print-only (list report)))
         (define names
           (webify-module-registry-names (webracket/base-local-module-graph-registry graph)))
         (check-false (memq 'regexp names))
         (check-not-false (memq 'io/print names))))))
  (test-case (format "single-file regexp printing results split=~a" split?)
    (call-with-printing-cache
     split?
     (lambda (cache)
       (define forms
         (call-with-input-file (build-path test-root "test-regexp-printing.rkt")
           (lambda (in) (port->list read in))))
       (define source (build-path cache "regexp-printing-script.rkt"))
       (write-datum-program! source
                             `(begin ,@(drop-right forms 1) (format "~s" ,(last forms))))
       (for ([build (in-list '(cold warm))])
         (define-values (status output)
           (run-webracket
            (list "--no-stdlib" "--no-io-format-provider"
                  "--no-expander-read-provider" "--no-expander-read-syntax-provider"
                  (if split? "--split-runtime" "--no-split-runtime")
                  "--provider-cache-dir" (path->string (build-path cache "providers"))
                  "--runtime-provider-cache-dir" (path->string (build-path cache "runtime"))
                  "--dest" (path->string cache) "-r" (path->string source))
            webracket-repo-root #:timeout-seconds 240 #:memory-mb 4096))
         (check-equal? status 0 output)
         (when (zero? status)
           (check-result-tree-output (format "regexp printing split=~a ~a" split? build) output)))))))

(module+ main (void))
