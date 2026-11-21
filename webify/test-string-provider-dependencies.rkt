#lang racket/base

(require rackunit
         racket/file
         racket/runtime-path
         (only-in "../pkgs/webracket-lib/compiler/driver.rkt"
                  webracket/base-file->local-module-graph
                  webracket/base-reports->module-graph
                  webracket/base-local-module-graph-registry
                  current-provider-cache-dir)
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-runtime-cache-dir current-split-runtime?)
         "test-module-support.rkt")

(define-runtime-path local-root "../local")
(define-runtime-path test-root "../test")

;; call-with-string-dependency-cache : boolean? (-> any/c) -> any/c
;;   Isolate cold/warm provider discovery checks for each runtime mode.
(define (call-with-string-dependency-cache split? thunk)
  (make-directory* local-root)
  (define cache (make-temporary-file "string-dependencies-~a" 'directory local-root))
  (dynamic-wind
    void
    (lambda ()
      (parameterize ([current-provider-cache-dir (build-path cache "providers")]
                     [current-runtime-cache-dir (build-path cache "runtime")]
                     [current-split-runtime? split?])
        (call-with-webracket-collection-path thunk)))
    (lambda () (delete-directory/files cache))))

(for ([split? (in-list '(#f #t))])
  (for ([fixture (in-list '(("repro-module-string-no-regexp-selective.rkt" #f)
                           ("repro-module-string-no-regexp-all.rkt" #f)
                           ("repro-module-string-trim-value.rkt" #t)))])
    (test-case (format "string provider demand: ~a split=~a" (car fixture) split?)
      (call-with-string-dependency-cache
       split?
       (lambda ()
         (for ([build (in-list '(cold warm))])
           (define graph
             (webracket/base-file->local-module-graph (build-path test-root (car fixture))))
           (define names
             (webify-module-registry-names (webracket/base-local-module-graph-registry graph)))
           (define regexp? (and (memq 'regexp names) #t))
           (check-equal? regexp? (cadr fixture) (format "~a build: ~s" build names))
           (printf "string-dependencies: ~a split=~a ~a regexp=~a\n"
                   (car fixture) split? build regexp?))))))
  (test-case (format "unused direct trim import is sliced split=~a" split?)
    (call-with-string-dependency-cache
     split?
     (lambda ()
       (define report
         (webify-compile-module-report
          '(module unused-direct-trim racket/base
             (require (only-in webracket/private/string-trim-public string-trim))
             (provide answer)
             (define answer 42))))
       (define graph
         (webracket/base-reports->module-graph 'unused-direct-trim (list report)))
       (check-false
        (memq 'regexp
              (webify-module-registry-names (webracket/base-local-module-graph-registry graph)))))))
  (test-case (format "explicit regexp demand remains available split=~a" split?)
    (call-with-string-dependency-cache
     split?
     (lambda ()
       (define report
         (webify-compile-module-report
          '(module explicit-regexp racket/base
             (provide answer)
             (define answer (regexp-match? #rx"x" "x")))))
       (define graph
         (webracket/base-reports->module-graph 'explicit-regexp (list report)))
       (check-not-false
        (memq 'regexp
              (webify-module-registry-names (webracket/base-local-module-graph-registry graph))))))))
