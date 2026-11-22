#lang racket/base

(require rackunit
         racket/file
         racket/list
         racket/promise
         racket/runtime-path
         "../pkgs/webracket-lib/compiler/webify/module-extractor.rkt"
         "../pkgs/webracket-lib/compiler/webify/module-protocol.rkt"
         "../pkgs/webracket-lib/compiler/webify/provider-cache.rkt"
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-runtime-cache-dir)
         (only-in "../pkgs/webracket-lib/compiler/driver.rkt"
                  compile-webracket/base-module-file-report
                  cached-installed-provider-report
                  collection-paths-fingerprint
                  discovered-provider-graph-fingerprint
                  module-bridge-result-fingerprint
                  provider-module-source-fingerprint
                  provider-report-cache-directory
                  provider-report-extractor-fingerprint
                  provider-report->cache-datum))

(define-runtime-path direct-fixture "../test/repro-data-queue-direct.rkt")
(define-runtime-path value-fixture "../test/repro-data-queue-first-class.rkt")
(define normal-provider (delay (webify-module-path->report 'data/queue)))
(define erased-provider
  (delay
    (define namespace (make-webify-contract-erasing-namespace))
    (parameterize ([current-namespace namespace]
                   [current-module-name-resolver
                    (make-webify-contract-erasing-module-name-resolver)])
      (webify-module-path->report 'data/queue #:namespace namespace))))

;; export-names : webify-module-report? -> (listof string?)
;;   Compare generated exports by spelling across extraction and cache reloads.
(define (export-names report)
  (map symbol->string (webify-module-report-phase0-exports report)))

(for ([fixture (in-list (list direct-fixture value-fixture))]
      [label (in-list '("direct call" "first-class value"))])
  (test-case (string-append "data/queue preserves the contract helper used by a " label)
    (define importer (compile-webracket/base-module-file-report fixture))
    (define demands
      (webify-module-report-import-export-demands
       importer (list (force normal-provider))
       #:module-protocol-dependency webify-module-protocol-dependency))
    (define queue-demands
      (filter (lambda (demand)
                (eq? (webify-module-export-demand-module demand) 'data/queue))
              demands))
    (check-equal? (length queue-demands) 1)
    (define demanded-names
      (map symbol->string (webify-module-export-demand-exports (car queue-demands))))
    ;; Both fixtures need a generated export that contract erasure removes.
    ;; Discover its name from actual imports, without assuming generated suffixes.
    (define erased-names (export-names (force erased-provider)))
    (define missing
      (filter (lambda (name) (not (member name erased-names))) demanded-names))
    (check-equal? (length missing) 1)
    (check-not-false (member (car missing) (export-names (force normal-provider))))))

(test-case "the old installed-provider cache cannot restore erased queue exports"
  (define work (make-temporary-file "queue-provider-cache-~a" 'directory))
  (dynamic-wind
    void
    (lambda ()
      (parameterize ([current-runtime-cache-dir work]
                     [current-provider-cache-force? #f])
        (define cache-path
          (build-path (provider-report-cache-directory)
                      (string-append (provider-cache-symbol-segment 'data/queue) ".rktd")))
        ;; Recreate the version-10 entry written by the failing compiler.
        (write-provider-cache!
         cache-path
         `(installed-provider-report-cache
           10 data/queue ,(version) ,(collection-paths-fingerprint)
           ,(provider-module-source-fingerprint 'data/queue)
           ,(provider-report-extractor-fingerprint))
         (provider-report->cache-datum (force erased-provider)))
        (define fetch-count 0)
        ;; fetch : symbol? -> webify-module-report?
        ;;   Count re-extraction so neither stale reuse nor repeated misses pass.
        (define (fetch name)
          (check-eq? name 'data/queue)
          (set! fetch-count (add1 fetch-count))
          (force normal-provider))
        (define refreshed (cached-installed-provider-report 'data/queue fetch))
        (check-equal? fetch-count 1)
        (check-equal? (export-names refreshed) (export-names (force normal-provider)))
        (define warm (cached-installed-provider-report 'data/queue fetch))
        (check-equal? fetch-count 1)
        (check-equal? (export-names warm) (export-names refreshed))))
    (lambda () (delete-directory/files work))))

(for ([adapter-name (in-list '("contract.rkt" "syntax/contract.rkt"))]
      [provider-names (in-list '((racket/contract/base racket/contract/private/guts)
                                (syntax/contract)))])
  (test-case (string-append adapter-name
                            " edits invalidate provider, discovered graph, and composed result caches")
    (define work (make-temporary-file "queue-contract-source-~a" 'directory))
    (define collection (build-path work "webracket"))
    (define adapter (build-path collection adapter-name))
    (dynamic-wind
      void
      (lambda ()
        (make-parent-directory* adapter)
        (display-to-file "#lang racket/base\n(provide answer)\n(define answer 1)\n" adapter)
        (parameterize ([current-library-collection-paths
                        (cons work (current-library-collection-paths))]
                       [current-namespace (make-base-namespace)])
          (define module-kinds
            (for/hasheq ([name (in-list provider-names)])
              (values name 'installed-provider)))
          ;; fingerprints : -> list?
          ;;   Exercise all three caches through their public fingerprint functions.
          (define (fingerprints)
            (list (provider-module-source-fingerprint (car provider-names))
                  (discovered-provider-graph-fingerprint
                   'queue-repro (list direct-fixture) provider-names #t
                   webify-module-protocol-dependency)
                  (module-bridge-result-fingerprint (list direct-fixture) module-kinds)))
          (define before (fingerprints))
          (define unrelated (provider-module-source-fingerprint 'racket/list))
          (display-to-file "#lang racket/base\n(provide answer)\n(define answer 42)\n"
                           adapter #:exists 'replace)
          (for ([old (in-list before)] [new (in-list (fingerprints))])
            (check-not-equal? old new))
          (check-equal? unrelated (provider-module-source-fingerprint 'racket/list))))
      (lambda () (delete-directory/files work)))))
