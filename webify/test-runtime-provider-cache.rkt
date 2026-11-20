#lang racket/base

(require racket/file
         racket/runtime-path
         racket/system
         rackunit)

(define-runtime-path this-file "test-runtime-provider-cache.rkt")
(define-runtime-path collection-root "../pkgs")

;; Run the probes in a fresh process so the default directory is isolated and
;; no earlier CLI invocation can initialize the runtime-cache parameter.
(test-case "provider cache APIs work without CLI initialization"
  (define temp-root (make-temporary-file "webracket-provider-cache-default-~a" 'directory))
  (dynamic-wind
    void
    (lambda ()
      (define env (environment-variables-copy (current-environment-variables)))
      (define output (open-output-string))
      (define temp-bytes (path->bytes temp-root))
      (for ([key '(#"TMPDIR" #"TMP" #"TEMP")])
        (environment-variables-set! env key temp-bytes))
      (environment-variables-set!
       env #"PLTCOLLECTS"
       (string->bytes/utf-8
        (string-append (path->string collection-root)
                       (if (eq? (system-type 'os) 'windows) ";" ":")
                       (or (getenv "PLTCOLLECTS") ""))))
      (define status
        (parameterize ([current-environment-variables env]
                       [current-output-port output]
                       [current-error-port output])
          (system*/exit-code (find-executable-path (find-system-path 'exec-file))
                             "-l" "raco" "--" "test" "--direct" "-s" "cache-probes"
                             (path->string this-file))))
      (display (get-output-string output))
      (check-equal? status 0 (get-output-string output)))
    (lambda () (delete-directory/files temp-root))))

(module cache-probes racket/base
  (require racket/file
           racket/path
           rackunit
           (only-in "../pkgs/webracket-lib/compiler/driver.rkt"
                    cached-installed-provider-report
                    default-runtime-provider-cache-root
                    provider-report-cache-directory
                    provider-report-cache-entries
                    provider-slice-forms
                    regexp-provider-report)
           (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                    current-runtime-cache-dir)
           "../pkgs/webracket-lib/compiler/webify/provider-cache.rkt"
           "../pkgs/webracket-lib/compiler/webify/module-extractor.rkt"
           (only-in "../pkgs/webracket-lib/compiler/runtime-wasm/split-runtime.rkt"
                    read-split-runtime-boundary-metadata/cache))

  ;; sample-provider-report : symbol? -> webify-module-report?
  ;;   Supply a small serializable report without extracting an installed library.
  (define (sample-provider-report name)
    (define linklet '(linklet () (answer) (define-values (answer) 42)))
    (webify-module-report
     name '(#f) '(0)
     (list (webify-module-bundle-entry 0 'linklet '() '(answer) linklet #f))
     '() '(answer) linklet #t '()))

  ;; check-installed-provider-cache : (or/c path-string? #f) path? -> void?
  ;;   Check cache misses, hits, forced refreshes, and independence from project caches.
  (define (check-installed-provider-cache configured-root expected-root)
    (define project-a (build-path (find-system-path 'temp-dir) "project-a"))
    (define project-b (build-path (find-system-path 'temp-dir) "project-b"))
    (define fetch-count 0)
    ;; fetch-provider : symbol? -> webify-module-report?
    ;;   Count actual extractions so a cache hit cannot silently re-fetch the report.
    (define (fetch-provider name)
      (set! fetch-count (add1 fetch-count))
      (sample-provider-report name))
    (parameterize ([current-runtime-cache-dir configured-root]
                   [current-provider-cache-dir project-a]
                   [current-provider-cache-force? #f])
      ;; Original repro: with configured-root = #f this raised in build-path
      ;; before fetch-provider was called.
      (define first
        (cached-installed-provider-report 'cache-default/repro fetch-provider))
      (define second
        (parameterize ([current-provider-cache-dir project-b])
          (cached-installed-provider-report 'cache-default/repro fetch-provider)))
      (check-equal? fetch-count 1)
      (check-equal? first (sample-provider-report 'cache-default/repro))
      (check-equal? second first)
      (check-equal? (provider-report-cache-directory)
                    (build-path expected-root "installed-provider-reports"))
      (check-equal? (length (provider-report-cache-entries)) 1)
      (check-false (directory-exists? project-a))
      (check-false (directory-exists? project-b))
      (parameterize ([current-provider-cache-force? #t])
        (check-equal?
         (cached-installed-provider-report 'cache-default/repro fetch-provider)
         first))
      (check-equal? fetch-count 2)
      (check-equal? (current-runtime-cache-dir) configured-root)))

  (test-case "unset runtime cache: original provider-loading repro and cache reuse"
    (check-false (current-runtime-cache-dir))
    (check-equal? (simplify-path (path-only default-runtime-provider-cache-root))
                  (simplify-path (find-system-path 'temp-dir)))
    (check-installed-provider-cache #f default-runtime-provider-cache-root)
    ;; Resolving a provider directory must not enable optional compiler caches.
    (check-false (current-runtime-cache-dir))
    (check-false (read-split-runtime-boundary-metadata/cache 'probe-cache-key)))

  (for ([as-string? '(#f #t)])
    (test-case (format "explicit runtime cache override as string: ~a" as-string?)
      (define root
        (build-path (find-system-path 'temp-dir)
                    (if as-string? "runtime-string" "runtime-path")))
      (check-installed-provider-cache (if as-string? (path->string root) root) root)))

  (for ([provider '(io/format io/print regexp)]
        [cache-file '("io-format-provider-private.rktd"
                      "io-print-provider-private.rktd"
                      "regexp-provider-private.rktd")])
    (test-case (format "~a provider uses the default runtime cache directly" provider)
      (parameterize ([current-runtime-cache-dir #f]
                     [current-provider-cache-force? #f]
                     [current-provider-cache-verbose? #t])
        (define log (open-output-string))
        (define forms
          (parameterize ([current-error-port log])
            (provider-slice-forms provider)))
        (check-true (pair? forms))
        (check-true (file-exists? (build-path default-runtime-provider-cache-root cache-file)))
        (define hit-log (open-output-string))
        (define cached-forms
         (parameterize ([current-error-port hit-log])
           (provider-slice-forms provider)))
        ;; The on-disk representation preserves generated names, not symbol identity.
        (check-equal? (format "~s" cached-forms) (format "~s" forms))
        (check-regexp-match #rx"lowered forms hit" (get-output-string hit-log))
        (check-false (current-runtime-cache-dir))
        (check-false (read-split-runtime-boundary-metadata/cache 'probe-cache-key)))))

  (test-case "regexp bridge reports use the default runtime cache directly"
    (parameterize ([current-runtime-cache-dir #f]
                   [current-provider-cache-force? #f])
      (define report (regexp-provider-report))
      (check-true (webify-module-report? report))
      (check-equal? (webify-module-report-name report) 'regexp)
      (check-true (webify-module-report-manifest-ready? report))
      (check-not-false (memq 'regexp-match? (webify-module-report-phase0-exports report)))
      (check-false (current-runtime-cache-dir)))))

(module+ main
  (void))
