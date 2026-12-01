#lang racket

;; Public command integration. The artifact builder owns graph scheduling;
;; this layer validates CLI options and publishes a relocatable entry point.
(provide run-webracket-module-build validate-module-build-request!)
(require json
         "cli-lib.rkt" "build-modules.rkt" "module-artifact.rkt" "private/browser-loader-config.rkt"
         (only-in "assembler.rkt" run)
         (only-in "compile-server-common.rkt" string-true-value?)
         (only-in "driver.rkt" resolve-compilation-output-paths compilation-output-paths-host
                  check-node! default-compilation-output-cache-max-bytes
                  default-compilation-output-cache-max-entries))

;; validate-module-build-request! : webracket-module-build-request? -> void?
;;   Reject options the artifact pipeline cannot honor, before creating outputs.
(define (validate-module-build-request! request)
  (define cfg (webracket-module-build-request-config request))
  (define options (webracket-module-build-request-options request))
  (define fields (compile-config->datum cfg))
  (when (and (hash-has-key? options 'browser-load-concurrency)
             (not (webracket-compile-config-browser cfg)))
    (raise-user-error 'webracket "--browser-load-concurrency requires --browser"))
  (when (string-true-value? (getenv "WEBRACKET_COMPILE_SERVER"))
    (raise-user-error 'webracket
                      "--separate-modules does not support the compile server yet; unset WEBRACKET_COMPILE_SERVER or set it to 0"))
  ;; These options are overwritten by artifact emission or require host support
  ;; that the separate linker does not yet supply. Do not silently ignore them.
  (for ([row (in-list '((wat-filename "--wat-file")
                       (wasm-filename "--wasm-file")
                       (label-map-forms "--label-map-forms")
                       (dump-passes-dir "--dump-passes")
                       (dump-passes-limit "--dump-passes-limit")
                       (alpha-rename-profile? "--alpha-rename-profile")
                       (simplify-profile? "--simplify-profile")
                       (tree-shake-report "--tree-shake-report")
                       (frontend-cache? "--frontend-cache")
                       (module-bridge-elide-public-cells? "--module-bridge-elide-public-cells")
                       (split-runtime-cache-reference? "--split-runtime-cache-reference")
                       (split-runtime-core-url "--split-runtime-core-url")
                       (split-runtime-core-only? "--split-runtime-core-only")
                       (split-runtime-provider-module? "--split-runtime-provider-module")
                       (split-runtime-provider-runtime? "--split-runtime-provider-runtime")
                       (console-bridge? "--console-bridge")
                       (stdlib? "--stdlib")
                       (expander-read-provider? "--expander-read-provider")
                       (expander-read-syntax-provider? "--expander-read-syntax-provider")
                       (provider-cache-dir "--provider-cache-dir")
                       (runtime-provider-cache-dir "--runtime-provider-cache-dir")
                       (clear-provider-cache? "--clear-provider-cache")
                       (clear-runtime-provider-cache? "--clear-runtime-provider-cache")
                       (force-provider-cache-refresh? "--force-provider-cache-refresh")))])
    (when (cdr (assq (car row) fields))
      (raise-user-error 'webracket "--separate-modules does not support ~a yet" (cadr row))))
  (for ([row (in-list `((ffi-files "--ffi" ())
                       (vfs-preloads "VFS preload options" ())
                       (vfs-mounts "VFS mount options" ())
                       (split-runtime? "--no-split-runtime" #t)
                       (stdlib-io-format-provider? "--no-io-format-provider" #t)
                       (compiled-output-cache-max-bytes "--compiled-output-cache-max-bytes" ,default-compilation-output-cache-max-bytes)
                       (compiled-output-cache-max-entries "--compiled-output-cache-max-entries" ,default-compilation-output-cache-max-entries)))])
    (unless (equal? (cdr (assq (car row) fields)) (caddr row))
      (raise-user-error 'webracket "--separate-modules does not support ~a yet" (cadr row))))
  (when (and (webracket-compile-config-split-runtime-ffi-module-explicit? cfg)
             (webracket-compile-config-split-runtime-ffi-module? cfg))
    (raise-user-error 'webracket "--separate-modules does not support --split-runtime-ffi-module yet"))
  (when (and (webracket-compile-config-run-after cfg)
             (or (webracket-compile-config-browser cfg) (hash-ref options 'compile-only? #f)))
    (raise-user-error 'webracket "--run requires a linked Node build; incompatible with --browser or --compile-only"))
  (when (and (hash-ref options 'compile-only? #f) (webracket-compile-config-host-filename cfg))
    (raise-user-error 'webracket "--compile-only does not produce a --host-file")))

;; atomic-copy! : path? path? -> void?
;;   Replace a complete output only when its bytes change, preserving no-op mtimes.
(define (atomic-copy! source target)
  (unless (and (file-exists? target)
               (equal? (artifact-file-digest source) (artifact-file-digest target)))
    (make-directory* (path-only target))
    (define temporary (make-temporary-file ".publish-~a" #f (path-only target)))
    (dynamic-wind
      void
      (lambda ()
        (copy-file source temporary #t)
        (rename-file-or-directory temporary target #t))
      (lambda () (when (file-exists? temporary) (delete-file temporary))))))

;; publish-loader! : hash? path? -> void?
;;   Publish content-addressed binaries first and atomically install the loader last.
(define (publish-loader! result host)
  (define linked-host (string->path (hash-ref result 'host)))
  (for ([path (in-list (directory-list (path-only linked-host) #:build? #t))]
        #:when (equal? (path-get-extension path) #".wasm"))
    (atomic-copy! path (build-path (path-only host) (file-name-from-path path))))
  (atomic-copy! linked-host host))

;; print-build-timings : hash? -> void?
;;   Report actual graph work separately from publication and execution.
(define (print-build-timings result)
  (displayln "=== Separate Module Build ===")
  (for ([key '(expansions recoveries compilerInvocations compilations assemblies links
                         sdkMilliseconds expansionMilliseconds recoveryMilliseconds
                         jobs browserLoadConcurrency workerBackend workerProcesses workerThreads peakWorkers
                         workerPoolMilliseconds workerStartupMilliseconds workerStartupWallMilliseconds
                         expansionWorkerProcesses peakExpansionWorkers expansionPoolMilliseconds
                         expansionWorkerStartupMilliseconds
                         compileMilliseconds assemblyMilliseconds linkMilliseconds
                         validationAndSchedulingMilliseconds publicationMilliseconds
                         milliseconds coreBytes moduleBytes)])
    (printf "~a: ~a\n" key (hash-ref result key #f))))

;; run-webracket-module-build : webracket-module-build-request? -> exact-integer?
;;   Build from the ordinary CLI, publish usable outputs, and propagate Node status.
(define (run-webracket-module-build request)
  (validate-module-build-request! request)
  (define cfg (webracket-module-build-request-config request))
  (define options (webracket-module-build-request-options request))
  (define source (simplify-path (path->complete-path (webracket-compile-config-source-filename cfg))))
  ;; Let the cached builder read and validate the module. An eager read here
  ;; would replay custom readers on no-op builds and lose relative reader paths.
  (define paths
    (resolve-compilation-output-paths source #f #f (webracket-compile-config-host-filename cfg)
                                      (webracket-compile-config-dest-dir cfg)
                                      (webracket-compile-config-nodejs cfg)))
  (define host (simplify-path (path->complete-path (compilation-output-paths-host paths))))
  (define destination
    (simplify-path (path->complete-path (or (webracket-compile-config-dest-dir cfg) (path-only source)))))
  (when (or (equal? source host)
            (member host (list (build-path destination "build.json") (build-path destination "artifact-index.rktd")))
            (equal? (path-get-extension host) #".wasm"))
    (raise-user-error 'webracket "--host-file conflicts with a source or artifact output: ~a" host))
  (define node
    (and (webracket-compile-config-run-after cfg)
         (check-node! 'webracket #:exec-path-from-shell? (webracket-compile-config-exec-path-from-shell? cfg))))
  (define result
    (build-module-graph (struct-copy webracket-compile-config cfg
                         [dest-dir (path->string destination)] [timings? #f])
                        #:project-root (hash-ref options 'project-root #f)
                        #:prefix (hash-ref options 'prefix "")
                        #:indexes (hash-ref options 'indexes '())
                        #:collections (hash-ref options 'collections (hasheq))
                        #:aliases (hash-ref options 'aliases (hasheq))
                        #:submodules (hash-ref options 'submodules '())
                        #:compile-only? (hash-ref options 'compile-only? #f)
                        #:artifact-cache (hash-ref options 'artifact-cache #f)
                        #:artifact-only? (hash-ref options 'artifact-only? #f)
                        #:jobs (hash-ref options 'jobs 1)
                        #:browser-load-concurrency (hash-ref options 'browser-load-concurrency default-browser-load-concurrency)
                        #:wasm-worker-backend (hash-ref options 'wasm-worker-backend 'processes)))
  (define publication-start (current-inexact-milliseconds))
  (when (hash-ref result 'host) (publish-loader! result host))
  (define publication-ms (- (current-inexact-milliseconds) publication-start))
  (define published
    (hash-set* result 'linkedHost (hash-ref result 'host)
                     'host (and (hash-ref result 'host) (path->string host))
                     'publicationMilliseconds publication-ms
                     'milliseconds (+ (hash-ref result 'milliseconds) publication-ms)))
  (call-with-output-file (build-path destination "build.json")
    (lambda (out) (write-json published out) (newline out)) #:exists 'replace)
  (when (webracket-compile-config-timings? cfg)
    (print-build-timings published)
    (flush-output))
  (if node
      (run #f #:runtime.js host #:write-runtime? #f #:node-path node)
      0))

(module+ test
  (require rackunit)
  ;; request : (listof string?) -> webracket-module-build-request?
  ;;   Parse unsupported combinations without accessing a source or a cache.
  (define (request args)
    (webracket-cli-command-payload
     (parse-webracket-cli (list->vector (append '("--separate-modules") args '("source.rkt"))))))
  (parameterize ([current-environment-variables (environment-variables-copy (current-environment-variables))])
    (putenv "WEBRACKET_COMPILE_SERVER" "0")
    (test-case "ordinary module build options remain supported"
      (check-not-exn (lambda () (validate-module-build-request! (request '("--node" "--run" "--timings")))))
      (check-not-exn (lambda () (validate-module-build-request! (request '("--browser" "--host-file" "app.html" "--strip-wasm-names")))))
      (check-not-exn (lambda () (validate-module-build-request! (request '("--compile-only" "--artifact-only")))))
      (check-not-exn (lambda () (validate-module-build-request! (request '("--no-split-runtime-ffi-module"))))))
    (for ([args (in-list '(("--no-split-runtime") ("--split-runtime-provider-module")
                           ("--split-runtime-provider-runtime") ("--split-runtime-core-only")
                           ("--split-runtime-core-url" "runtime.wasm") ("--split-runtime-cache-reference")
                           ("--split-runtime-ffi-module") ("--ffi" "extra.ffi")
                           ("--vfs-text" "/file=contents") ("--vfs-tar-url" "/assets=archive.tar")
                           ("--console-bridge") ("--wasm-file" "app.wasm") ("--wat-file" "app.wat")
                           ("--stdlib") ("--frontend-cache") ("--module-bridge-elide-public-cells")
                           ("--no-io-format-provider") ("--expander-read-provider")
                           ("--expander-read-syntax-provider") ("--dump-passes" "passes")
                           ("--tree-shake-report" "report") ("--provider-cache-dir" "cache")
                           ("--runtime-provider-cache-dir" "cache") ("--clear-provider-cache")
                           ("--clear-runtime-provider-cache") ("--force-provider-cache-refresh")
                           ("--compiled-output-cache-max-entries" "2")))])
      (test-case (format "unsupported option is explicit: ~a" (car args))
        (check-exn #rx"does not support" (lambda () (validate-module-build-request! (request args))))))
    (test-case "run and compile-only reject incompatible output requests"
      (for ([args '(("--run" "--browser") ("--run" "--compile-only") ("--compile-only" "--host-file" "out.js"))])
        (check-exn exn:fail:user? (lambda () (validate-module-build-request! (request args))))))
    (test-case "browser concurrency requires browser output"
      (check-exn #rx"requires --browser"
        (lambda () (validate-module-build-request! (request '("--node" "--browser-load-concurrency" "4")))))
      (check-not-exn
        (lambda () (validate-module-build-request! (request '("--browser" "--browser-load-concurrency" "8"))))))
    (test-case "compile-server selection fails before contacting or starting a server"
      (putenv "WEBRACKET_COMPILE_SERVER" "1")
      (check-exn #rx"does not support the compile server"
                 (lambda () (validate-module-build-request! (request '())))))))
