#lang racket/base

(require racket/file
         racket/list
         racket/path
         racket/port
         rackunit
         (only-in "../pkgs/webracket-lib/compiler/driver.rkt"
                  module-linklet-manifest->cache-datum)
         "test-module-support.rkt"
         "module-eval-test-support.rkt")

;; call-with-init-fixture : (listof (cons/c string? string?)) procedure? -> any/c
;;   Extract a temporary file graph while supplying its local provider reports.
(define (call-with-init-fixture sources check #:demand-slice? [demand-slice? #t])
  (define dir (make-temporary-file "webracket-initialization-~a" 'directory))
  (dynamic-wind
    void
    (lambda ()
      (for ([source (in-list sources)])
        (display-to-file (cdr source) (build-path dir (car source))))
      (define reports
        (for/list ([source (in-list sources)])
          (webify-module-path->report (build-path dir (car source)))))
      (define root (last reports))
      (define by-name
        (for/hasheq ([report (in-list reports)])
          (values (webify-module-report-name report) report)))
      (define stages
        (webify-module-provider-discovery-run-stages
         (list root)
         #:extra-reports (list webify-module-protocol-report)
         #:fetch-provider (lambda (name) (hash-ref by-name name #f))
         #:module-protocol-dependency webify-module-protocol-dependency
         #:demand-slice? demand-slice?))
      (check dir reports stages))
    (lambda () (delete-directory/files dir))))

;; host-output : path? -> string?
;;   Capture normal Racket instantiation in a fresh namespace.
(define (host-output path)
  (with-output-to-string
    (lambda ()
      (parameterize ([current-namespace (make-base-namespace)])
        (dynamic-require path #f)))))

;; composed-output : (listof webify-module-linklet-input?) symbol? -> string?
;;   Execute the root's composed dependency plan using the reference cell runtime.
(define (composed-output inputs root)
  (define registry (webify-module-linklet-inputs->registry inputs))
  (define-values (combined _fragments _instances _exports)
    (compose-module-registry/roots registry (list root)))
  (with-output-to-string
    (lambda ()
      (eval-module-datum
       combined '(void)
       #:before '((define #%call-with-values call-with-values)
                  (define (print-values . values)
                    (for-each (current-print) values)))))))

(define startup-repro
  '(("startup.rkt" . "#lang racket/base\n(displayln 'initialized)\n")
    ("main.rkt" . "#lang racket/base\n(require \"startup.rkt\")\n(provide answer)\n(define answer 42)\n")))

(test-case "require-only startup module survives discovery and demand slicing"
  (call-with-init-fixture
   startup-repro
   (lambda (_dir reports stages)
     (define startup (webify-module-report-name (car reports)))
     (check-not-false
      (memq startup
            (map webify-module-report-name
                 (webify-module-provider-discovery-stages-discovered-reports stages))))
     (check-not-false
      (memq startup
            (map webify-module-linklet-input-name
                 (webify-module-provider-discovery-stages-inputs stages)))))))

(test-case "require-only startup initialization executes through root composition"
  (call-with-init-fixture
   startup-repro
   (lambda (dir reports stages)
     (define expected (host-output (build-path dir "main.rkt")))
     (check-equal? expected "initialized\n")
     (check-equal?
      (composed-output (webify-module-provider-discovery-stages-inputs stages)
                       (webify-module-report-name (last reports)))
      expected))))

(test-case "cached manifests preserve require-only initialization and its order"
  (call-with-init-fixture
   startup-repro
   (lambda (dir reports stages)
     (define root (webify-module-report-name (last reports)))
     (define inputs (webify-module-provider-discovery-stages-inputs stages))
     (define cache-path (build-path dir "inputs.rktd"))
     (call-with-output-file cache-path
       (lambda (out)
         (write (module-linklet-manifest->cache-datum inputs (list root)) out)))
     (define restored (read-webify-module-linklet-manifest cache-path))
     (check-equal? (webify-module-linklet-manifest-inputs restored) inputs)
     (check-equal? (webify-module-linklet-manifest-roots restored) (list root))
     (check-equal? (composed-output (webify-module-linklet-manifest-inputs restored) root)
                   "initialized\n"))))

(unless (or (getenv "WEBIFY_SKIP_CLI_SMOKE")
            (getenv "WEBIFY_SKIP_RUNTIME_SMOKE"))
  (test-case "require-only startup repro executes in WebAssembly"
    (call-with-init-fixture
     startup-repro
     (lambda (dir reports stages)
       (define registry
         (webify-module-linklet-inputs->registry
          (webify-module-provider-discovery-stages-inputs stages)))
       (define-values (combined _fragments _instances _exports)
         (compose-module-registry/roots registry
                                        (list (webify-module-report-name (last reports)))))
       (define source-path (build-path dir "composed.rkt"))
       (write-datum-program! source-path combined)
       (define-values (status output)
         (run-webracket
          (list "--no-stdlib" "--no-io-format-provider" "-r"
                "--provider-cache-dir" (path->string (build-path dir "providers"))
                "--runtime-provider-cache-dir" (path->string (build-path dir "runtime"))
                "--dest" (path->string (build-path dir "site"))
                (path->string source-path))
          dir))
       (check-equal? status 0 output)
       (check-equal? (regexp-match* #rx"(?m:^initialized$)" output) '("initialized"))))))

;; check-initialization-output : (listof (cons/c string? string?)) string? -> void?
;;   Compare the composed startup sequence with both an expected trace and Racket.
(define (check-initialization-output sources expected)
  (call-with-init-fixture
   sources
   (lambda (dir reports stages)
     (check-equal? (host-output (build-path dir "main.rkt")) expected)
     (check-equal?
      (composed-output (webify-module-provider-discovery-stages-inputs stages)
                       (webify-module-report-name (last reports)))
      expected))))

(test-case "unsliced root composition also retains initialization dependencies"
  (call-with-init-fixture
   startup-repro
   (lambda (_dir reports stages)
     (check-equal?
      (composed-output (webify-module-provider-discovery-stages-inputs stages)
                       (webify-module-report-name (last reports)))
      "initialized\n"))
   #:demand-slice? #f))

(test-case "unused exported definition initializers keep their effects"
  (check-initialization-output
   '(("startup.rkt" . "#lang racket/base\n(provide unused)\n(define unused (begin (displayln 'defined) 42))\n")
     ("main.rkt" . "#lang racket/base\n(require \"startup.rkt\")\n(displayln 'main)\n"))
   "defined\nmain\n"))

(test-case "zero-value definition initializers keep their effects"
  (check-initialization-output
   '(("startup.rkt" . "#lang racket/base\n(define-values () (begin (displayln 'initialized) (values)))\n")
     ("main.rkt" . "#lang racket/base\n(require \"startup.rkt\")\n"))
   "initialized\n"))

(test-case "unused initializers still report reads before initialization"
  (call-with-init-fixture
   '(("startup.rkt" . "#lang racket/base\n(define unused later)\n(define later 42)\n")
     ("main.rkt" . "#lang racket/base\n(require \"startup.rkt\")\n"))
   (lambda (dir reports stages)
     (check-exn #rx"before.*initialization"
                (lambda () (host-output (build-path dir "main.rkt"))))
     (check-exn
      #rx"module variable is not initialized"
      (lambda ()
        (composed-output (webify-module-provider-discovery-stages-inputs stages)
                         (webify-module-report-name (last reports))))))))

(test-case "transitive initialization precedes its importers"
  (check-initialization-output
   '(("startup.rkt" . "#lang racket/base\n(displayln 'startup)\n")
     ("middle.rkt" . "#lang racket/base\n(require \"startup.rkt\")\n(displayln 'middle)\n")
     ("main.rkt" . "#lang racket/base\n(require \"middle.rkt\")\n(displayln 'main)\n"))
   "startup\nmiddle\nmain\n"))

(test-case "initialization follows require order instead of report order"
  (check-initialization-output
   '(("a.rkt" . "#lang racket/base\n(displayln 'a)\n")
     ("b.rkt" . "#lang racket/base\n(displayln 'b)\n")
     ("main.rkt" . "#lang racket/base\n(require \"b.rkt\" \"a.rkt\")\n(displayln 'main)\n"))
   "b\na\nmain\n"))

(test-case "a shared initialization dependency runs once"
  (check-initialization-output
   '(("shared.rkt" . "#lang racket/base\n(displayln 'shared)\n")
     ("left.rkt" . "#lang racket/base\n(require \"shared.rkt\")\n(displayln 'left)\n")
     ("right.rkt" . "#lang racket/base\n(require \"shared.rkt\")\n(displayln 'right)\n")
     ("main.rkt" . "#lang racket/base\n(require \"left.rkt\" \"right.rkt\")\n(displayln 'main)\n"))
   "shared\nleft\nright\nmain\n"))

(test-case "compile-time and template requirements stay out of runtime initialization"
  (call-with-init-fixture
   '(("startup.rkt" . "#lang racket/base\n(displayln 'initialized)\n")
     ("compile.rkt" . "#lang racket/base\n(provide token)\n(define token 7)\n")
     ("template.rkt" . "#lang racket/base\n(provide token)\n(define token 8)\n")
     ("main.rkt" . "#lang racket/base\n(require \"startup.rkt\" (for-syntax \"compile.rkt\") (for-template \"template.rkt\"))\n"))
   (lambda (dir reports stages)
     (define inputs (webify-module-provider-discovery-stages-inputs stages))
     (define names (map webify-module-linklet-input-name inputs))
     (for ([report (in-list (take (cdr reports) 2))])
       (check-false (memq (webify-module-report-name report) names)))
     (check-equal? (host-output (build-path dir "main.rkt")) "initialized\n")
     (check-equal? (composed-output inputs (webify-module-report-name (last reports)))
                   "initialized\n"))))

(test-case "initialization helpers survive repeated slicing while unused pure exports disappear"
  (call-with-init-fixture
   '(("startup.rkt" . "#lang racket/base\n(provide unused-pure unused-alias unused-primitive unused-keyword unused-cached)\n(define (unused-pure x) (+ x 100))\n(define unused-alias unused-pure)\n(define unused-primitive call-with-current-continuation)\n(define (unused-keyword #:value [value 0]) (displayln 'unreachable))\n(define unused-cached (let ([cache (make-hasheq)]) (lambda () cache)))\n(define (initialize) (displayln 'initialized))\n(initialize)\n")
     ("main.rkt" . "#lang racket/base\n(require \"startup.rkt\")\n"))
   (lambda (_dir reports stages)
     (define sliced-reports
       (for/list ([report (in-list (webify-module-provider-discovery-stages-resolved-reports stages))])
         (if (eq? (webify-module-report-name report) (webify-module-report-name (car reports)))
             (webify-module-report/slice-exports report '())
             report)))
     (define startup
       (findf (lambda (report)
                (eq? (webify-module-report-name report) (webify-module-report-name (car reports))))
              sliced-reports))
     (check-not-false startup)
     (check-equal? (webify-module-report-phase0-exports startup) '())
     (check-false
      (regexp-match? #rx"unused-pure|unused-alias|unused-primitive|unused-keyword|unused-cached"
                     (format "~s" (webify-module-report-phase0-linklet-datum startup))))
     (define inputs
       (webify-module-reports->resolved-linklet-inputs
        sliced-reports #:module-protocol-dependency webify-module-protocol-dependency))
     (check-equal? (composed-output inputs (webify-module-report-name (last reports)))
                   "initialized\n"))))

(test-case "registry validates initialization edges without any value imports"
  (define registry (make-webify-module-registry))
  (webify-module-registry-add! registry 'main '(linklet () () (void))
                               #:initializations '(startup))
  (check-exn #rx"unknown module registry entry"
             (lambda () (webify-module-registry-plan registry '(main))))
  (webify-module-registry-add! registry 'startup '(linklet () () (void)))
  (check-equal? (webify-module-registry-plan registry '(main)) '(startup main))
  (check-exn #rx"initialization dependency must appear earlier"
             (lambda () (compose-module-registry registry '(main startup)))))

(test-case "registry rejects initialization-only cycles"
  (define registry (make-webify-module-registry))
  (webify-module-registry-add! registry 'a '(linklet () () (void))
                               #:initializations '(b))
  (webify-module-registry-add! registry 'b '(linklet () () (void))
                               #:initializations '(a))
  (check-exn #rx"cyclic module registry dependencies"
             (lambda () (webify-module-registry-plan registry '(a)))))

(unless (or (getenv "WEBIFY_SKIP_CLI_SMOKE")
            (getenv "WEBIFY_SKIP_RUNTIME_SMOKE"))
  (test-case "module CLI initializes local and installed requirements on cold and warm builds"
    (define dir (make-temporary-file "webracket-initialization-cli-~a" 'directory))
    (dynamic-wind
      void
      (lambda ()
        (display-to-file
         "#lang webracket/base\n(js-log \"initialized\")\n"
         (build-path dir "startup.rkt"))
        (display-to-file
         "#lang webracket/base\n(require \"startup.rkt\" racket/set)\n(js-log \"main\")\n"
         (build-path dir "main.rkt"))
        (for ([build (in-list '(cold warm))])
          (define-values (status output)
            (run-webracket
             (list "--no-stdlib" "--no-io-format-provider" "--webracket-module-bridge" "-r" "--verbose"
                   "--provider-cache-dir" (path->string (build-path dir "providers"))
                   "--runtime-provider-cache-dir" (path->string (build-path dir "runtime"))
                   "--dest" (path->string (build-path dir "site"))
                   (path->string (build-path dir "main.rkt")))
             webracket-repo-root #:timeout-seconds 240 #:memory-mb 1024))
          (check-equal? status 0 (format "~a build: ~a" build output))
          (check-equal? (regexp-match* #rx"(?m:^(initialized|main)$)" output)
                        '("initialized" "main"))
          (when (eq? build 'warm)
            (check-regexp-match #rx"module bridge result hit|compiled output cache hit" output))))
      (lambda () (delete-directory/files dir)))))
