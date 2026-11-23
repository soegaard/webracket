#lang racket

(require json rackunit racket/runtime-path racket/linklet syntax/modresolve compiler/compilation-path
         "../pkgs/webracket-lib/compiler/module-artifact.rkt"
         "../pkgs/webracket-lib/compiler/expansion-artifact.rkt"
         "../pkgs/webracket-lib/compiler/build-modules.rkt")

(define-runtime-path repo "..")
(define driver (build-path repo "pkgs/webracket-lib/compiler/build-modules.rkt"))
(define linker (build-path repo "pkgs/webracket-lib/compiler/link-modules.rkt"))
(define worker (build-path repo "test/module-artifact-worker.rkt"))
(define work (simplify-path (make-temporary-file "mixed-phase-providers-~a" 'directory (build-path repo "local"))))
(define installed (build-path work "installed"))
(define collection (build-path installed "mixed-phase-fixture"))
(define source (build-path work "app"))
(define root (build-path source "main.rkt"))
(define output (build-path work "output"))
(define store (build-path work "store"))
(define operations '())
(define browsers '())
(define latest #f)
(define expected "42\n43\n42\n40\n42\n")
(define collection-roots (make-parameter (list installed)))
(define compiled-host '())

;; put! : path? string? -> void?
;;   Keep controlled sources and diagnostics in this run's private directory.
(define (put! path text)
  (make-directory* (path-only path))
  (display-to-file text path #:exists 'replace))

;; invoke : path-string? list? -> (values integer? string? string?)
;;   Capture actual results in a fresh process.
(define (invoke executable args)
  (define out (open-output-string))
  (define err (open-output-string))
  (define status
    (parameterize ([current-directory repo] [current-output-port out] [current-error-port err]
                   [current-environment-variables (environment-variables-copy (current-environment-variables))])
      (putenv "PLTCOLLECTS" (string-append (string-join (map path->string (append (collection-roots) (list (build-path repo "pkgs")))) ":") ":"))
      (apply system*/exit-code executable (map (lambda (v) (if (path? v) (path->string v) v)) args))))
  (values status (get-output-string out) (get-output-string err)))

;; operation! : string? path? list? [list?] -> hash?
;;   Guard unavailable inputs and retain separate stage timings.
(define (operation! label tool args [denied '()]) ; Default: no extra denied paths.
  (define guard (build-path work (string-append label ".denied.rktd")))
  (put! guard (format "~s" (hasheq 'denied (map path->string denied) 'compiled-host compiled-host)))
  (define start (current-inexact-milliseconds))
  (define-values (status out err)
    ;; The source-free checks use the installed compiled host toolchain, not
    ;; its compilation manager (which recursively checks source timestamps).
    (invoke (find-system-path 'exec-file)
            (append (if (null? compiled-host) '("-y") '()) (list worker tool guard) args)))
  (put! (build-path work (string-append label ".log")) (string-append out err))
  (unless (zero? status) (error 'mixed-phase-test "~a: ~a~a" label out err))
  (check-equal? err "")
  (define r (hash-set* (string->jsexpr out) 'case label 'wallMilliseconds (- (current-inexact-milliseconds) start)))
  (set! operations (append operations (list r)))
  (printf "~a: ~a ms; expand ~a, compile ~a, assemble ~a, link ~a\n"
          label (hash-ref r 'milliseconds) (hash-ref r 'expansions 0)
          (hash-ref r 'compilations) (hash-ref r 'assemblies)
          (hash-ref r 'links (if (equal? (hash-ref r 'operation #f) "link") 1 0)))
  (flush-output)
  r)

;; check-run! : hash? string? -> void?
;;   Check every initialization and value, including unexpected output.
(define (check-run! r expected)
  (define-values (status out err) (invoke (find-executable-path "node") (list (hash-ref r 'host))))
  (check-equal? status 0 err)
  (check-equal? err "")
  (check-equal? out (string-append expected "#<void>\n")))

;; stage-ids : hash? string? [symbol?] -> list?
;;   Report actual work instead of inferring cache hits from elapsed time.
(define (stage-ids r stage [field #f]) ; Default: all events in the stage.
  (sort (for/list ([event (in-list (hash-ref r 'events))]
                   #:when (and (equal? (hash-ref event 'stage) stage)
                               (or (not field) (positive? (hash-ref event field 0)))))
          (hash-ref event 'module)) string<?))

;; linked-ids : hash? -> list?
;;   Include reused providers as well as newly compiled modules.
(define (linked-ids r)
  (map (lambda (path) (hash-ref (read-module-interface path) 'id)) (hash-ref r 'interfaces)))

;; snapshot : hash? -> hash?
;;   Include Wasm content, modification time, and the stable public interface.
(define (snapshot r)
  (for/hasheq ([path (in-list (cons (hash-ref r 'core) (hash-ref r 'interfaces)))])
    (define d (read-module-interface path))
    (define wasm (artifact-binary-path path d))
    (values (hash-ref d 'id) (list (artifact-file-digest wasm) (file-or-directory-modify-seconds wasm)
                                  (hash-ref d 'interface-hash)))))

;; changed : hash? hash? -> list?
;;   Name changed artifacts without hard-coding generated filenames.
(define (changed before after)
  (sort (for/list ([(id v) (in-hash after)] #:unless (equal? v (hash-ref before id #f))) (symbol->string id)) string<?))


;; build! : string? [path?] [path?] [list?] [list?] [path?] -> hash?
;;   Give the driver one store and the application, without per-library arguments.
(define (build! label [main root] [dest output] [options '()] [denied '()] [artifacts store])
  (define result (operation! label driver
                            (append (list "--dest" dest "--artifact-cache" artifacts)
                                    (if (member "--prefix" options) '() '("--prefix" "app"))
                                    options (list main)) denied))
  (set! latest result)
  result)

;; no-work! : hash? -> void?
;;   Check cache counters as well as actual executable output.
(define (no-work! result)
  (for ([field '(expansions compilerInvocations recoveries compilations assemblies links)])
    (check-equal? (hash-ref result field) 0 (symbol->string field))))

;; package-digests : path? -> hash?
;;   Detect writes to published inputs during recovery and linking.
(define (package-digests directory)
  (for/hash ([p (in-directory directory)] #:when (file-exists? p))
    (values (find-relative-path directory p) (artifact-file-digest p))))

;; catalog-digests : path? -> hash?
;;   The store is writable; only its published library packages are immutable.
(define (catalog-digests directory)
  (for/hasheq ([path (in-list (directory-list directory #:build? #t))]
               #:when (and (directory-exists? path) (string-prefix? (path->string (file-name-from-path path)) "libraries-")))
    (values (string->symbol (path->string (file-name-from-path path))) (package-digests path))))

;; browser! : string? hash? string? -> void?
;;   Save exact buffered messages and expected successful Wasm fetches.
(define (browser! label result text)
  (set! browsers (append browsers (list (hasheq 'case label 'host (hash-ref result 'host)
                                               'expected (list (string-append text "#<void>"))
                                               'wasmRequests (add1 (length (hash-ref result 'interfaces))))))))

(define-runtime-path mixed-repro "repro-mixed-phase-provider.rkt")
(define-runtime-path dormant-repro "repro-dormant-rackunit.rkt")

;; check-dormant! : hash? -> void?
;;   Expansion can see the test family, but its runtime graph contains only the parent.
(define (check-dormant! r)
  (check-equal? (sort (linked-ids r) symbol<?) '(app/main module-protocol))
  (check-false (for/or ([name (in-list (stage-ids r "compile" 'compilations))])
                 (regexp-match? #rx"rackunit|#74657374" name)))
  (for ([path (in-list (hash-ref r 'interfaces))])
    (define d (read-module-interface path))
    (check-false (regexp-match? #rx"rackunit|#74657374" (format "~s" (hash-ref d 'imports)))))
  (define index (read-build-index (hash-ref r 'artifactIndex)))
  (define child (hash-ref (hash-ref index 'modules) (module-id 'app/main '(test))))
  (check-false (hash-ref child 'runtime #f))
  (check-true (file-exists? (hash-ref child 'expansion)))
  (define d (read-expansion-interface (hash-ref child 'expansion)))
  (check-not-false (member 'rackunit/main (hash-ref d 'deferred-runtime-requires))))

(for ([fixture (in-list (list mixed-repro dormant-repro))]
      [label '("mixed" "dormant")]
      [text '("#t\n42\n" "42\n")])
  (test-case (format "~a repro agrees with native Racket and retains no-op artifacts" label)
    (define-values (status out err) (invoke (find-system-path 'exec-file) (list fixture)))
    (check-equal? status 0 err)
    (check-equal? out text)
    (check-equal? err "")
    (define main (build-path work label "main.rkt"))
    (put! main (file->string fixture))
    (define dest (build-path work (string-append label "-out")))
    (define cache (build-path work (string-append label "-store")))
    (define r (build! (string-append label "-cold") main dest '() '() cache))
    (check-run! r text)
    (define before (snapshot r))
    (define warm (build! (string-append label "-no-op") main dest '() '() cache))
    (no-work! warm)
    (check-equal? (snapshot warm) before)
    (check-run! warm text)
    (when (equal? label "dormant")
      (check-dormant! r)
      ;; Check actual files, including private build products, not only the link list.
      (define allowed (map car (hash->list before)))
      (for ([base (in-list (list cache dest))])
        (for ([p (in-directory base)] #:when (equal? (path-get-extension p) #".wri"))
          (check-not-false (member (hash-ref (read-module-interface p) 'id) allowed)))))
    (define b (build! (string-append label "-browser") main (build-path work (string-append label "-browser"))
                      '("--browser") '() cache))
    (browser! label b text)
    (when (equal? label "dormant") (check-dormant! b))))

(test-case "renames, prefixes, re-exports, and higher-phase exports retain native identity"
  (define main (build-path work "combinators/main.rkt"))
  (put! (build-path work "combinators/exports.rkt")
        "#lang racket/base\n(require racket/private/promise)\n(provide (rename-out [force drive] [delay defer]) (for-syntax delayer?))\n")
  (put! main "#lang racket/base\n(require (prefix-in p: \"exports.rkt\") (for-syntax racket/base))\n(define-syntax (recognized? stx) (datum->syntax stx (p:delayer? (syntax-local-value #'p:defer))))\n(displayln (recognized?))\n(displayln (p:drive (p:defer 42)))\n")
  (check-run! (build! "reexports" main (build-path work "combinators-out")) "#t\n42\n")
  (define native-promise (resolve-module-path 'racket/private/promise #f))
  (for ([spec (in-list (list `(file ,(path->string native-promise))
                             `(file ,(path->string (find-relative-path (path-only main) native-promise)))))]
        [label '("file-import" "relative-import")])
    (put! main (format "#lang racket/base\n(require (rename-in ~s [delay defer] [force drive]) (for-syntax racket/base))\n(define-syntax (recognized? stx) (datum->syntax stx (delayer? (syntax-local-value #'defer))))\n(displayln (recognized?))\n(displayln (drive (defer 43)))\n" spec))
    (check-run! (build! label main (build-path work (string-append label "-out"))) "#t\n43\n")))

(test-case "mixed-phase contract providers retain their native expansion helper"
  (define main (build-path work "contracts/main.rkt"))
  (put! main "#lang racket/base\n(require racket/contract racket/list (for-syntax racket/base))\n(define-syntax (has-host-helper? stx) (datum->syntax stx (procedure? check-tail-contract)))\n(define/contract (answer x) (-> integer? integer?) (+ x 2))\n(displayln (has-host-helper?))\n(displayln (answer 40))\n")
  (define r (build! "mixed-contract" main (build-path work "contracts-out")))
  (check-run! r "#t\n42\n")
  (define index (read-build-index (hash-ref r 'artifactIndex)))
  (define d (read-expansion-interface (hash-ref (hash-ref (hash-ref index 'modules) 'app/main) 'expansion)))
  ;; Even a native export query that selects an adapter is a cache input.
  (define native-list (get-compilation-bytecode-file (resolve-module-path 'racket/list #f)))
  (check-not-false (assoc (path->string native-list) (hash-ref d 'host-inputs))))

(test-case "host shifts retain native promises and same-spelling user bindings remain distinct"
  (define main (build-path work "shifts/main.rkt"))
  (put! (build-path work "shifts/user.rkt") "#lang racket/base\n(provide delay force)\n(define (delay x) (+ x 1))\n(define (force x) (+ x 2))\n")
  (put! main "#lang racket/base\n(require \"user.rkt\" (for-syntax racket/base racket/private/promise))\n(define-syntax (answer stx) (datum->syntax stx (force (delay 42))))\n(displayln (answer))\n(displayln (force (delay 42)))\n")
  (check-run! (build! "shift-and-shadow" main (build-path work "shifts-out")) "42\n45\n"))

(test-case "selecting a child restores its installed and owned runtime dependencies"
  (define main (build-path work "selected/main.rkt"))
  (put! (build-path work "selected/helper.rkt") "#lang racket/base\n(provide answer)\n(displayln 'helper-init)\n(define answer 42)\n")
  (put! main "#lang racket/base\n(displayln 'parent-init)\n(module+ test\n (require racket/bytes \"helper.rkt\")\n (displayln (bytes-join (list #\"a\" #\"b\") #\"-\"))\n (displayln answer))\n")
  (define r (build! "selected-test" main (build-path work "selected-out") '("--submodule" "test")))
  (check-run! r "parent-init\nhelper-init\na-b\n42\n")
  (check-not-false (member 'racket/bytes (linked-ids r)))
  (check-not-false (member 'app/helper (linked-ids r)))
  (define selected
    (for/first ([p (in-list (hash-ref r 'interfaces))]
                #:do [(define d (read-module-interface p))]
                #:when (eq? (hash-ref d 'id) (module-id 'app/main '(test)))) d))
  (define order (hash-ref selected 'initializations))
  (check-true (< (index-of order 'racket/bytes) (index-of order 'app/helper)))
  (define b (build! "selected-browser" main (build-path work "selected-browser") '("--browser" "--submodule" "test")))
  (browser! "selected" b "parent-init\nhelper-init\na-b\n42\n"))

(define main-text "#lang webracket/base\n(require \"value.rkt\" \"macros.rkt\")\n(displayln (answer))\n(displayln (macro-answer))\n")
;; value-text : integer? integer? -> string?
;;   Edit implementation and dormant tests independently in one module family.
(define (value-text n test-n)
  (format "#lang racket/base\n(require racket/private/promise)\n(provide answer)\n(define (answer) (force (delay ~a)))\n(module+ test (require rackunit) (check-equal? ~a ~a))\n" n test-n test-n))
(put! root main-text)
(put! (build-path source "value.rkt") (value-text 42 1))
(put! (build-path source "macros.rkt") "#lang racket/base\n(require racket/private/promise (for-syntax racket/base \"seed.rkt\"))\n(provide macro-answer)\n(define-syntax (macro-answer stx) (datum->syntax stx (if (delayer? (syntax-local-value #'delay)) seed -1)))\n")
(put! (build-path source "seed.rkt") "#lang racket/base\n(provide seed)\n(define seed 43)\n")
(set! expected "42\n43\n")
(define before #f)

(test-case "incremental baseline preserves the mixed host/runtime boundary"
  (define r (build! "incremental-cold"))
  (check-run! r expected)
  (set! before (snapshot r))
  (define warm (build! "incremental-no-op"))
  (no-work! warm)
  (check-run! warm expected)
  (check-equal? (snapshot warm) before))

(test-case "runtime implementation edit rebuilds only the changed module"
  (put! (build-path source "value.rkt") (value-text 44 1))
  (define r (build! "runtime-edit"))
  (check-equal? (stage-ids r "expand") '("app/value"))
  (check-equal? (stage-ids r "compile" 'compilations) '("app/value"))
  (check-equal? (changed before (snapshot r)) '("app/value"))
  (set! expected "44\n43\n")
  (check-run! r expected)
  (set! before (snapshot r)))

(test-case "compile-time implementation edit invalidates the macro consumer"
  (put! (build-path source "seed.rkt") "#lang racket/base\n(provide seed)\n(define seed 45)\n")
  (define r (build! "macro-edit"))
  (check-equal? (stage-ids r "expand") '("app/macros" "app/main" "app/seed"))
  (check-equal? (stage-ids r "compile" 'compilations) '("app/main"))
  (set! expected "44\n45\n")
  (check-run! r expected)
  (set! before (snapshot r)))

(test-case "dormant-test edit leaves every Wasm binary unchanged"
  (put! (build-path source "value.rkt") (value-text 44 2))
  (define r (build! "dormant-edit"))
  (check-equal? (stage-ids r "expand") '("app/value"))
  (check-equal? (hash-ref r 'compilations) 0)
  (check-equal? (hash-ref r 'assemblies) 0)
  (check-equal? (hash-ref r 'links) 0)
  (check-equal? (snapshot r) before)
  (check-run! r expected)
  (define warm (build! "dormant-edit-no-op"))
  (no-work! warm)
  (define b (build! "incremental-browser" root (build-path work "incremental-browser") '("--browser")))
  (browser! "incremental" b expected))

(define relocated (build-path work "published"))
(define denied '())
(define fresh (build-path work "fresh/main.rkt"))
(define index #f)
(define source-free #f)

(test-case "fresh compilation and recovery use only published expansion artifacts"
  (copy-directory/files output relocated)
  (set! index (read-build-index (build-path relocated "artifact-index.rktd")))
  (define unavailable (build-path work "app-unavailable"))
  (rename-file-or-directory source unavailable)
  (define host-source (resolve-module-path 'racket/private/promise #f))
  (define host-sources
    (cons host-source
          (for/list ([p (in-directory (path-only (resolve-module-path 'rackunit #f)))]
                     #:when (equal? (path-get-extension p) #".rkt")) p)))
  (set! compiled-host
        (for/list ([p (in-list host-sources)]
                    #:do [(define bytecode (get-compilation-bytecode-file p))]
                    #:when (file-exists? bytecode))
          (list (path->string p) (path->string bytecode))))
  (set! denied (append host-sources
                      (list source unavailable store output
                            (build-path repo "pkgs/webracket/promise.rkt") (build-path repo "pkgs/webracket/compiled/promise_rkt.zo"))))
  (put! fresh "#lang webracket/base\n(require app/value app/macros)\n(displayln (answer))\n(displayln (macro-answer))\n")
  (define options (list "--prefix" "consumer" "--artifact-index" (build-path relocated "artifact-index.rktd")))
  (define missing (hash-ref (hash-ref (hash-ref index 'modules) 'app/value) 'runtime))
  (define binary (artifact-binary-path missing (read-module-interface missing)))
  (rename-file-or-directory binary (path-replace-extension binary #".unavailable"))
  (define immutable (package-digests (build-path relocated "artifacts")))
  (set! source-free (build! "source-free-recovery" fresh (build-path work "fresh-out") options denied (build-path work "fresh-store")))
  (check-equal? (hash-ref source-free 'recoveries) 1)
  (check-equal? (stage-ids source-free "expand") '("consumer/main"))
  (check-equal? (stage-ids source-free "compile" 'compilations) '("app/value" "consumer/main"))
  (check-run! source-free expected)
  (check-false (for/or ([id (in-list (linked-ids source-free))])
                 (regexp-match? #rx"rackunit|#74657374" (symbol->string id))))
  (check-equal? (package-digests (build-path relocated "artifacts")) immutable)
  (define warm (build! "source-free-no-op" fresh (build-path work "fresh-out") options denied (build-path work "fresh-store")))
  (no-work! warm)
  (check-run! warm expected)
  (define binaries
    (for/list ([p (in-list (append (cons (hash-ref source-free 'core) (hash-ref source-free 'interfaces))
                                  (cons (hash-ref index 'core)
                                        (filter values (map (lambda (e) (hash-ref e 'runtime #f))
                                                            (hash-values (hash-ref index 'modules)))))))])
      (artifact-binary-path p (read-module-interface p))))
  (define c (build! "source-free-compile-only" fresh (build-path work "compile-only")
                    (append options '("--compile-only")) (append binaries denied) (build-path work "compile-store")))
  (check-equal? (hash-ref c 'links) 0)
  (check-equal? (stage-ids c "compile" 'compilations) '("consumer/main")))

(test-case "browser artifacts recover with dependency sources and producer caches denied"
  (define published (build-path work "browser-published"))
  (copy-directory/files (build-path work "incremental-browser") published)
  (define options (list "--prefix" "consumer" "--browser" "--artifact-index" (build-path published "artifact-index.rktd")))
  (define idx (read-build-index (build-path published "artifact-index.rktd")))
  (define p (hash-ref (hash-ref (hash-ref idx 'modules) 'app/value) 'runtime))
  (define binary (artifact-binary-path p (read-module-interface p)))
  (rename-file-or-directory binary (path-replace-extension binary #".unavailable"))
  (define b (build! "source-free-browser" fresh (build-path work "source-free-browser") options
                    (append denied (list (build-path work "incremental-browser"))) (build-path work "browser-store")))
  (check-equal? (hash-ref b 'recoveries) 1)
  (check-equal? (stage-ids b "expand") '("consumer/main"))
  (browser! "source-free" b expected))

(test-case "standalone linking reads no source or expansion artifacts"
  (define inputs-dir (build-path work "link-inputs"))
  (define inputs
    (for/list ([p (in-list (cons (hash-ref source-free 'core) (hash-ref source-free 'interfaces)))])
      (define d (read-module-interface p))
      (define dir (build-path inputs-dir (module-id-stem (hash-ref d 'id))))
      (make-directory* dir)
      (define copy (build-path dir (file-name-from-path p)))
      (copy-file p copy)
      (copy-file (artifact-binary-path p d) (build-path dir (hash-ref d 'wasm)))
      copy))
  (define r (operation! "runtime-only-link" linker
                        (append (list "--dest" (build-path work "linked") "--root" "consumer/main" "--runtime" (car inputs)) (cdr inputs))
                        (append denied (list relocated (path-only fresh) (build-path work "fresh-out") (build-path work "fresh-store")))))
  (check-run! r expected)
  (check-equal? (hash-ref r 'compilations) 0)
  (check-equal? (hash-ref r 'assemblies) 0))

(call-with-output-file (build-path work "results.json")
  (lambda (out) (write-json (hasheq 'operations operations 'browsers browsers) out) (newline out)) #:exists 'replace)
(printf "RESULTS ~a\n" (build-path work "results.json"))
