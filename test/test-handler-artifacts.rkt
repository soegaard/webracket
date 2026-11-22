#lang racket

(require json rackunit racket/runtime-path racket/linklet syntax/modresolve compiler/compilation-path
         "../pkgs/webracket-lib/compiler/module-artifact.rkt"
         "../pkgs/webracket-lib/compiler/expansion-artifact.rkt"
         "../pkgs/webracket-lib/compiler/build-modules.rkt")

(define-runtime-path repo "..")
(define driver (build-path repo "pkgs/webracket-lib/compiler/build-modules.rkt"))
(define linker (build-path repo "pkgs/webracket-lib/compiler/link-modules.rkt"))
(define worker (build-path repo "test/module-artifact-worker.rkt"))
(define work (simplify-path (make-temporary-file "handler-artifacts-~a" 'directory (build-path repo "local"))))
(define installed (build-path work "installed"))
(define collection (build-path installed "handler-fixture"))
(define source (build-path work "app"))
(define root (build-path source "main.rkt"))
(define output (build-path work "output"))
(define store (build-path work "store"))
(define operations '())
(define browsers '())
(define latest #f)
(define expected "child-init\nruntime-init\ninherited-init\nextra-init\nruntime-caught\nmacro-caught\nphase-caught\nchild-caught\ninherited-caught\nextra-caught\n")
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
  (unless (zero? status) (error 'handler-test "~a: ~a~a" label out err))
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
                            (append (list "--dest" dest "--prefix" "app" "--artifact-cache" artifacts) options (list main)) denied))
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
                                               'wasmRequests (add1 (length (hash-ref result 'interfaces
                                                                                     (lambda () (hash-ref result 'modules))))))))))

(define-runtime-path repro "repro-select-handler-import.rkt")
(define-runtime-path semantics "fixture-handler-semantics.rkt")

(for ([fixture (in-list (list repro semantics))] [label '("repro" "semantics")])
  (test-case (format "~a agrees with native Racket, including exact output" label)
    (define-values (status out err) (invoke (find-system-path 'exec-file) (list fixture)))
    (check-equal? status 0 err)
    (check-equal? err "")
    (when (eq? fixture repro) (check-equal? out "caught\n"))
    (define main (build-path work label "main.rkt"))
    (put! main (file->string fixture))
    (check-run! (build! label main (build-path work (string-append label "-out"))) out)
    (define b (build! (string-append label "-browser") main
                      (build-path work (string-append label "-browser")) '("--browser")))
    (browser! label b out)))

(test-case "parent/submodule initialization repro agrees with native Racket without handlers"
  (define directory (build-path work "initialization-order"))
  (define main (build-path directory "main.rkt"))
  (put! main "#lang racket/base\n(require \"lib.rkt\" (submod \"lib.rkt\" child) (submod \"lib.rkt\" inherited))\n")
  (put! (build-path directory "lib.rkt")
        "#lang racket/base\n(require \"dep.rkt\")\n(module child racket/base (displayln 'child))\n(module* inherited #f (displayln 'inherited))\n")
  (put! (build-path directory "dep.rkt") "#lang racket/base\n(displayln 'dependency)\n")
  (define-values (status out err) (invoke (find-system-path 'exec-file) (list main)))
  (check-equal? status 0 err)
  (check-equal? err "")
  (check-equal? out "child\ndependency\ninherited\n")
  (define r (build! "initialization-order" main (build-path work "initialization-out")))
  (check-run! r out)
  (define index (read-build-index (hash-ref r 'artifactIndex)))
  (define d (read-expansion-interface (hash-ref (hash-ref (hash-ref index 'modules) 'app/main) 'expansion)))
  (check-not-false (member '(0 app/lib) (hash-ref d 'requires)))
  (check-false (member '(0 app/lib) (hash-ref d 'initialization-requires))))

(test-case "shifted installed-library discovery works without sources or exception handlers"
  (define library (build-path installed "handler-phase-only"))
  (define hidden (build-path work "phase-only-unavailable"))
  (define main (build-path work "phase-only/main.rkt"))
  (define fresh (build-path work "phase-only-fresh/main.rkt"))
  (define text "#lang racket/base\n(require (for-meta -1 handler-phase-only))\n(displayln (answer))\n")
  (put! (build-path library "main.rkt")
        "#lang racket/base\n(require (for-syntax racket/base))\n(begin-for-syntax (provide answer) (define (answer) 42))\n")
  (put! main text)
  (put! fresh text)
  (define out (build-path work "phase-only-out"))
  (check-run! (build! "phase-only-present" main out) "42\n")
  (rename-file-or-directory library hidden)
  (dynamic-wind
    void
    (lambda ()
      (define r (build! "phase-only-source-free" fresh (build-path work "phase-only-fresh-out")
                        '("--artifact-only") (list library hidden out (path-only main))))
      (check-run! r "42\n")
      (check-equal? (stage-ids r "compile" 'compilations) '("app/main")))
    (lambda () (rename-file-or-directory hidden library))))

(define main-text
  "#lang racket/base\n(require handler-fixture\n (only-in (submod handler-fixture child) child)\n (only-in (submod handler-fixture inherited) inherited)\n (only-in (submod handler-fixture extra) extra)\n (for-meta -1 handler-fixture/phases))\n(displayln (answer))\n(displayln (guarded-answer))\n(displayln (phase-answer))\n(displayln (child))\n(displayln (inherited))\n(displayln (extra))\n")
(define library-text
  "#lang racket/base\n(require \"runtime.rkt\" \"macros.rkt\")\n(provide answer guarded-answer)\n(module child racket/base\n (provide child)\n (displayln 'child-init)\n (define (child) (with-handlers* ([symbol? (lambda (_) 'child-caught)]) (raise 'boom))))\n(module* inherited #f\n (provide inherited)\n (displayln 'inherited-init)\n (define (inherited) (with-handlers ([symbol? (lambda (_) 'inherited-caught)]) (raise 'boom))))\n(module+ extra\n (provide extra)\n (displayln 'extra-init)\n (define (extra) (with-handlers ([symbol? (lambda (_) 'extra-caught)]) (raise 'boom))))\n")
;; runtime-text : symbol? -> string?
;;   Change implementation without changing the runtime interface.
(define (runtime-text value)
  (format "#lang racket/base\n(provide answer)\n(displayln 'runtime-init)\n(define (answer) (with-handlers ([exn:fail? (lambda (_) '~a)]) (error 'probe \"expected\")))\n" value))
;; macro-text : symbol? -> string?
;;   Exercise native host handlers and handlers emitted by the same transformer.
(define (macro-text value)
  (format "#lang racket/base\n(require (for-syntax racket/base))\n(provide guarded-answer)\n(define-syntax (guarded-answer stx)\n (define value (with-handlers ([symbol? (lambda (_) '~a)]) (raise 'host)))\n (with-syntax ([value (datum->syntax stx value)])\n  #'(with-handlers ([symbol? (lambda (_) 'value)]) (raise 'runtime))))\n" value))
(put! root main-text)
(put! (build-path collection "main.rkt") library-text)
(put! (build-path collection "runtime.rkt") (runtime-text 'runtime-caught))
(put! (build-path collection "macros.rkt") (macro-text 'macro-caught))
(put! (build-path collection "phases.rkt")
      "#lang racket/base\n(require (for-syntax racket/base))\n(begin-for-syntax\n (provide phase-answer)\n (define (phase-answer) (with-handlers ([symbol? (lambda (_) 'phase-caught)]) (raise 'boom))))\n")
(define before #f)

(test-case "library, macro, selected phase, module, module*, and module+ handlers execute"
  (define-values (status out err) (invoke (find-system-path 'exec-file) (list root)))
  (check-equal? status 0 err)
  (check-equal? err "")
  (check-equal? out expected)
  (define r (build! "library-cold"))
  (check-run! r expected)
  (set! before (snapshot r)))

(test-case "no-op builds do no work and preserve artifact bytes and timestamps"
  (define r (build! "library-no-op"))
  (no-work! r)
  (check-equal? (snapshot r) before)
  (check-run! r expected))

(test-case "handler implementation edits rebuild only their module"
  (put! (build-path collection "runtime.rkt") (runtime-text 'runtime-edited))
  (define r (build! "implementation-edit"))
  (check-equal? (stage-ids r "expand") '("handler-fixture/runtime"))
  (check-equal? (stage-ids r "compile" 'compilations) '("handler-fixture/runtime"))
  (check-equal? (changed before (snapshot r)) '("handler-fixture/runtime"))
  (set! expected (string-replace expected "runtime-caught" "runtime-edited"))
  (check-run! r expected)
  (set! before (snapshot r)))

(test-case "transformer edits rebuild the affected consumer while preserving the core"
  (put! (build-path collection "macros.rkt") (macro-text 'macro-edited))
  (define r (build! "macro-edit"))
  (check-equal? (stage-ids r "compile" 'compilations) '("app/main"))
  (check-equal? (changed before (snapshot r)) '("app/main"))
  (set! expected (string-replace expected "macro-caught" "macro-edited"))
  (check-run! r expected)
  (define warm (build! "macro-edit-no-op"))
  (no-work! warm)
  (check-equal? (snapshot warm) (snapshot r))
  (check-run! warm expected)
  (define b (build! "library-browser" root (build-path work "browser") '("--browser")))
  (browser! "library" b expected))

(define relocated (build-path work "published"))
(define denied '())
(define fresh (build-path work "fresh/main.rkt"))

(test-case "fresh compilation uses published artifacts with dependency sources and producer caches denied"
  (make-directory* relocated)
  (for ([dir (in-list (directory-list store #:build? #t))]
        #:when (string-prefix? (path->string (file-name-from-path dir)) "libraries-"))
    (copy-directory/files dir (build-path relocated (file-name-from-path dir))))
  (define unavailable (build-path work "installed-unavailable"))
  (rename-file-or-directory installed unavailable)
  (define host-source (resolve-module-path 'racket/private/more-scheme #f))
  (define bytecode (get-compilation-bytecode-file host-source))
  (check-true (file-exists? bytecode))
  (set! compiled-host (list (list (path->string host-source) (path->string bytecode))))
  (set! denied (list installed unavailable store output source host-source))
  (define immutable (catalog-digests relocated))
  (put! fresh main-text)
  (define r (build! "source-free" fresh (build-path work "fresh-out") '("--artifact-only") denied relocated))
  (check-equal? (stage-ids r "expand") '("app/main"))
  (check-equal? (stage-ids r "compile" 'compilations) '("app/main"))
  (check-run! r expected)
  (define warm (build! "source-free-no-op" fresh (build-path work "fresh-out") '("--artifact-only") denied relocated))
  (no-work! warm)
  (check-equal? (snapshot r) (snapshot warm))
  (check-run! warm expected)
  (define b (build! "source-free-browser" fresh (build-path work "fresh-browser") '("--artifact-only" "--browser") denied relocated))
  (browser! "source-free" b expected)
  (check-equal? (catalog-digests relocated) immutable))

(test-case "missing handler Wasm recovers from native expansion artifacts, including phases and submodules"
  (define r (build! "before-recovery" fresh (build-path work "fresh-out") '("--artifact-only") denied relocated))
  (define browser-result (findf (lambda (op) (equal? (hash-ref op 'case) "source-free-browser")) operations))
  (define recovery-ids
    (sort (filter (lambda (id)
                    (or (eq? id 'handler-fixture/runtime)
                        (and (eq? (module-id-file id) 'handler-fixture/phases)
                             (not (zero? (module-id-phase id))))
                        (and (eq? (module-id-file id) 'handler-fixture/main)
                             (pair? (module-id-submodules id)))))
                  (linked-ids r)) symbol<?))
  (check-equal? (length recovery-ids) 5)
  (define binaries
    (for*/list ([result (in-list (list r browser-result))]
                [id (in-list recovery-ids)])
      (define modules (hash-ref (read-build-index (hash-ref result 'libraryIndex)) 'modules))
      (define file (hash-ref (hash-ref modules id) 'runtime))
      (define binary (artifact-binary-path file (read-module-interface file)))
      (rename-file-or-directory binary (path-replace-extension binary #".unavailable"))
      binary))
  (define immutable (catalog-digests relocated))
  (define recovered (build! "source-free-recovery" fresh (build-path work "recovered") '("--artifact-only") (append binaries denied) relocated))
  (check-equal? (hash-ref recovered 'recoveries) (length recovery-ids))
  (check-equal? (stage-ids recovered "compile" 'compilations) (sort (cons "app/main" (map symbol->string recovery-ids)) string<?))
  (check-run! recovered expected)
  (define warm (build! "recovery-no-op" fresh (build-path work "recovered") '("--artifact-only") (append binaries denied) relocated))
  (no-work! warm)
  (check-equal? (snapshot warm) (snapshot recovered))
  (check-run! warm expected)
  (define b (build! "recovery-browser" fresh (build-path work "recovered-browser") '("--artifact-only" "--browser") (append binaries denied) relocated))
  ;; Native report decoding is target-independent and was cached by the Node
  ;; recovery. Browser Wasm still has to be compiled for each missing module.
  (check-equal? (hash-ref b 'recoveries) 0)
  (check-equal? (stage-ids b "recover") (map symbol->string recovery-ids))
  (check-equal? (stage-ids b "compile" 'compilations) (sort (cons "app/main" (map symbol->string recovery-ids)) string<?))
  (check-true (for/and ([event (in-list (hash-ref b 'events))]
                       #:when (equal? (hash-ref event 'stage) "recover"))
                (hash-ref event 'recoveryCacheHit)))
  (browser! "recovered" b expected)
  (define browser-warm (build! "browser-recovery-no-op" fresh (build-path work "recovered-browser")
                               '("--artifact-only" "--browser") (append binaries denied) relocated))
  (no-work! browser-warm)
  (check-equal? (snapshot browser-warm) (snapshot b))
  (check-equal? (catalog-digests relocated) immutable))

(test-case "linking needs only runtime interfaces and Wasm"
  (define link-inputs (build-path work "link-inputs"))
  (make-directory* link-inputs)
  (define inputs
    (for/list ([p (in-list (cons (hash-ref latest 'core) (hash-ref latest 'interfaces)))])
      (define d (read-module-interface p))
      (define dir (build-path link-inputs (module-id-stem (hash-ref d 'id))))
      (make-directory* dir)
      (define copy (build-path dir (file-name-from-path p)))
      (copy-file p copy)
      (copy-file (artifact-binary-path p d) (build-path dir (hash-ref d 'wasm)))
      copy))
  (define b (operation! "runtime-only-link" linker
                       (append (list "--dest" (build-path work "linked") "--root" "app/main" "--runtime" (car inputs)) (cdr inputs))
                       (append denied (list relocated (path-only fresh) (build-path work "recovered")
                                            (build-path work "recovered-browser") (build-path work "fresh-browser")))))
  (check-equal? (hash-ref b 'compilations) 0)
  (check-equal? (hash-ref b 'assemblies) 0)
  (browser! "runtime-only-link" b expected))

(call-with-output-file (build-path work "results.json")
  (lambda (out) (write-json (hasheq 'operations operations 'browsers browsers) out) (newline out)) #:exists 'replace)
(printf "RESULTS ~a\n" (build-path work "results.json"))
