#lang racket

(require json rackunit racket/runtime-path syntax/modresolve compiler/compilation-path
         "../pkgs/webracket-lib/compiler/module-artifact.rkt"
         "../pkgs/webracket-lib/compiler/expansion-artifact.rkt"
         "../pkgs/webracket-lib/compiler/build-modules.rkt")

(define-runtime-path repo "..")
(define-runtime-path repro "repro-host-reexport-ownership")
(define driver (build-path repo "pkgs/webracket-lib/compiler/build-modules.rkt"))
(define worker (build-path repo "test/module-artifact-worker.rkt"))
(define host-worker (build-path repo "test/native-host-resolution-worker.rkt"))
(define work (simplify-path (make-temporary-file "host-reexport-ownership-~a" 'directory (build-path repo "local"))))
(define source (build-path work "source"))
(define output (build-path work "output"))
(define store (build-path work "store"))
(define operations '())
(define browsers '())
(define latest #f)
(define expansion-checks '())
(define compiled-host (make-parameter '()))
(copy-directory/files repro source)

;; put! : path? string? -> void?
;;   Keep controlled inputs and complete receipts inside the run directory.
(define (put! path text)
  (make-directory* (path-only path))
  (display-to-file text path #:exists 'replace))

;; invoke : path-string? list? -> (values integer? string? string?)
;;   Capture actual output from an isolated process using the repository packages.
(define (invoke executable args)
  (define out (open-output-string))
  (define err (open-output-string))
  (define status
    (parameterize ([current-directory repo] [current-output-port out] [current-error-port err]
                   [current-environment-variables (environment-variables-copy (current-environment-variables))])
      (putenv "WEBRACKET_COMPILE_SERVER" "0")
      (putenv "PLTCOLLECTS" (format "~a:~a:" source (build-path repo "pkgs")))
      (apply system*/exit-code executable (map (lambda (v) (if (path? v) (path->string v) v)) args))))
  (values status (get-output-string out) (get-output-string err)))

;; build! : string? path? path? [list?] [list?] [path?] [regexp?] -> (or/c hash? #f)
;;   Check expected failures or record separate expansion, compilation, and linking work.
(define (build! label main dest [options '()] [denied '()] [cache store] [failure #f])
  ; Defaults: Node, accessible dependencies, shared cache, and successful compilation.
  (define guard (build-path work (string-append label ".guard.rktd")))
  (put! guard (format "~s" (hasheq 'denied (map path->string denied) 'compiled-host (compiled-host))))
  (define start (current-inexact-milliseconds))
  (define-values (status out err)
    (invoke (find-system-path 'exec-file)
            (append (if (null? (compiled-host)) '("-y") '()) (list worker driver guard "--dest" dest "--artifact-cache" cache)
                    (if (member "--prefix" options) '() '("--prefix" "app")) options (list main))))
  (put! (build-path work (string-append label ".log")) (string-append out err))
  (cond
    [failure
     (check-not-equal? status 0)
     (check-regexp-match failure (string-append out err))
     #f]
    [else
     (unless (zero? status) (error 'host-reexport-test "~a: ~a~a" label out err))
     (check-equal? err "")
     (define r (hash-set* (string->jsexpr out) 'case label 'wallMilliseconds (- (current-inexact-milliseconds) start)))
     (set! operations (append operations (list r)))
     (printf "~a: ~a ms; expand ~a, compile ~a, assemble ~a, link ~a\n"
             label (hash-ref r 'milliseconds) (hash-ref r 'expansions)
             (hash-ref r 'compilations) (hash-ref r 'assemblies) (hash-ref r 'links))
     (flush-output)
     r]))

;; check-run! : hash? string? -> void?
;;   Verify values, initialization order, and the absence of runtime errors.
(define (check-run! result expected)
  (define-values (status out err) (invoke (find-executable-path "node") (list (hash-ref result 'host))))
  (check-equal? status 0 err)
  (check-equal? err "")
  (check-equal? out (string-append expected "#<void>\n")))

;; no-work! : hash? -> void?
;;   A cached build must perform no compilation stages, regardless of elapsed time.
(define (no-work! result)
  (for ([key '(expansions recoveries compilerInvocations compilations assemblies links)])
    (check-equal? (hash-ref result key) 0 (symbol->string key))))

;; snapshot : hash? -> hash?
;;   Compare binary contents, timestamps, and interfaces without generated names.
(define (snapshot result)
  (for/hasheq ([p (in-list (cons (hash-ref result 'core) (hash-ref result 'interfaces)))])
    (define d (read-module-interface p))
    (define binary (artifact-binary-path p d))
    (values (hash-ref d 'id) (list (artifact-file-digest binary) (file-or-directory-modify-seconds binary)
                                  (hash-ref d 'interface-hash)))))

;; browser! : string? hash? string? -> void?
;;   Save exact messages and fetch counts for the Chrome checker.
(define (browser! label result expected)
  (set! browsers (append browsers (list (hasheq 'case label 'host (hash-ref result 'host)
                                               'expected (list (string-append expected "#<void>"))
                                               'wasmRequests (add1 (length (hash-ref result 'interfaces))))))))

;; expansion-catalog : path? -> hash?
;;   Locate completed expansion generations without relying on generated filenames.
(define (expansion-catalog directory)
  (for/fold ([catalog (hasheq)]) ([p (in-directory directory)]
                                #:when (equal? (path-get-extension p) #".wre"))
    (define d (read-expansion-interface p))
    (hash-set catalog (hash-ref d 'id) p)))

;; expansion-closure : hash? symbol? -> (listof path?)
;;   Select dependency families without unrelated consumers of the target module.
(define (expansion-closure catalog root)
  (define seen (make-hasheq))
  ;; visit : symbol? -> void?
  ;;   Include each dependency and its compiled-directory family exactly once.
  (define (visit id)
    (unless (hash-ref seen id #f)
      (hash-set! seen id #t)
      (define d (read-expansion-interface (hash-ref catalog id)))
      (for-each visit (hash-ref d 'family-members))
      (for ([row (in-list (hash-ref d 'requires))]) (visit (cadr row)))))
  (visit root)
  (map (lambda (id) (hash-ref catalog id)) (sort (hash-keys seen) symbol<?)))

;; publish-expansions! : (listof path?) path? -> (listof path?)
;;   Copy only portable interfaces and compiled directories, excluding private reports.
(define (publish-expansions! paths directory)
  (make-directory* directory)
  (for/list ([path (in-list paths)])
    (define d (read-expansion-interface path))
    (define target (build-path directory (file-name-from-path path)))
    (copy-file path target #t)
    (copy-file (expansion-binary-path path d) (build-path directory (hash-ref d 'directory)) #t)
    target))

;; host-operation! : string? hash? (listof path?) list? -> hash?
;;   Check recorded native ownership with unavailable producers in a fresh process.
(define (host-operation! label config denied bytecode)
  (define config-file (build-path work (string-append label ".config.rktd")))
  (define guard-file (build-path work (string-append label ".guard.rktd")))
  (put! config-file (format "~s" config))
  (put! guard-file (format "~s" (hasheq 'entry 'body 'denied (map path->string denied) 'compiled-host bytecode)))
  (define-values (status out err)
    (invoke (find-system-path 'exec-file) (list worker host-worker guard-file config-file)))
  (put! (build-path work (string-append label ".log")) (string-append out err))
  (unless (zero? status) (error 'host-operation! "~a: ~a~a" label out err))
  (check-equal? err "")
  (define result (string->jsexpr out))
  (set! expansion-checks (append expansion-checks (list (hash-set result 'case label))))
  result)

(for ([name '("facade" "planet" "blame")]
      [module-name '(setup/dirs planet/config racket/contract/private/blame)])
  (test-case (format "the exact ~a repro publishes a valid expansion artifact" name)
    (define main (build-path source (string-append name ".rkt")))
    (define-values (native-status native-out native-err) (invoke (find-system-path 'exec-file) (list main)))
    (check-equal? native-status 0 native-err)
    (check-equal? native-out "#t\n")
    (check-equal? native-err "")
    (define cache (build-path work (string-append name "-store")))
    (define dest (build-path work (string-append name "-output")))
    (define started (current-inexact-milliseconds))
    (define-values (status out err)
      (invoke (find-system-path 'exec-file)
              (list "-y" driver "--dest" dest "--artifact-cache" cache "--prefix" "app" main)))
    (put! (build-path work (string-append name ".log")) (string-append out err))
    ;; Some installed libraries have separate runtime limitations.
    ;; This check requires successful expansion, not a successful Wasm build.
    (define catalog
      (for/fold ([catalog (expansion-catalog cache)]) ([(id path) (in-hash (expansion-catalog dest))])
        (hash-set catalog id path)))
    (define id (string->symbol (string-append "app/" name)))
    (check-true (hash-has-key? catalog id) (string-append out err))
    (when (hash-has-key? catalog id)
      (define d (read-expansion-interface (hash-ref catalog id)))
      (cond
        [(equal? name "blame")
         (check-equal? (assoc module-name (hash-ref d 'host-resolutions))
                       (list module-name module-name))
         (check-false (member (list 0 module-name) (hash-ref d 'requires)))
         (check-false (member (list 0 module-name) (hash-ref d 'runtime-require-order)))
         (check-equal? status 0 err)
         (define result (string->jsexpr out))
         (check-run! result native-out)
         (for ([path (in-list (hash-ref result 'interfaces))])
           (check-false (regexp-match? #rx"^racket/contract($|/)"
                          (symbol->string (hash-ref (read-module-interface path) 'id)))))]
        [else (check-not-false (member (list 0 module-name) (hash-ref d 'requires)))])
      (define-values (report descriptor metrics)
        (compile-expansion-artifact main (string->symbol (string-append "fresh/" name))
          (build-path work (string-append name "-closed"))
          (hash-values (hash-remove catalog id)) (hasheq) (hasheq)))
      (check-equal? (hash-ref metrics 'expansionOutput) "")
      (check-true (file-exists? (hash-ref metrics 'expansionInterface)))
      (set! expansion-checks
        (append expansion-checks (list (hasheq 'case name 'nativeOutput native-out 'expanded #t
          'closedCatalogExpanded #t 'fullBuildExitCode status 'fullBuildDiagnostic err
          'wallMilliseconds (- (current-inexact-milliseconds) started)
          'expansionMilliseconds (hash-ref metrics 'expansionMilliseconds)))))
      (when (equal? name "blame")
        ;; Runtime erasure removes blame's native graph. Materialize pretty's
        ;; expansion artifacts explicitly to retain the host ownership check
        ;; without requiring native contract initialization in a Wasm program.
        (define pretty-source (build-path source "pretty-host.rkt"))
        (define pretty-output (build-path work "pretty-host-output"))
        (put! pretty-source "#lang webracket/base\n(require racket/pretty)\n(displayln #t)\n")
        (define-values (_pretty-status pretty-out pretty-err)
          (invoke (find-system-path 'exec-file)
                  (list "-y" driver "--dest" pretty-output "--artifact-cache" cache "--prefix" "app" pretty-source)))
        (put! (build-path work "pretty-host.log") (string-append pretty-out pretty-err))
        (define host-catalog (expansion-catalog cache))
        (check-true (hash-has-key? host-catalog 'racket/pretty) (string-append pretty-out pretty-err))
        (define dependencies (expansion-closure host-catalog 'racket/pretty))
        (define for-data (read-expansion-interface (hash-ref host-catalog 'racket/private/for)))
        (check-equal? (assoc "fixnum.rkt" (hash-ref for-data 'host-resolutions))
                      '("fixnum.rkt" racket/private/fixnum))
        (check-not-false (member (hash-ref host-catalog 'racket/private/fixnum) dependencies))
        (define published (publish-expansions! dependencies (build-path work "blame-dependencies")))
        (define native-source (resolve-module-path module-name #f))
        (define native-helpers (map (lambda (name) (resolve-module-path name #f))
                                    '(racket/private/for racket/private/fixnum)))
        (define bytecode
          ;; The compiler itself imports blame while loading its host libraries.
          ;; Allow that native bytecode when recovery denies the producer source.
          (for/list ([path (in-list (cons native-source native-helpers))])
            (define compiled (get-compilation-bytecode-file path))
            (check-true (file-exists? compiled))
            (list (path->string path) (path->string compiled))))
        (define denied (append (list source cache dest pretty-output) native-helpers))
        (define canonical-output (build-path work "blame-canonical"))
        (define config (hasheq 'operation 'expand 'source (path->string native-source) 'id module-name
                               'dest (path->string canonical-output) 'interfaces (map path->string published)))
        (define fresh (host-operation! "blame-canonical-source-free" config denied bytecode))
        (check-equal? (hash-ref fresh 'expansions) 1)
        (check-equal? (hash-ref fresh 'expansionOutput) "")
        (define warm (host-operation! "blame-canonical-cached" config denied bytecode))
        (check-equal? (hash-ref warm 'expansions) 0)
        (check-equal? (hash-ref warm 'reportHash) (hash-ref fresh 'reportHash))
        (define family (publish-expansions! (hash-values (expansion-catalog canonical-output))
                                            (build-path work "blame-published")))
        (define interface
          (findf (lambda (p) (eq? (hash-ref (read-expansion-interface p) 'id) module-name)) family))
        (define recovery (hasheq 'operation 'recover 'interface (path->string interface)
                                 'interfaces (map path->string (append family published))
                                 'dest (path->string (build-path work "blame-recovery-cache"))))
        (define recovery-denied (append (list native-source canonical-output) denied))
        (define recovered (host-operation! "blame-report-source-free" recovery recovery-denied bytecode))
        (check-equal? (hash-ref recovered 'recoveries) 1)
        (check-equal? (hash-ref recovered 'reportHash) (hash-ref fresh 'reportHash))
        (define cached (host-operation! "blame-report-cached" recovery recovery-denied bytecode))
        (check-equal? (hash-ref cached 'recoveries) 0)
        (check-equal? (hash-ref cached 'reportHash) (hash-ref fresh 'reportHash))))))

(define diamond (build-path source "diamond"))
(define main (build-path diamond "main.rkt"))
(define options '("--alias" "setup/cross-system" "app/bridge"))
(define expected "value-init\nbridge-init\nfacade-init\n#t\n42\n")

;; stage-ids : hash? -> list?
;;   Name only modules that actually ran the Wasm compiler.
(define (stage-ids result)
  (sort (for/list ([event (in-list (hash-ref result 'events))]
                   #:when (and (equal? (hash-ref event 'stage) "compile")
                               (positive? (hash-ref event 'compilations 0))))
          (hash-ref event 'module)) string<?))

;; dormant! : hash? -> void?
;;   Preserve test expansion metadata without executing or emitting its code.
(define (dormant! result)
  (define index (read-build-index (hash-ref result 'artifactIndex)))
  (define child (hash-ref (hash-ref index 'modules) (module-id 'app/facade '(test))))
  (check-false (hash-ref child 'runtime #f))
  (check-true (file-exists? (hash-ref child 'expansion)))
  (for ([p (in-list (hash-ref result 'interfaces))])
    (check-false (regexp-match? #rx"rackunit|#74657374" (symbol->string (hash-ref (read-module-interface p) 'id))))))

(test-case "native host use and an artifact re-export diamond coexist"
  (set! latest (build! "diamond-cold" main output options))
  (check-run! latest expected)
  (dormant! latest)
  (define before (snapshot latest))
  (define warm (build! "diamond-no-op" main output options))
  (no-work! warm)
  (check-equal? (snapshot warm) before)
  (check-run! warm expected)
  (define b (build! "diamond-browser" main (build-path work "browser") (cons "--browser" options)))
  (check-equal? (stage-ids b) '("app/bridge" "app/facade" "app/main" "app/value"))
  (dormant! b)
  (browser! "diamond" b expected))

(test-case "implementation-only edits rebuild the defining module"
  (define before (snapshot latest))
  (define path (build-path diamond "value.rkt"))
  (put! path (string-replace (file->string path) "42" "43"))
  (set! expected (string-replace expected "42" "43"))
  (set! latest (build! "implementation-edit" main output options))
  (check-run! latest expected)
  (check-equal? (stage-ids latest) '("app/value"))
  (define after (snapshot latest))
  (for ([(id state) (in-hash before)] #:unless (eq? id 'app/value))
    (check-equal? (hash-ref after id) state))
  (check-equal? (last (hash-ref before 'app/value)) (last (hash-ref after 'app/value)))
  (no-work! (build! "edited-no-op" main output options)))

(test-case "dormant edits preserve all Wasm and actual output"
  (define before (snapshot latest))
  (define path (build-path diamond "facade.rkt"))
  (put! path (string-replace (file->string path) "(answer) 42" "(answer) 43"))
  (set! latest (build! "dormant-edit" main output options))
  (check-equal? (stage-ids latest) '())
  (check-equal? (snapshot latest) before)
  (check-run! latest expected)
  (dormant! latest))

(test-case "re-export artifacts recover without dependency sources or producer caches"
  (define browser-output (build-path work "edited-browser"))
  (build! "edited-browser" main browser-output (cons "--browser" options))
  (define published (build-path work "published"))
  (copy-directory/files output published)
  (define index-path (build-path published "artifact-index.rktd"))
  (define index (read-build-index index-path))
  (define lib (hash-ref (hash-ref (hash-ref index 'modules) 'app/value) 'runtime))
  (define binary (artifact-binary-path lib (read-module-interface lib)))
  (rename-file-or-directory binary (path-replace-extension binary #".unavailable"))
  (define hidden (build-path work "source-unavailable"))
  (rename-file-or-directory source hidden)
  (define fresh (build-path work "fresh/main.rkt"))
  (put! fresh "#lang webracket/base\n(require \"../app/facade.rkt\")\n(displayln (host-ready?))\n(displayln (answer))\n")
  (define recovery-options (append '("--prefix" "consumer" "--artifact-only")
                                  (list "--artifact-index" index-path) options))
  (define cache (build-path work "recovery-store"))
  (define host-sources (map (lambda (name) (resolve-module-path name #f))
                            '(setup/dirs setup/private/dirs setup/cross-system)))
  (define bytecode
    (for/list ([path (in-list host-sources)])
      (define compiled (get-compilation-bytecode-file path))
      (check-true (file-exists? compiled))
      (list (path->string path) (path->string compiled))))
  (define denied (append host-sources (list source hidden output store (build-path published ".build-cache"))))
  (parameterize ([compiled-host bytecode])
    (define r (build! "source-free" fresh (build-path work "recovered") recovery-options denied cache))
    (check-equal? (hash-ref r 'recoveries) 1)
    (check-equal? (stage-ids r) '("app/value" "consumer/main"))
    (check-run! r expected)
    (dormant! r)
    (no-work! (build! "source-free-no-op" fresh (build-path work "recovered") recovery-options denied cache))
    (define browser-published (build-path work "browser-published"))
    (copy-directory/files browser-output browser-published)
    (define browser-index (build-path browser-published "artifact-index.rktd"))
    (define browser-value
      (hash-ref (hash-ref (hash-ref (read-build-index browser-index) 'modules) 'app/value) 'runtime))
    (define browser-binary (artifact-binary-path browser-value (read-module-interface browser-value)))
    (rename-file-or-directory browser-binary (path-replace-extension browser-binary #".unavailable"))
    (define browser-options
      (append '("--prefix" "consumer" "--artifact-only" "--browser")
              (list "--artifact-index" browser-index) options))
    (define b (build! "source-free-browser" fresh (build-path work "recovered-browser") browser-options
                     (append (list browser-output (build-path browser-published ".build-cache")) denied)
                     (build-path work "recovery-browser-store")))
    (check-equal? (hash-ref b 'recoveries) 1)
    (check-equal? (stage-ids b) '("app/value" "consumer/main"))
    (dormant! b)
    (browser! "source-free" b expected)))

(define results (build-path work "results.json"))
(call-with-output-file results
  (lambda (out) (write-json (hasheq 'operations operations 'expansionChecks expansion-checks 'browsers browsers) out))
  #:exists 'replace)
(printf "RESULTS ~a\n" results)
