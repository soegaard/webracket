#lang racket

(require json rackunit racket/runtime-path syntax/modresolve compiler/compilation-path
         "../pkgs/webracket-lib/compiler/module-artifact.rkt"
         "../pkgs/webracket-lib/compiler/expansion-artifact.rkt"
         "../pkgs/webracket-lib/compiler/build-modules.rkt")

(define-runtime-path repo "..")
(define-runtime-path repro "repro-native-runtime-discovery")
(define driver (build-path repo "pkgs/webracket-lib/compiler/build-modules.rkt"))
(define compiler (build-path repo "pkgs/webracket-lib/compiler/compile-module.rkt"))
(define worker (build-path repo "test/module-artifact-worker.rkt"))
(define work (simplify-path (make-temporary-file "native-runtime-discovery-~a" 'directory (build-path repo "local"))))
(define source (build-path work "source"))
(define store (build-path work "store"))
(define operations '())
(define browsers '())
(copy-directory/files repro source)

;; put! : path? string? -> void?
;;   Preserve controlled inputs and complete receipts inside the run directory.
(define (put! path text)
  (make-directory* (path-only path))
  (display-to-file text path #:exists 'replace))

;; invoke : path-string? list? -> (values integer? string? string?)
;;   Capture actual output in a fresh process with the repository's packages.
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

;; operation! : string? path? list? [list?] [list?] -> hash?
;;   Guard unavailable inputs and record compilation separately from linking.
(define (operation! label tool args [denied '()] [bytecode '()]) ; Defaults: all inputs available.
  (define guard (build-path work (string-append label ".guard.rktd")))
  (put! guard (format "~s" (hasheq 'denied (map path->string denied) 'compiled-host bytecode)))
  (define start (current-inexact-milliseconds))
  (define-values (status out err)
    (invoke (find-system-path 'exec-file)
            (append (if (null? bytecode) '("-y") '()) (list worker tool guard) args)))
  (put! (build-path work (string-append label ".log")) (string-append out err))
  (unless (zero? status) (error 'native-runtime-discovery "~a: ~a~a" label out err))
  (check-equal? err "")
  (define result (hash-set* (string->jsexpr out) 'case label 'wallMilliseconds (- (current-inexact-milliseconds) start)))
  (set! operations (append operations (list result)))
  result)

;; expansions : path? -> hash?
;;   Find artifacts by logical identity instead of generated filenames.
(define (expansions directory)
  (for/hasheq ([path (in-directory directory)] #:when (equal? (path-get-extension path) #".wre"))
    (values (hash-ref (read-expansion-interface path) 'id) path)))

;; publish! : hash? path? -> hash?
;;   Relocate only portable interfaces and bytecode, excluding private report caches.
(define (publish! catalog destination)
  (make-directory* destination)
  (for/hasheq ([(id path) (in-hash catalog)])
    (define d (read-expansion-interface path))
    (define target (build-path destination (file-name-from-path path)))
    (copy-file path target #t)
    (copy-file (expansion-binary-path path d) (build-path destination (hash-ref d 'directory)) #t)
    (values id target)))

;; declaration! : path? hash? -> path?
;;   Compile a consumer against the provider's actual interface, without its Wasm.
(define (declaration! expansion core)
  (define d (read-expansion-interface expansion))
  (define path (path-replace-extension expansion #".wri"))
  (write-module-interface! path
    (hasheq 'version 2 'kind 'module 'id (hash-ref d 'id) 'target (hash-ref core 'target)
            'runtime-abi (hash-ref core 'runtime-abi) 'module-paths (hash-ref d 'module-paths)
            'exports (expansion-runtime-exports d) 'public-exports (hash-ref d 'runtime-exports)
            'hidden-exports (hash-ref d 'hidden-exports) 'native-export-version 1
            'unavailable-runtime-exports (hash-ref d 'unavailable-runtime-exports)
            'binding-map (hash-ref d 'binding-map) 'expansion (path->string (file-name-from-path expansion))
            'expansion-manifest-hash (hash-ref d 'manifest-hash) 'wasm "unavailable.wasm"))
  path)

;; no-work! : hash? -> void?
;;   Check stage counts instead of treating a short duration as a cache hit.
(define (no-work! result)
  (for ([key '(expansions recoveries compilerInvocations compilations assemblies links)])
    (check-equal? (hash-ref result key) 0 (symbol->string key))))

;; check-run! : hash? string? -> void?
;;   Require exact output, including the absence of dormant test output.
(define (check-run! result expected)
  (define-values (status out err) (invoke (find-executable-path "node") (list (hash-ref result 'host))))
  (check-equal? status 0 err)
  (check-equal? err "")
  (check-equal? out (string-append expected "\n#<void>\n")))

(define trim-catalog #f)
(test-case "the original trim repro discovers regexp-quote's defining module"
  (for ([file '("trim.rkt" "quote.rkt")] [expected '("ready\n" "a\\+b\n")])
    (define-values (status out err) (invoke (find-system-path 'exec-file) (list (build-path source file))))
    (check-equal? status 0 err)
    (check-equal? err "")
    (check-equal? out expected))
  (for ([name '("trim" "quote")] [expected '("ready" "a\\+b")])
    (define args
      (list "--dest" (build-path work name) "--artifact-cache" store
            "--prefix" "app" (build-path source (string-append name ".rkt"))))
    (define result
      (operation! (string-append name "-runtime") driver args))
    (check-run! result expected)
    (define warm (operation! (string-append name "-runtime-no-op") driver args))
    (no-work! warm)
    (check-run! warm expected)
    (define browser
      (operation! (string-append name "-browser") driver
        (list "--browser" "--dest" (build-path work (string-append name "-browser"))
              "--artifact-cache" (build-path work "repro-browser-store")
              "--prefix" "app" (build-path source (string-append name ".rkt")))))
    (set! browsers (append browsers
      (list (hasheq 'case (string-append "native-runtime-" name) 'host (hash-ref browser 'host)
                    'expected (list (string-append expected "\n#<void>"))
                    'wasmRequests (add1 (length (hash-ref browser 'interfaces))))))))
  (set! trim-catalog (expansions store))
  (define trim (read-expansion-interface (hash-ref trim-catalog 'webracket/private/string-trim-public)))
  (check-not-false (member 'racket/private/string (hash-ref trim 'deferred-runtime-requires)))
  (define provider (read-expansion-interface (hash-ref trim-catalog 'racket/private/string)))
  (check-equal? (assoc "pre-base.rkt" (hash-ref provider 'host-resolutions)) '("pre-base.rkt" racket/private/pre-base))
  (check-equal? (assoc 'regexp-quote (hash-ref provider 'runtime-exports)) '(regexp-quote racket/private/string regexp-quote)))

(define dormant #f)
(test-case "an unused test retains the dependency without demanding its artifacts"
  (define main (build-path source "dormant.rkt"))
  (define args (list "--dest" (build-path work "dormant") "--artifact-cache" (build-path work "dormant-store") "--prefix" "app" main))
  (set! dormant (operation! "dormant-cold" driver args))
  (check-run! dormant "42")
  (define index (read-build-index (hash-ref dormant 'artifactIndex)))
  (define modules (hash-ref index 'modules))
  (define child (hash-ref modules (module-id 'app/dormant '(test))))
  (check-false (hash-ref child 'runtime #f))
  (check-false (hash-has-key? modules 'racket/private/string))
  (define metadata (read-expansion-interface (hash-ref child 'expansion)))
  (check-not-false (member 'racket/private/string (hash-ref metadata 'deferred-runtime-requires)))
  (define warm (operation! "dormant-no-op" driver args))
  (no-work! warm)
  (check-run! warm "42")
  (put! main (string-replace (file->string main) "value 41" "value 42"))
  (define edited (operation! "dormant-edit" driver args))
  (check-run! edited "43")
  (check-equal? (for/list ([event (in-list (hash-ref edited 'events))]
                         #:when (positive? (hash-ref event 'compilations 0)))
                 (hash-ref event 'module)) '("app/dormant"))
  (define browser (operation! "dormant-browser" driver
    (list "--browser" "--dest" (build-path work "browser") "--artifact-cache" (build-path work "browser-store") "--prefix" "app" main)))
  (set! browsers (append browsers (list (hasheq 'case "native-runtime-dormant" 'host (hash-ref browser 'host)
                              'expected '("43\n#<void>") 'wasmRequests (add1 (length (hash-ref browser 'interfaces))))))))

(test-case "both consumers compile from published interfaces with provider sources and Wasm unavailable"
  (define quote-source (build-path source "quote.rkt"))
  (define quote-dest (build-path work "quote-expansion"))
  (define args (list "--dest" quote-dest "--module-id" "app/quote" "compile-expansion" quote-source))
  (define cold (operation! "quote-expansion" compiler args))
  (define warm (operation! "quote-expansion-cached" compiler args))
  (check-equal? (hash-ref cold 'expansions) 1)
  (check-equal? (hash-ref warm 'expansions) 0)
  (define quote-catalog (expansions quote-dest))
  (define quote-data (read-expansion-interface (hash-ref quote-catalog 'app/quote)))
  (check-not-false (member 'racket/private/string (hash-ref quote-data 'deferred-runtime-requires)))
  (define published (publish! (hash-set trim-catalog 'app/quote (hash-ref quote-catalog 'app/quote)) (build-path work "published")))
  ;; An available provider is still a dependency. Losing this edge makes
  ;; discovery depend on which other application modules were expanded first.
  (define known
    (operation! "quote-provider-already-published" compiler
      (append (list "--dest" (build-path work "quote-known") "--module-id" "app/quote")
              (append-map (lambda (path) (list "--expansion-interface" path))
                          (hash-values (hash-remove published 'app/quote)))
              (list "compile-expansion" quote-source))))
  (define known-data (read-expansion-interface (hash-ref known 'expansionInterface)))
  (check-not-false (member 'racket/private/string (hash-ref known-data 'deferred-runtime-requires)))
  (define core (read-module-interface (hash-ref dormant 'core)))
  (define declarations
    (for/list ([id '(racket/private/string webracket/private/kw webracket/unsafe/undefined)])
      (declaration! (hash-ref published id) core)))
  (define protocol
    (findf (lambda (path) (eq? (hash-ref (read-module-interface path) 'id) 'module-protocol)) (hash-ref dormant 'interfaces)))
  (check-not-false protocol)
  (define native-sources (map (lambda (name) (resolve-module-path name #f)) '(racket/private/string racket/private/pre-base)))
  (define bytecode
    (for/list ([path (in-list native-sources)])
      (define compiled (get-compilation-bytecode-file path))
      (check-true (file-exists? compiled))
      (list (path->string path) (path->string compiled))))
  (define denied
    (append (list source store quote-dest) native-sources
      (map (lambda (name) (resolve-module-path name #f))
           '(webracket/private/string-trim-public webracket/private/kw webracket/unsafe/undefined))))
  (for ([id '(app/quote webracket/private/string-trim-public)] [label '("quote" "trim")])
    (define expansion (hash-ref published id))
    (define dest (build-path work (string-append label "-compiled")))
    (define args
      (append (list "--dest" dest "--runtime" (hash-ref dormant 'core) "--recovery-cache" (build-path work (string-append label "-recovered")))
              (append-map (lambda (path) (list "--interface" path)) (cons protocol declarations))
              (append-map (lambda (path) (list "--expansion-interface" path)) (hash-values published))
              (list "compile-artifact" expansion)))
    (define result (operation! (string-append label "-source-free") compiler args denied bytecode))
    (check-equal? (hash-ref result 'recoveries) 1)
    (check-equal? (hash-ref result 'compilations) 1)
    (check-equal? (hash-ref result 'assemblies) 1)
    (define interface (read-module-interface (hash-ref result 'interface)))
    (check-not-false (member '(racket/private/string regexp-quote) (hash-ref interface 'imports)))
    (check-artifact-binary! (hash-ref result 'interface) interface)
    (define cached (operation! (string-append label "-source-free-cached") compiler args denied bytecode))
    (check-equal? (hash-ref cached 'recoveries) 0)
    (check-equal? (hash-ref cached 'compilations) 0)
    (check-equal? (hash-ref cached 'assemblies) 0)))

(test-case "native contract macros retain existing adapters and same-name user bindings"
  (define main (build-path source "contracts.rkt"))
  (define args (list "--dest" (build-path work "contracts") "--artifact-cache" (build-path work "contract-store") "--prefix" "app" main))
  (define result (operation! "contracts-cold" driver args))
  (check-run! result "#t\n42\n42")
  (define warm (operation! "contracts-no-op" driver args))
  (no-work! warm)
  (check-run! warm "#t\n42\n42")
  (define index (read-build-index (hash-ref result 'artifactIndex)))
  (define d (read-expansion-interface (hash-ref (hash-ref (hash-ref index 'modules) 'app/contracts) 'expansion)))
  (check-false (memq 'syntax/location (hash-ref d 'deferred-runtime-requires)))
  (define core-imports (hash-ref d 'core-imports))
  (for ([binding '(variable-reference->module-source/submod module-name-fixup)])
    (check-not-false (findf (lambda (row) (equal? (cdr row) (list '#%kernel binding))) core-imports)))
  (define browser (operation! "contracts-browser" driver
    (list "--browser" "--dest" (build-path work "contracts-browser") "--artifact-cache" (build-path work "contracts-browser-store") "--prefix" "app" main)))
  (set! browsers (append browsers (list (hasheq 'case "native-runtime-contracts" 'host (hash-ref browser 'host)
    'expected '("#t\n42\n42\n#<void>") 'wasmRequests (add1 (length (hash-ref browser 'interfaces))))))))

(define result-path (build-path work "results.json"))
(call-with-output-file result-path
  (lambda (out) (write-json (hasheq 'operations operations 'browsers browsers) out)) #:exists 'replace)
(printf "RESULTS ~a\n" result-path)
