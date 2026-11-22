#lang racket

(require json rackunit racket/runtime-path
         "../pkgs/webracket-lib/compiler/module-artifact.rkt")

(define-runtime-path repo "..")
(define cli (build-path repo "webracket.rkt"))
(define linker (build-path repo "pkgs/webracket-lib/compiler/link-modules.rkt"))
(define worker (build-path repo "test/module-artifact-worker.rkt"))
(define work (simplify-path (make-temporary-file "module-cli-~a" 'directory (build-path repo "local"))))
(define source (build-path work "source"))
(define main (build-path source "main.rkt"))
(define destination (build-path work "output"))
(define store (build-path work "store"))
(define operations '())
(define browsers '())
(define latest #f)

;; put! : path? string? -> void?
;;   Write controlled fixture inputs under this run's local directory.
(define (put! path text)
  (make-directory* (path-only path))
  (display-to-file text path #:exists 'replace))

;; invoke : path-string? list? -> (values integer? string? string?)
;;   Capture actual stdout, stderr, and status from a fresh process.
(define (invoke executable args)
  (define out (open-output-string))
  (define err (open-output-string))
  (define status
    (parameterize ([current-directory repo] [current-output-port out] [current-error-port err]
                   [current-environment-variables (environment-variables-copy (current-environment-variables))])
      (putenv "WEBRACKET_COMPILE_SERVER" "0")
      (apply system*/exit-code executable (map (lambda (v) (if (path? v) (path->string v) v)) args))))
  (values status (get-output-string out) (get-output-string err)))

;; guarded : string? path? list? list? -> (values integer? string? string?)
;;   Exercise the real public launcher while denying producer sources and caches.
(define (guarded label tool args denied)
  (define guard (build-path work (string-append label ".guard.rktd")))
  (put! guard (format "~s" (hasheq 'entry (if (equal? tool cli) 'body 'main)
                                  'denied (map path->string denied))))
  (define-values (status out err)
    (invoke (find-system-path 'exec-file) (append (list "-y" worker tool guard) args)))
  (put! (build-path work (string-append label ".log")) (string-append out err))
  (values status out err))

;; build! : string? [path?] [path?] [list?] [list?] [string?] [path?] -> hash?
;;   Build with the public command and retain timings and work counters.
(define (build! label [root main] [dest destination] [extra '()] [denied '()] [expected ""] [artifacts store])
  ;; Defaults: original root/destination/store, no extra flags or denied paths, no stdout.
  (define start (current-inexact-milliseconds))
  (define-values (status out err)
    (guarded label cli
             (append (list "--separate-modules" "--dest" dest "--prefix" "app" "--artifact-cache" artifacts)
                     extra (list root)) denied))
  (unless (zero? status) (error 'module-cli-test "~a: ~a~a" label out err))
  (check-equal? out expected label)
  (check-equal? err "" label)
  (define r
    (hash-set* (call-with-input-file (build-path dest "build.json") read-json)
               'case label 'wallMilliseconds (- (current-inexact-milliseconds) start)))
  (set! operations (append operations (list r)))
  (set! latest r)
  (printf "~a: ~a ms; expand ~a, compile ~a, assemble ~a, link ~a\n"
          label (hash-ref r 'milliseconds) (hash-ref r 'expansions) (hash-ref r 'compilations)
          (hash-ref r 'assemblies) (hash-ref r 'links))
  (flush-output)
  r)

;; check-run! : hash? string? -> void?
;;   Run from a different working directory and inspect every output character.
(define (check-run! r expected)
  (define-values (status out err) (invoke (find-executable-path "node") (list (hash-ref r 'host))))
  (check-equal? status 0 err)
  (check-equal? out expected)
  (check-equal? err ""))

;; snapshot : hash? -> hash?
;;   Track the actual binaries, interfaces, and mtimes across incremental edits.
(define (snapshot r)
  (for/hasheq ([path (in-list (cons (hash-ref r 'core) (hash-ref r 'interfaces)))])
    (define d (read-module-interface path))
    (define wasm (artifact-binary-path path d))
    (values (hash-ref d 'id) (list (artifact-file-digest wasm) (file-or-directory-modify-seconds wasm)
                                  (hash-ref d 'interface-hash)))))

;; changed : hash? hash? -> list?
;;   Report changed artifact identities without hard-coding generated filenames.
(define (changed before after)
  (sort (for/list ([(id value) (in-hash after)] #:unless (equal? value (hash-ref before id #f))) id) symbol<?))

;; no-work! : hash? -> void?
;;   Verify actual work counts rather than inferring reuse from elapsed time.
(define (no-work! r)
  (for ([key '(expansions recoveries compilerInvocations compilations assemblies links)])
    (check-equal? (hash-ref r key) 0 (symbol->string key))))

;; browser! : string? hash? string? -> void?
;;   Record exact output and every expected Wasm request for the browser harness.
(define (browser! label r output)
  (set! browsers (append browsers (list (hasheq 'case label 'host (hash-ref r 'host)
                                               'expected (list (string-trim output))
                                               'wasmRequests (add1 (length (hash-ref r 'interfaces))))))))

(define main-text "#lang webracket/base\n(require \"library.rkt\" \"macros.rkt\")\n(displayln 'main-init)\n(displayln (bump (answer)))\n")
(define library-text "#lang racket/base\n(provide answer)\n(displayln 'library-init)\n(define (answer) 40)\n")
(define macro-text "#lang racket/base\n(provide bump)\n(define-syntax-rule (bump x) (+ x 2))\n")
(define expected "library-init\nmain-init\n42\n#<void>\n")
(put! main main-text)
(put! (build-path source "library.rkt") library-text)
(put! (build-path source "macros.rkt") macro-text)

(test-case "public entry point matches ordinary compilation and native Racket"
  (define-values (native-status native-out native-err) (invoke (find-system-path 'exec-file) (list main)))
  (check-equal? native-status 0 native-err)
  (check-equal? (string-append native-out "#<void>\n") expected)
  (check-equal? native-err "")
  (define start (current-inexact-milliseconds))
  (define-values (status out err)
    (guarded "ordinary" cli (list "--node" "--run" "--dest" (build-path work "ordinary") main) '()))
  (check-equal? status 0 err)
  (check-equal? out expected)
  (check-equal? err "")
  (put! (build-path work "ordinary-timing.json")
        (jsexpr->string (hasheq 'wallMilliseconds (- (current-inexact-milliseconds) start))))
  (define r (build! "cold" main destination '("--run") '() expected))
  (check-equal? (hash-ref r 'host) (path->string (build-path destination "main.js")))
  (check-run! r expected))

(test-case "no-op preserves public outputs and performs no compiler or linker work"
  (define before (snapshot latest))
  (define host-time (file-or-directory-modify-seconds (hash-ref latest 'host)))
  (define r (build! "no-op" main destination '("--run") '() expected))
  (no-work! r)
  (check-equal? (snapshot r) before)
  (check-equal? (file-or-directory-modify-seconds (hash-ref r 'host)) host-time))

(test-case "runtime implementation edit rebuilds only its own module"
  (define before (snapshot latest))
  (put! (build-path source "library.rkt") (string-replace library-text "40" "41"))
  (set! expected (string-replace expected "42" "43"))
  (define r (build! "implementation-edit" main destination '("--run") '() expected))
  (check-equal? (hash-ref r 'compilations) 1)
  (check-equal? (hash-ref r 'links) 1)
  (check-equal? (changed before (snapshot r)) '(app/library)))

(test-case "macro edits rebuild affected generated code while preserving library Wasm"
  (define before (snapshot latest))
  (put! (build-path source "macros.rkt") (string-replace macro-text "(+ x 2)" "(+ x 3)"))
  (set! expected (string-replace expected "43" "44"))
  (define r (build! "macro-edit" main destination '("--run") '() expected))
  (check-equal? (changed before (snapshot r)) '(app/main))
  (no-work! (build! "after-edit-no-op")))

(test-case "failed builds preserve the last successful public entry point"
  (define host (hash-ref latest 'host))
  (define bytes (file->bytes host))
  (put! main (string-append main-text "(missing-identifier)\n"))
  (define-values (status out err)
    (guarded "failed-build" cli (list "--separate-modules" "--prefix" "app" "--dest" destination
                                      "--artifact-cache" store main) '()))
  (check-not-equal? status 0)
  (check-true (string-contains? (string-append out err) "missing-identifier"))
  (check-equal? (file->bytes host) bytes)
  (check-run! latest expected)
  (put! main main-text))

(test-case "custom host paths publish relocatable outputs and restore missing binaries"
  (define custom (build-path work "custom output #1" "app.mjs"))
  (define r (build! "custom-host" main destination (list "--host-file" custom)))
  (no-work! r)
  (check-equal? (hash-ref r 'host) (path->string custom))
  (define moved (build-path work "relocated output #1"))
  (copy-directory/files (path-only custom) moved)
  (check-run! (hash-set r 'host (path->string (build-path moved "app.mjs"))) expected)
  (define binary (findf (lambda (p) (equal? (path-get-extension p) #".wasm")) (directory-list (path-only custom) #:build? #t)))
  (delete-file binary)
  (define restored (build! "restore-public-output" main destination (list "--host-file" custom)))
  (no-work! restored)
  (check-true (file-exists? binary))
  (check-run! restored expected))

(test-case "browser output uses the public host and reuses an unchanged graph"
  (define dest (build-path work "browser"))
  (define r (build! "browser" main dest '("--browser")))
  (browser! "browser" r expected)
  (no-work! (build! "browser-no-op" main dest '("--browser"))))

(test-case "entry submodules and installed providers work through the public command"
  (define root (build-path work "submodule/main.rkt"))
  (put! root "#lang webracket/base\n(displayln 'parent)\n(module+ main (displayln (with-handlers ([exn:fail? (lambda (_) 'caught)]) (error 'probe \"expected\"))))\n(module+ main (displayln 'second))\n(module+ test (error 'unused))\n")
  (define output "parent\ncaught\nsecond\n#<void>\n")
  (check-run! (build! "submodule" root (build-path work "submodule-out") '("--submodule" "main")) output)
  (define b (build! "submodule-browser" root (build-path work "submodule-browser") '("--submodule" "main" "--browser")))
  (browser! "submodule" b output)
  (for ([fixture '("repro-phase-provider-function.rkt" "repro-select-handler-import.rkt")]
        [output '("42\n#<void>\n" "caught\n#<void>\n")])
    (define path (build-path repo "test" fixture))
    (define r (build! fixture path (build-path work fixture)))
    (check-run! r output)))

(test-case "--run propagates a failing program's status and actual exception output"
  (define root (build-path work "failure/main.rkt"))
  (put! root "#lang webracket/base\n(error 'expected \"failure\")\n")
  (define-values (status out err)
    (guarded "run-failure" cli (list "--separate-modules" "--run" "--dest" (build-path work "failure-out")
                                     "--artifact-cache" store root) '()))
  (check-equal? status 1)
  (check-true (string-contains? out "expected: failure"))
  (check-true (string-contains? err "Uncaught WebAssembly exception")))

(test-case "existing module-boundary fixture retains live cells, closures, identity, and exceptions"
  (define root (build-path repo "test/separate-modules/main.rkt"))
  (define messages '("counter-init" "main-init" "1" "100" "separate-modules-ok" "#<void>"))
  (define r (build! "module-boundary" root (build-path work "module-boundary")))
  (check-run! r (string-append (string-join messages "\n") "\n"))
  (define b (build! "module-boundary-browser" root (build-path work "module-boundary-browser") '("--browser")))
  (set! browsers (append browsers (list (hasheq 'case "module-boundary" 'host (hash-ref b 'host)
                                               'expected messages
                                               'wasmRequests (add1 (length (hash-ref b 'interfaces))))))))

(test-case "--timings reports separate stages without dumping every internal compilation"
  (define-values (status out err)
    (guarded "timings" cli (list "--separate-modules" "--timings" "--prefix" "app" "--dest" destination
                                 "--artifact-cache" store main) '()))
  (check-equal? status 0 err)
  (check-equal? err "")
  (for ([text '("=== Separate Module Build ===" "expansions: 0" "compilations: 0" "links: 0"
               "compileMilliseconds:" "linkMilliseconds:" "publicationMilliseconds:")])
    (check-true (string-contains? out text) text))
  (check-false (string-contains? out "=== Driver Timings ===")))

(define package (build-path work "published"))
(define fresh (build-path work "consumer/main.rkt"))
(define isolated #f)
(define consumer-store (build-path work "consumer-store"))
(test-case "public compile-only uses published interfaces with all dependency sources and Wasm unavailable"
  (make-directory* package)
  (copy-directory/files (build-path destination "artifacts") (build-path package "artifacts"))
  (define index-path (build-path package "artifact-index.rktd"))
  (define index (call-with-input-file (build-path destination "artifact-index.rktd") read))
  (put! index-path (format "~s" (hash-set index 'modules (hash-remove (hash-ref index 'modules) 'app/main))))
  (put! fresh main-text)
  (define wasm (for/list ([path (in-directory package)] #:when (equal? (path-get-extension path) #".wasm")) path))
  (define denied (append (list source destination store) wasm))
  (set! isolated
        (build! "source-free-compile" fresh (build-path work "consumer-out")
                (list "--compile-only" "--artifact-only" "--artifact-index" index-path) denied "" consumer-store))
  (check-equal? (hash-ref isolated 'expansions) 1)
  (check-equal? (hash-ref isolated 'compilations) 1)
  (check-equal? (hash-ref isolated 'links) 0)
  (check-false (hash-ref isolated 'host))
  (no-work! (build! "source-free-compile-no-op" fresh (build-path work "consumer-out")
                    (list "--compile-only" "--artifact-only" "--artifact-index" index-path) denied "" consumer-store)))

(test-case "browser CLI also consumes a published family without producer sources or caches"
  (define package (build-path work "published-browser"))
  (define producer (build-path work "browser"))
  (make-directory* package)
  (copy-directory/files (build-path producer "artifacts") (build-path package "artifacts"))
  (define index (call-with-input-file (build-path producer "artifact-index.rktd") read))
  (define index-path (build-path package "artifact-index.rktd"))
  (put! index-path (format "~s" (hash-set index 'modules (hash-remove (hash-ref index 'modules) 'app/main))))
  (define r (build! "source-free-browser" fresh (build-path work "consumer-browser")
                    (list "--browser" "--artifact-only" "--artifact-index" index-path)
                    (list source destination producer store) "" consumer-store))
  (check-equal? (hash-ref r 'expansions) 1)
  (check-equal? (hash-ref r 'compilations) 1)
  (browser! "source-free-browser" r expected))

(test-case "standalone linking needs only interfaces and binaries, then public linking reuses compilation"
  (define paths
    (for/list ([path (in-list (cons (hash-ref isolated 'core) (hash-ref isolated 'interfaces)))] [n (in-naturals)])
      (define dir (build-path work "link-inputs" (number->string n)))
      (make-directory* dir)
      (define d (read-module-interface path))
      (define target (build-path dir (file-name-from-path path)))
      (copy-file path target)
      (copy-file (artifact-binary-path path d) (build-path dir (hash-ref d 'wasm)))
      target))
  (define-values (status out err)
    (guarded "standalone-link" linker
             (append (list "--runtime" (car paths) "--root" "app/main" "--dest" (build-path work "standalone")) (cdr paths))
             (list source destination store package (path-only fresh) (build-path work "consumer-out"))))
  (check-equal? status 0 err)
  (check-equal? err "")
  (define linked (string->jsexpr out))
  (for ([key '(sourceExtractions compilations assemblies)]) (check-equal? (hash-ref linked key) 0))
  (set! operations (append operations (list (hash-set linked 'case "standalone-link"))))
  (check-run! linked expected)
  (define r (build! "source-free-link" fresh (build-path work "consumer-out")
                    (list "--artifact-only" "--artifact-index" (build-path package "artifact-index.rktd"))
                    (list source destination store) "" consumer-store))
  (check-equal? (hash-ref r 'compilations) 0)
  (check-equal? (hash-ref r 'links) 1)
  (check-run! r expected))

(test-case "relative custom readers work and are not invoked again on no-op builds"
  (define dir (build-path work "reader"))
  (define counter (build-path dir "reads.txt"))
  (put! (build-path dir "reader.rkt")
        (format "#lang racket/base\n(require (prefix-in base: racket/base))\n(provide (rename-out [custom-read read] [custom-read-syntax read-syntax]))\n(define (custom-read-syntax source in)\n (call-with-output-file ~s (lambda (out) (displayln 'read out)) #:exists 'append)\n (base:read-syntax source in))\n(define (custom-read in) (syntax->datum (custom-read-syntax #f in)))\n"
                (path->string counter)))
  (define root (build-path dir "main.rkt"))
  (put! root "#reader \"reader.rkt\"\n(module main webracket/base (displayln 42))\n")
  (define r (build! "reader-cold" root (build-path work "reader-out")))
  (check-run! r "42\n#<void>\n")
  (define before (file->string counter))
  (check-true (positive? (string-length before)))
  (no-work! (build! "reader-no-op" root (build-path work "reader-out")))
  (check-equal? (file->string counter) before))

(put! (build-path work "results.json") (jsexpr->string (hasheq 'operations operations 'browsers browsers)))
(printf "module-cli-results: ~a\n" (build-path work "results.json"))

(module+ main (void))
