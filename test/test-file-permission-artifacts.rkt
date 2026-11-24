#lang racket

(require json rackunit racket/runtime-path syntax/modresolve compiler/compilation-path
         "../pkgs/webracket-lib/compiler/module-artifact.rkt"
         "../pkgs/webracket-lib/compiler/expansion-artifact.rkt"
         "../pkgs/webracket-lib/compiler/build-modules.rkt"
         "../pkgs/webracket-lib/compiler/link-modules.rkt")

(define-runtime-path repo "..")
(define-runtime-path fixtures "repro-file-permissions")
(define-runtime-path keyword-fixtures "repro-keyword-workers")
(define driver (build-path repo "pkgs/webracket-lib/compiler/build-modules.rkt"))
(define linker (build-path repo "pkgs/webracket-lib/compiler/link-modules.rkt"))
(define worker (build-path repo "test/module-artifact-worker.rkt"))
(define work (simplify-path (make-temporary-file "file-permission-artifacts-~a" 'directory (build-path repo "local"))))
(define source (build-path work "source"))
(define collection-roots (make-parameter (list source)))
(define output (build-path work "output"))
(define store (build-path work "store"))
(define main (build-path source "main.rkt"))
(define operations '())
(define browsers '())
(define latest #f)
(define native-host-bytecode '())
(define expected "(one 384 416)\n#t\n")
(copy-directory/files fixtures source)
(copy-directory/files keyword-fixtures (build-path source "workers"))

;; put! : path? string? -> void?
;;   Save controlled sources and complete diagnostics below this run directory.
(define (put! path text)
  (make-directory* (path-only path))
  (display-to-file text path #:exists 'replace))

;; invoke : path-string? list? -> (values integer? string? string?)
;;   Capture execution output in a fresh process using the selected host compiler.
(define (invoke executable args)
  (define out (open-output-string))
  (define err (open-output-string))
  (define status
    (parameterize ([current-directory repo] [current-output-port out] [current-error-port err]
                   [current-environment-variables (environment-variables-copy (current-environment-variables))])
      (putenv "WEBRACKET_COMPILE_SERVER" "0")
      (putenv "PLTCOLLECTS" (string-append
                             (string-join (map path->string (append (collection-roots) (list (build-path repo "pkgs")))) ":")
                             ":"))
      (apply system*/exit-code executable (map (lambda (v) (if (path? v) (path->string v) v)) args))))
  (values status (get-output-string out) (get-output-string err)))

;; operation! : string? list? [list?] [path?] -> hash?
;;   Deny producer reads and retain individual stage counts, timings, and sizes.
(define (operation! label args [denied '()] [tool driver]) ; Defaults: sources available, build driver.
  (define guard (build-path work (string-append label ".guard.rktd")))
  (define host-bytecode (if (null? denied) '() native-host-bytecode))
  (put! guard (format "~s" (hasheq 'denied (map path->string denied) 'compiled-host host-bytecode)))
  (define start (current-inexact-milliseconds))
  (define-values (status out err)
    (invoke (find-system-path 'exec-file)
            (append (if (null? host-bytecode) '("-y") '()) (list worker tool guard) args)))
  (put! (build-path work (string-append label ".log")) (string-append out err))
  (unless (zero? status) (error 'file-permissions "~a: ~a~a" label out err))
  (check-equal? err "")
  (define r (hash-set* (string->jsexpr out) 'case label 'wallMilliseconds (- (current-inexact-milliseconds) start)))
  (set! operations (append operations (list r)))
  (printf "~a: compile ~a ms, link ~a ms, expand ~a, compile ~a, assemble ~a, link ~a\n"
          label (hash-ref r 'compileMilliseconds 0) (hash-ref r 'linkMilliseconds (hash-ref r 'milliseconds 0))
          (hash-ref r 'expansions 0) (hash-ref r 'compilations 0) (hash-ref r 'assemblies 0) (hash-ref r 'links 0))
  (flush-output)
  r)

;; build! : string? path? path? [list?] -> hash?
;;   Compile the fixture through the ordinary build driver and artifact cache.
(define (build! label entry dest [options '()]) ; Default: Node target.
  (operation! label (append (list "--dest" dest "--prefix" "app" "--project-root" source
                                 "--artifact-cache" store "--strip-wasm-names")
                           options (list entry))))

;; check-run! : hash? string? -> void?
;;   Check exact values and errors, rather than relying on the shell exit status.
(define (check-run! r text)
  (define-values (status out err) (invoke (find-executable-path "node") (list (hash-ref r 'host))))
  (put! (path-replace-extension (string->path (hash-ref r 'host)) #".execution.json")
        (jsexpr->string (hasheq 'exitCode status 'stdout out 'stderr err)))
  (check-equal? status 0 (string-append out err))
  (check-equal? err "")
  (check-equal? out (string-append text "#<void>\n")))

;; browser! : string? hash? string? -> void?
;;   Schedule an exact-output browser check with an explicit successful fetch count.
(define (browser! label r text)
  (set! browsers (append browsers (list (hasheq 'case label 'host (hash-ref r 'host)
    'expected (list (string-append text "#<void>")) 'wasmRequests (add1 (length (hash-ref r 'interfaces))))))))

;; no-work! : hash? -> void?
;;   Confirm actual cache reuse from counters at every build stage.
(define (no-work! r)
  (for ([key '(expansions recoveries compilerInvocations compilations assemblies links)])
    (check-equal? (hash-ref r key) 0 (symbol->string key))))

;; compiled-ids : hash? -> list?
;;   Identify rebuilt modules without assuming generated filenames.
(define (compiled-ids r)
  (sort (for/list ([e (in-list (hash-ref r 'events))] #:when (positive? (hash-ref e 'compilations 0)))
          (hash-ref e 'module)) string<?))

;; snapshot : hash? -> hash?
;;   Include public ABI, Wasm bytes, and timestamps when comparing rebuilds.
(define (snapshot r)
  (for/hasheq ([path (in-list (cons (hash-ref r 'core) (hash-ref r 'interfaces)))])
    (define d (read-module-interface path))
    (define wasm (artifact-binary-path path d))
    (values (hash-ref d 'id) (list (artifact-file-digest wasm) (file-or-directory-modify-seconds wasm)
                                  (hash-ref d 'interface-hash) (hash-ref d 'runtime-abi)))))

;; changed : hash? hash? -> list?
;;   Name every changed artifact, including unintended core or consumer rebuilds.
(define (changed before after)
  (sort (for/list ([(id value) (in-hash after)] #:unless (equal? value (hash-ref before id #f)))
          (symbol->string id)) string<?))

;; package! : hash? path? -> path?
;;   Relocate only published files, excluding private sources and extraction caches.
(define (package! r target)
  (make-directory* target)
  (define index (string->path (hash-ref r 'artifactIndex)))
  (copy-file index (build-path target "artifact-index.rktd"))
  (copy-directory/files (build-path (path-only index) "artifacts") (build-path target "artifacts"))
  (build-path target "artifact-index.rktd"))

;; digests : path? -> hash?
;;   Verify that consuming a published package never rewrites it.
(define (digests directory)
  (for/hash ([p (in-directory directory)] #:when (file-exists? p))
    (values (find-relative-path directory p) (artifact-file-digest p))))

(test-case "repros: six-argument output and five-argument copy compile"
  (for ([name '("output-arity" "copy-arity")])
    (define entry (build-path source (string-append name ".rkt")))
    (define-values (status out err) (invoke (find-system-path 'exec-file) (list entry)))
    (check-equal? status 0 err)
    (check-equal? out "#t\n")
    (check-equal? err "")
    (check-run! (build! name entry (build-path work name)) "#t\n")))

(test-case "repros: native positional calls retain their keyword workers"
  (for ([name '("open-output" "call-input")] [expected '("#t\n" "one\n")])
    (define entry (build-path source "workers" (string-append name ".rkt")))
    (define native (build-path work (string-append "native-" name ".rkt")))
    (put! native (string-replace (file->string entry) "/tmp/keyword-worker"
                                 (path->string (build-path work (string-append "native-" name)))))
    (define-values (status out err) (invoke (find-system-path 'exec-file) (list native)))
    (check-equal? status 0 (string-append out err))
    (check-equal? err "")
    (check-equal? out expected)
    (define dest (build-path work (string-append "worker-" name)))
    (define r (build! (string-append "worker-" name) entry dest))
    (check-run! r expected)
    (define before (snapshot r))
    (no-work! (build! (string-append "worker-" name "-no-op") entry dest))
    (check-equal? (snapshot r) before)))

(test-case "keyword workers survive publication, source-free recovery, and browser linking"
  (define text "#t\none\n((first default left right) (first second L R) one)\n")
  (define entry (build-path source "workers/main.rkt"))
  (define r (build! "keyword-calls" entry (build-path work "keyword-calls")))
  (check-run! r text)
  (define package (build-path work "keyword-published"))
  (define index (package! r package))
  (define modules (hash-ref (read-build-index index) 'modules))
  (define kw-expansion (hash-ref (hash-ref modules 'racket/private/kw-file) 'expansion))
  (check-equal? (hash-ref (read-expansion-interface kw-expansion) 'compilation-policy) 'native-module-constants)
  (define own-expansion (hash-ref (hash-ref modules 'app/workers/library) 'expansion))
  (check-equal? (hash-ref (read-expansion-interface own-expansion) 'compilation-policy) 'opaque-module-imports)
  (define fresh (build-path work "keyword-consumer/main.rkt"))
  (put! fresh (string-replace (file->string entry)
                              "\"open-output.rkt\" \"call-input.rkt\" \"library.rkt\""
                              "app/workers/open-output app/workers/call-input app/workers/library"))
  (define native-source (resolve-module-path 'racket/private/kw-file #f))
  (define compiled (get-compilation-bytecode-file native-source))
  (check-true (file-exists? compiled))
  (set! native-host-bytecode (list (list (path->string native-source) (path->string compiled))))
  (define denied (list source fixtures keyword-fixtures store (build-path work "keyword-calls") native-source))
  (define args
    (list "--dest" (build-path work "keyword-source-free") "--prefix" "keyword-consumer"
          "--artifact-cache" (build-path work "keyword-recovery-store")
          "--strip-wasm-names" "--artifact-only" "--artifact-index" index fresh))
  (define before (digests package))
  (check-run! (operation! "keyword-source-free" args denied) text)
  (no-work! (operation! "keyword-source-free-no-op" args denied))
  (check-equal? (digests package) before)
  (define missing (build-path work "keyword-missing-wasm"))
  (copy-directory/files package missing)
  (define missing-index (build-path missing "artifact-index.rktd"))
  (define missing-modules (hash-ref (read-build-index missing-index) 'modules))
  (define interface (hash-ref (hash-ref missing-modules 'racket/private/kw-file) 'runtime))
  (delete-file (artifact-binary-path interface (read-module-interface interface)))
  (define recovery-args
    (for/list ([arg (in-list args)])
      (cond [(equal? arg index) missing-index]
            [(equal? arg (build-path work "keyword-source-free")) (build-path work "keyword-recovered")]
            [else arg])))
  (define missing-before (digests missing))
  (define recovered (operation! "keyword-source-free-recovery" recovery-args denied))
  (check-run! recovered text)
  (check-equal? (hash-ref recovered 'recoveries) 1)
  (check-equal? (compiled-ids recovered) '("keyword-consumer/main" "racket/private/kw-file"))
  (no-work! (operation! "keyword-recovery-no-op" recovery-args denied))
  (check-equal? (digests missing) missing-before)
  (define browser (build! "keyword-browser" entry (build-path work "keyword-browser") '("--browser")))
  (browser! "native-keyword-workers" browser text)
  (define browser-index (package! browser (build-path work "keyword-browser-published")))
  (define browser-args
    (cons "--browser" (for/list ([arg (in-list args)])
                        (cond [(equal? arg index) browser-index]
                              [(equal? arg (build-path work "keyword-source-free")) (build-path work "keyword-source-free-browser")]
                              [else arg]))))
  (define fresh-browser (operation! "keyword-source-free-browser" browser-args denied))
  (browser! "source-free-keyword-workers" fresh-browser text)
  (no-work! (operation! "keyword-source-free-browser-no-op" browser-args denied))
  (define before-edit (snapshot r))
  (define library (build-path source "workers/library.rkt"))
  (put! library (string-replace (file->string library) "(list first second left right)"
                                "(list first second right left)"))
  (define edited-text "#t\none\n((first default right left) (first second R L) one)\n")
  (define edited (build! "keyword-library-edit" entry (build-path work "keyword-calls")))
  (check-run! edited edited-text)
  (check-equal? (compiled-ids edited) '("app/workers/library"))
  (check-equal? (changed before-edit (snapshot edited)) '("app/workers/library"))
  (check-equal? (cddr (hash-ref before-edit 'app/workers/library))
                (cddr (hash-ref (snapshot edited) 'app/workers/library)))
  (no-work! (build! "keyword-library-edit-no-op" entry (build-path work "keyword-calls")))
  (put! entry (string-append (file->string entry) "(displayln 'consumer-edit)\n"))
  (define consumer (build! "keyword-consumer-edit" entry (build-path work "keyword-calls")))
  (check-run! consumer (string-append edited-text "consumer-edit\n"))
  (check-equal? (compiled-ids consumer) '("app/workers/main"))
  (check-equal? (changed (snapshot edited) (snapshot consumer)) '("app/workers/main"))
  (no-work! (build! "keyword-consumer-edit-no-op" entry (build-path work "keyword-calls"))))

(test-case "native keyword file provider initializes"
  (check-run! (build! "native-provider" (build-path source "provider.rkt")
                     (build-path work "provider")) "#t\n"))

(test-case "repros: kernel syntax-error binding and direct application"
  (for ([name '("syntax-error-binding" "syntax-error-call")])
    (check-run! (build! name (build-path source (string-append name ".rkt"))
                       (build-path work name)) "#t\n")))

(test-case "native syntax-error provider executes and recovers without source"
  (define entry (build-path source "syntax-error-provider.rkt"))
  (define built (build! "syntax-provider" entry (build-path work "syntax-provider")))
  (check-run! built "#t\n")
  (define package (build-path work "syntax-published"))
  (define catalog (package! built package))
  (define modules (hash-ref (read-build-index catalog) 'modules))
  (define interface (hash-ref (hash-ref modules 'racket/private/kw-file) 'runtime))
  (delete-file (artifact-binary-path interface (read-module-interface interface)))
  (define native-source (resolve-module-path 'racket/private/kw-file #f))
  (define compiled (get-compilation-bytecode-file native-source))
  (check-true (file-exists? compiled))
  (set! native-host-bytecode (list (list (path->string native-source) (path->string compiled))))
  (define consumer (build-path work "syntax-consumer/main.rkt"))
  (put! consumer (file->string entry))
  (define args
    (list "--dest" (build-path work "syntax-recovered") "--prefix" "syntax-consumer"
          "--artifact-cache" (build-path work "syntax-recovery-store")
          "--strip-wasm-names" "--artifact-only" "--artifact-index" catalog consumer))
  (define unavailable (list source fixtures store (build-path work "syntax-provider") native-source))
  (define before (digests package))
  (define recovered (operation! "syntax-provider-source-free" args unavailable))
  (check-run! recovered "#t\n")
  (check-equal? (hash-ref recovered 'recoveries) 1)
  (check-equal? (compiled-ids recovered) '("racket/private/kw-file" "syntax-consumer/main"))
  (no-work! (operation! "syntax-provider-source-free-no-op" args unavailable))
  (check-equal? (digests package) before)
  (define browser (build! "syntax-provider-browser" entry (build-path work "syntax-browser") '("--browser")))
  (browser! "native-syntax-error" browser "#t\n"))

(test-case "native keyword permissions work across modules and match Racket"
  (define native (build-path source "native.rkt"))
  (put! native (string-replace (file->string main) "/tmp/permission-options-result"
                              (path->string (build-path work "native-result"))))
  (define-values (status out err) (invoke (find-system-path 'exec-file) (list native)))
  (check-equal? status 0 err)
  (check-equal? err "")
  (check-equal? out expected)
  (set! latest (build! "cold" main output))
  (check-run! latest expected)
  (define before (snapshot latest))
  (define warm (build! "no-op" main output))
  (no-work! warm)
  (check-run! warm expected)
  (check-equal? (snapshot warm) before))

(test-case "implementation and consumer edits rebuild only the changed module"
  (define before (snapshot latest))
  (define library (build-path source "lib/files.rkt"))
  (put! library (string-replace (file->string library) "\"one\"" "\"two\""))
  (set! expected "(two 384 416)\n#t\n")
  (set! latest (build! "library-edit" main output))
  (check-run! latest expected)
  (check-equal? (compiled-ids latest) '("app/lib/files"))
  (check-equal? (changed before (snapshot latest)) '("app/lib/files"))
  (check-equal? (cddr (hash-ref before 'app/lib/files)) (cddr (hash-ref (snapshot latest) 'app/lib/files)))
  (no-work! (build! "library-edit-no-op" main output))
  (define before-consumer (snapshot latest))
  (put! main (string-append (file->string main) "(displayln 'consumer-edit)\n"))
  (set! latest (build! "consumer-edit" main output))
  (check-run! latest (string-append expected "consumer-edit\n"))
  (check-equal? (compiled-ids latest) '("app/main"))
  (check-equal? (changed before-consumer (snapshot latest)) '("app/main")))

(define published (build-path work "published"))
(define fresh (build-path work "fresh/main.rkt"))
(define denied (list source fixtures output store
                     (build-path work "output-arity") (build-path work "copy-arity")
                     (build-path work "provider")))
(define index #f)
(define fresh-result #f)

;; artifact-args : path? path? -> list?
;;   Compile a fresh consumer using only the published dependency interfaces.
(define (artifact-args catalog dest)
  (list "--dest" dest "--prefix" "fresh" "--artifact-cache" (build-path work "artifact-only-store")
        "--strip-wasm-names" "--artifact-only" "--artifact-index" catalog fresh))

(test-case "published file providers work without dependency sources"
  (set! index (package! latest published))
  ;; Permit the compiler's installed host bytecode while denying native source.
  (define native-source (resolve-module-path 'racket/private/kw-file #f))
  (define compiled (get-compilation-bytecode-file native-source))
  (check-true (file-exists? compiled))
  (set! native-host-bytecode (list (list (path->string native-source) (path->string compiled))))
  (set! denied (append denied (list native-source)))
  (put! fresh "#lang webracket/base\n(require app/lib/files)\n(displayln (store \"/tmp/source-free-file\"))\n(displayln (syntax-probe))\n")
  (define before (digests published))
  (define args (artifact-args index (build-path work "fresh-output")))
  (set! fresh-result (operation! "source-free" args denied))
  (check-run! fresh-result expected)
  (check-equal? (compiled-ids fresh-result) '("fresh/main"))
  (no-work! (operation! "source-free-no-op" args denied))
  (check-equal? (digests published) before))

(test-case "runtime-only linking needs no source or expansion files"
  (define target (build-path work "link-inputs"))
  (define paths
    (for/list ([path (in-list (cons (hash-ref fresh-result 'core) (hash-ref fresh-result 'interfaces)))]
               [n (in-naturals)])
      (define directory (build-path target (number->string n)))
      (make-directory* directory)
      (define d (read-module-interface path))
      (define to (build-path directory (file-name-from-path path)))
      (copy-file path to)
      (copy-file (artifact-binary-path path d) (build-path directory (hash-ref d 'wasm)))
      to))
  (define r
    (operation! "runtime-only-link"
                (append (list "--runtime" (car paths) "--root" "fresh/main"
                              "--dest" (build-path work "link-output")) (cdr paths))
                (append denied (list published (path-only fresh) (build-path work "fresh-output")
                                     (build-path work "artifact-only-store"))) linker))
  (for ([key '(sourceExtractions compilations assemblies)]) (check-equal? (hash-ref r key) 0))
  (check-run! r expected))

(test-case "missing provider Wasm is recovered without source"
  (define target (build-path work "published-without-wasm"))
  (copy-directory/files published target)
  (define catalog (build-path target "artifact-index.rktd"))
  (define modules (hash-ref (read-build-index catalog) 'modules))
  (for ([id '(app/lib/files racket/private/kw-file)])
    (define interface (hash-ref (hash-ref modules id) 'runtime))
    (delete-file (artifact-binary-path interface (read-module-interface interface))))
  (define before (digests target))
  (define args (artifact-args catalog (build-path work "recovered-output")))
  (define result (operation! "source-free-recovery" args denied))
  (check-run! result expected)
  (check-equal? (compiled-ids result) '("app/lib/files" "fresh/main" "racket/private/kw-file"))
  (check-equal? (hash-ref result 'recoveries) 2)
  (no-work! (operation! "recovery-no-op" args denied))
  (check-equal? (digests target) before))

(test-case "browser and source-free browser consumers preserve permissions"
  (define r (build! "browser" main (build-path work "browser") '("--browser")))
  (browser! "native-file-permissions" r (string-append expected "consumer-edit\n"))
  (define target (build-path work "published-browser"))
  (define catalog (package! r target))
  (define args (cons "--browser" (artifact-args catalog (build-path work "fresh-browser"))))
  (define fresh-r (operation! "source-free-browser" args (cons (build-path work "browser") denied)))
  (browser! "source-free-file-permissions" fresh-r expected)
  (no-work! (operation! "source-free-browser-no-op" args denied)))

(define result-path (build-path work "results.json"))
(call-with-output-file result-path
  (lambda (out) (write-json (hasheq 'operations operations 'browsers browsers) out)) #:exists 'replace)
(printf "FILE-PERMISSION-ARTIFACT-RESULTS ~a\n" result-path)
