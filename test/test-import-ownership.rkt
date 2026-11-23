#lang racket

(require json rackunit racket/runtime-path
         "../pkgs/webracket-lib/compiler/module-artifact.rkt"
         "../pkgs/webracket-lib/compiler/expansion-artifact.rkt"
         "../pkgs/webracket-lib/compiler/build-modules.rkt")

(define-runtime-path repo "..")
(define-runtime-path fixtures "repro-import-ownership")
(define driver (build-path repo "pkgs/webracket-lib/compiler/build-modules.rkt"))
(define linker (build-path repo "pkgs/webracket-lib/compiler/link-modules.rkt"))
(define worker (build-path repo "test/module-artifact-worker.rkt"))
(define work (simplify-path (make-temporary-file "import-ownership-~a" 'directory (build-path repo "local"))))
(define source (build-path work "source"))
(define collection-roots (make-parameter (list source)))
(define output (build-path work "output"))
(define store (build-path work "store"))
(define main (build-path source "main.rkt"))
(define operations '())
(define browsers '())
(define latest #f)
(define alias-result #f)
(define browser-result #f)
(define expected "(less-than 1 2)\n")
(copy-directory/files fixtures source)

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
  (put! guard (format "~s" (hasheq 'denied (map path->string denied) 'compiled-host '())))
  (define start (current-inexact-milliseconds))
  (define-values (status out err)
    (invoke (find-system-path 'exec-file) (append (list "-y" worker tool guard) args)))
  (put! (build-path work (string-append label ".log")) (string-append out err))
  (unless (zero? status) (error 'import-ownership "~a: ~a~a" label out err))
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
  (check-equal? status 0 err)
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

(test-case "repro: cached transitive .rktl dependencies retain their extension"
  (define entry (build-path source "cache-main.rkt"))
  (define dest (build-path work "cache-output"))
  (define cold (build! "rktl-cold" entry dest))
  (check-run! cold "ok\n")
  (define warm (build! "rktl-no-op" entry dest))
  (no-work! warm)
  (check-run! warm "ok\n"))

(test-case "cached .rktl source selection follows current collection ownership"
  (define select-source
    (parameterize ([current-namespace (module->namespace driver)])
      (namespace-variable-value 'cached-installed-source)))
  (define shadow (build-path work "shadow"))
  (make-directory* shadow)
  (copy-directory/files (build-path source "lib") (build-path shadow "lib"))
  (define wrapper (build-path shadow "lib/wrapper.rktl"))
  (define previous (build-path source "lib/wrapper.rktl"))
  (parameterize ([current-library-collection-paths
                  (append (list shadow source) (current-library-collection-paths))])
    (check-equal? (select-source 'lib/wrapper previous) wrapper))
  (parameterize ([current-library-collection-paths
                  (cons source (current-library-collection-paths))])
    (check-equal? (select-source 'lib/wrapper previous) previous)))

(test-case "repro: a private same-named helper cannot capture the public struct accessor"
  (define-values (status out err) (invoke (find-system-path 'exec-file) (list main)))
  (check-equal? status 0 err)
  (check-equal? err "")
  (check-equal? out expected)
  (set! latest (build! "cold" main output))
  (check-run! latest expected)
  (define index (read-build-index (hash-ref latest 'artifactIndex)))
  (define entry (hash-ref (hash-ref index 'modules) 'lib/resolve))
  (define d (read-module-interface (hash-ref entry 'runtime)))
  (check-not-false (member '(lib/ast relation-operator) (hash-ref d 'imports)))
  (define lower-entry (hash-ref (hash-ref index 'modules) 'lib/lower))
  (define lower (read-expansion-interface (hash-ref lower-entry 'expansion)))
  (define hidden (cdr (assoc 'relation-operator (hash-ref lower 'binding-map))))
  (check-not-eq? hidden 'relation-operator)
  (check-false (member (list 'lib/lower hidden) (hash-ref d 'imports)))
  (define before (snapshot latest))
  (define warm (build! "no-op" main output))
  (no-work! warm)
  (check-run! warm expected)
  (check-equal? (snapshot warm) before))

(test-case "reversing requires preserves the accessor's owner"
  (define resolver (build-path source "lib/resolve.rktl"))
  (put! resolver (string-replace (file->string resolver)
                                "(require \"ast.rktl\" \"lower.rktl\")"
                                "(require \"lower.rktl\" \"ast.rktl\")"))
  (set! latest (build! "reverse-requires" main output))
  (check-run! latest expected))

(test-case "renamed public re-exports and macro-introduced private references remain distinct"
  (define entry (build-path source "aliases.rkt"))
  (define-values (status out err) (invoke (find-system-path 'exec-file) (list entry)))
  (check-equal? status 0 err)
  (check-equal? err "")
  (check-equal? out "equal\nprivate-less\nprivate-other\n")
  (set! alias-result (build! "aliases" entry (build-path work "aliases")))
  (check-run! alias-result out)
  (define index (read-build-index (hash-ref alias-result 'artifactIndex)))
  (define modules (hash-ref index 'modules))
  (define macro-entry (hash-ref modules 'lib/macros))
  (define macro-d (read-expansion-interface (hash-ref macro-entry 'expansion)))
  (define private-name (cdr (assoc 'relation-operator (hash-ref macro-d 'binding-map))))
  (define consumer (read-module-interface (hash-ref (hash-ref modules 'app/aliases) 'runtime)))
  (check-not-false (member (list 'lib/macros private-name) (hash-ref consumer 'imports)))
  (check-not-false (member '(lib/ast relation-operator) (hash-ref consumer 'imports))))

(test-case "implementation-only changes rebuild only the changed provider"
  (define before (snapshot latest))
  (define lower (build-path source "lib/lower.rktl"))
  (put! lower (string-replace (file->string lower) "'less-than" "'less-edited"))
  (set! expected "(less-edited 1 2)\n")
  (set! latest (build! "provider-edit" main output))
  (check-run! latest expected)
  (check-equal? (compiled-ids latest) '("lib/lower"))
  (check-equal? (changed before (snapshot latest)) '("lib/lower"))
  (check-equal? (cddr (hash-ref before 'lib/lower)) (cddr (hash-ref (snapshot latest) 'lib/lower)))
  (no-work! (build! "provider-edit-no-op" main output))
  (define provider-snapshot (snapshot latest))
  (put! main (string-append (file->string main) "(displayln 'consumer-edit)\n"))
  (set! latest (build! "consumer-edit" main output))
  (check-run! latest (string-append expected "consumer-edit\n"))
  (check-equal? (compiled-ids latest) '("app/main"))
  (check-equal? (changed provider-snapshot (snapshot latest)) '("app/main")))

(define published (build-path work "published"))
(define fresh (build-path work "fresh/main.rkt"))
(define denied (list source fixtures output store (build-path work "aliases")))
(define index #f)
(define fresh-result #f)
;; artifact-args : path? path? -> list?
;;   Compile a new consumer from relocated dependencies with original sources denied.
(define (artifact-args catalog dest)
  (list "--dest" dest "--prefix" "fresh" "--artifact-cache" (build-path work "artifact-only-store")
        "--strip-wasm-names" "--artifact-only" "--artifact-index" catalog fresh))

(test-case "fresh source-free consumers keep public and private ownership"
  ;; This package includes the macro provider as well as the accessor and lowerer.
  (set! alias-result (build! "aliases-edited-provider" (build-path source "aliases.rkt") (build-path work "aliases")))
  (set! index (package! alias-result published))
  (put! fresh "#lang webracket/base\n(require lib/ast lib/lower lib/macros)\n(displayln (relation-operator (lower \"<\")))\n(displayln (text-operator \"<\"))\n")
  (define before (digests published))
  (define args (artifact-args index (build-path work "fresh-output")))
  (set! fresh-result (operation! "source-free" args denied))
  (check-run! fresh-result "less-edited\nprivate-less\n")
  (check-equal? (compiled-ids fresh-result) '("fresh/main"))
  (no-work! (operation! "source-free-no-op" args denied))
  (check-equal? (digests published) before))

(test-case "linking needs only runtime interfaces and binaries"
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
  (check-run! r "less-edited\nprivate-less\n"))

(test-case "missing Wasm recovers private binding identities from published expansion artifacts"
  (define target (build-path work "published-without-wasm"))
  (copy-directory/files published target)
  (define catalog (build-path target "artifact-index.rktd"))
  (define modules (hash-ref (read-build-index catalog) 'modules))
  (for ([id '(lib/macros lib/lower)])
    (define interface (hash-ref (hash-ref modules id) 'runtime))
    (delete-file (artifact-binary-path interface (read-module-interface interface))))
  (define before (digests target))
  (define args (artifact-args catalog (build-path work "recovered-output")))
  (define result (operation! "source-free-recovery" args denied))
  (check-run! result "less-edited\nprivate-less\n")
  (check-equal? (compiled-ids result) '("fresh/main" "lib/lower" "lib/macros"))
  (check-equal? (hash-ref result 'recoveries) 2)
  (no-work! (operation! "recovery-no-op" args denied))
  (check-equal? (digests target) before))

(test-case "browser builds and source-free consumers preserve ownership"
  (set! browser-result (build! "browser" (build-path source "aliases.rkt") (build-path work "browser") '("--browser")))
  (browser! "import-ownership-aliases" browser-result "equal\nprivate-less\nprivate-other\n")
  (define target (build-path work "published-browser"))
  (define catalog (package! browser-result target))
  (define args (cons "--browser" (artifact-args catalog (build-path work "fresh-browser"))))
  (define r (operation! "source-free-browser" args (cons (build-path work "browser") denied)))
  (browser! "import-ownership-source-free" r "less-edited\nprivate-less\n")
  (no-work! (operation! "source-free-browser-no-op" args denied)))

(define result-path (build-path work "results.json"))
(call-with-output-file result-path
  (lambda (out) (write-json (hasheq 'operations operations 'browsers browsers) out)) #:exists 'replace)
(printf "IMPORT-OWNERSHIP-RESULTS ~a\n" result-path)
