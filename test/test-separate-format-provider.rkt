#lang racket

(require json rackunit racket/runtime-path compiler/compilation-path
         "../pkgs/webracket-lib/compiler/module-artifact.rkt"
         "../pkgs/webracket-lib/compiler/expansion-artifact.rkt"
         "../pkgs/webracket-lib/compiler/build-modules.rkt"
         "../pkgs/webracket-lib/compiler/webify/io-format-provider.rkt")

(define-runtime-path repo "..")
(define-runtime-path fixtures "repro-separate-format")
(define driver (build-path repo "pkgs/webracket-lib/compiler/build-modules.rkt"))
(define worker (build-path repo "test/module-artifact-worker.rkt"))
(define work (simplify-path (make-temporary-file "separate-format-~a" 'directory (build-path repo "local"))))
(define source (build-path work "source"))
(define providers (build-path work "racket-src"))
(define output (build-path work "output"))
(define store (build-path work "store"))
(define main (build-path source "main.rkt"))
(define operations '())
(define browsers '())
(define latest #f)
(define browser-result #f)
(define sequence-result #f)
(define sequence-output #f)
(define expected "host:7\nok|(1 2)|'value|ff|Z|~\n#t\n#t\n43\n#t\n#t\n#t\n#t\n")
(copy-directory/files fixtures source)
(make-directory* (build-path providers "io"))
(copy-directory/files (build-path repo "racket-src/io/format") (build-path providers "io/format"))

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
      (putenv "PLTCOLLECTS" (format "~a:~a:" source (build-path repo "pkgs")))
      (apply system*/exit-code executable (map (lambda (v) (if (path? v) (path->string v) v)) args))))
  (values status (get-output-string out) (get-output-string err)))

;; operation! : string? list? [list?] [list?] -> hash?
;;   Deny producer reads and retain individual stage counts, timings, and sizes.
(define (operation! label args [denied '()] [compiled-host '()]) ; Defaults: sources available, ordinary host loading.
  (define guard (build-path work (string-append label ".guard.rktd")))
  (put! guard (format "~s" (hasheq 'denied (map path->string denied) 'compiled-host compiled-host)))
  (define start (current-inexact-milliseconds))
  (define-values (status out err)
    (invoke (find-system-path 'exec-file) (append (list "-y" worker driver guard) args)))
  (put! (build-path work (string-append label ".log")) (string-append out err))
  (unless (zero? status) (error 'separate-format "~a: ~a~a" label out err))
  (check-equal? err "")
  (define r (hash-set* (string->jsexpr out) 'case label 'wallMilliseconds (- (current-inexact-milliseconds) start)))
  (set! operations (append operations (list r)))
  (printf "~a: compile ~a ms, link ~a ms, expand ~a, compile ~a, assemble ~a, link ~a\n"
          label (hash-ref r 'compileMilliseconds) (hash-ref r 'linkMilliseconds)
          (hash-ref r 'expansions) (hash-ref r 'compilations) (hash-ref r 'assemblies) (hash-ref r 'links))
  (flush-output)
  r)

;; build! : string? path? path? [list?] [list?] -> hash?
;;   Use copied provider sources so implementation edits never modify the compiler checkout.
(define (build! label entry dest [options '()] [denied '()]) ; Defaults: live Node build.
  (operation! label (append (list "--dest" dest "--prefix" "app" "--artifact-cache" store
                                 "--collection" "racket-src" providers) options (list entry)) denied))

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

(test-case "the staged source registry preserves canonical identities"
  (for ([id '(racket-src/io/format/main-web racket-src/io/format/printf-web
             racket-src/io/format/printf-adapter racket-src/racket/format-web)])
    (check-equal? (io-format-provider-source-identity (io-format-provider-source-path id)) id))
  (check-false (io-format-provider-source-identity main)))

(test-case "formatting, re-exports, host phases, ports, and contracts execute correctly"
  (define-values (status out err) (invoke (find-system-path 'exec-file) (list main)))
  (check-equal? status 0 err)
  (check-equal? err "")
  (check-equal? out expected)
  (set! latest (build! "cold" main output))
  (check-run! latest expected)
  (define ids (hash-keys (snapshot latest)))
  (for ([id '(racket-src/io/format/main-web racket-src/io/format/printf-web racket-src/io/format/printf-adapter)])
    (check-not-false (memq id ids)))
  (define index (read-build-index (hash-ref latest 'artifactIndex)))
  (define exports (hash-ref (hash-ref index 'modules) 'app/exports))
  (define d (read-expansion-interface (hash-ref exports 'expansion)))
  (for ([name '(format fprintf printf eprintf)])
    (check-equal? (assoc name (hash-ref d 'runtime-exports)) (list name io-format-provider-name name))))

(test-case "no-op and implementation edits preserve independent compilation and the core ABI"
  (define before (snapshot latest))
  (define warm (build! "no-op" main output))
  (no-work! warm)
  (check-run! warm expected)
  (check-equal? (snapshot warm) before)
  (put! main (string-replace (file->string main) "user:format 43" "user:format 44"))
  (set! expected (string-replace expected "\n43\n" "\n44\n"))
  (define consumer (build! "consumer-edit" main output))
  (check-run! consumer expected)
  (check-equal? (compiled-ids consumer) '("app/main"))
  (check-equal? (changed before (snapshot consumer)) '("app/main"))
  (define implementation (build-path providers "io/format/main-web.rkt"))
  (put! implementation (string-replace (file->string implementation) "(if a \"#t\" \"#f\")" "(if a \"#changed\" \"#f\")"))
  (set! expected (string-append (substring expected 0 (- (string-length expected) 3)) "#changed\n"))
  (set! latest (build! "provider-edit" main output))
  (check-run! latest expected)
  (check-equal? (compiled-ids latest) '("racket-src/io/format/main-web"))
  (check-equal? (changed (snapshot consumer) (snapshot latest)) '("racket-src/io/format/main-web"))
  (check-equal? (cddr (hash-ref (snapshot consumer) io-format-provider-name))
                (cddr (hash-ref (snapshot latest) io-format-provider-name)))
  (no-work! (build! "provider-edit-no-op" main output))
  (set! browser-result (build! "browser" main (build-path work "browser") '("--browser")))
  (browser! "separate-format" browser-result expected))

(test-case "sequence error formatting runs through the native iteration provider"
  (define entry (build-path source "sequence-error.rkt"))
  (define-values (status out err) (invoke (find-system-path 'exec-file) (list entry)))
  (check-equal? status 0 err)
  (check-equal? err "")
  (check-regexp-match #rx"for: expected a sequence" out)
  (set! sequence-output out)
  (set! sequence-result (build! "sequence-error" entry (build-path work "sequence")))
  (check-run! sequence-result out)
  (define index (read-build-index (hash-ref sequence-result 'artifactIndex)))
  (define kw (hash-ref (hash-ref index 'modules) 'webracket/private/kw))
  (define d (read-expansion-interface (hash-ref kw 'expansion)))
  (check-false (member '(0 webracket/private/kw) (hash-ref d 'requires)))
  (browser! "separate-format-sequence-error"
            (build! "sequence-error-browser" entry (build-path work "sequence-browser") '("--browser")) out))

(test-case "built-in port parameters respect nested bindings, setters, and exception restoration"
  (define entry (build-path source "ports.rkt"))
  (define-values (status out err) (invoke (find-system-path 'exec-file) (list entry)))
  (check-equal? status 0 err)
  (check-equal? err "")
  (check-equal? out "#t\n#t\n#t\n")
  (check-run! (build! "ports" entry (build-path work "ports")) out)
  (browser! "separate-format-port-parameters"
            (build! "ports-browser" entry (build-path work "ports-browser") '("--browser")) out))

(test-case "dormant tests, host-only formatting, and user format bindings emit no formatter Wasm"
  (for ([name '("dormant" "phase-only" "plain")] [text '("42\n" "ff\n" "43\n")])
    (define result (build! name (build-path source (string-append name ".rkt")) (build-path work name)))
    (check-run! result text)
    (check-false (hash-has-key? (snapshot result) io-format-provider-name))
    (define index (read-build-index (hash-ref result 'artifactIndex)))
    (for ([(id entry) (in-hash (hash-ref index 'modules))] #:when (pair? (module-id-submodules id)))
      (check-false (hash-ref entry 'runtime #f)))
    (when (equal? name "dormant")
      (define child (hash-ref (hash-ref index 'modules) (module-id 'app/dormant '(test))))
      (define d (read-expansion-interface (hash-ref child 'expansion)))
      (check-not-false (memq 'racket-src/racket/format-web (hash-ref d 'deferred-runtime-requires))))))

(define package (build-path work "published"))
(define relocated #f)
(define fresh (build-path work "fresh/main.rkt"))
(define denied (list source providers output store (build-path repo "racket-src/io/format")))
;; artifact-args : path? path? [path?] -> list?
;;   A new consumer gets dependency artifacts only; producer sources are forbidden.
(define (artifact-args index dest [entry fresh]) ; Default: the formatting consumer.
  (list "--dest" dest "--prefix" "fresh" "--artifact-cache" (build-path work "artifact-only-store")
        "--artifact-only" "--artifact-index" index entry))

(test-case "a fresh consumer compiles and links with formatter sources unavailable"
  (set! relocated (package! latest package))
  (put! fresh "#lang webracket/base\n(require app/exports)\n(displayln (format \"~a\" #t))\n")
  (define before (digests package))
  (define args (artifact-args relocated (build-path work "fresh-out")))
  (define result (operation! "source-free" args denied))
  (check-run! result "#changed\n")
  (check-equal? (compiled-ids result) '("fresh/main"))
  (no-work! (operation! "source-free-no-op" args denied))
  (check-equal? (digests package) before))

(test-case "source-free browser linking preserves the published formatter"
  (define target (build-path work "published-browser"))
  (define index (package! browser-result target))
  (define before (digests target))
  (define args (cons "--browser" (artifact-args index (build-path work "fresh-browser-out"))))
  (define result (operation! "source-free-browser" args (cons (build-path work "browser") denied)))
  (browser! "separate-format-source-free" result "#changed\n")
  (no-work! (operation! "source-free-browser-no-op" args denied))
  (check-equal? (digests target) before))

(test-case "native kernel ownership survives source-free iteration-provider declarations"
  (define target (build-path work "published-sequence"))
  (define index (package! sequence-result target))
  (define entry (build-path work "fresh-sequence/main.rkt"))
  (put! entry "#lang webracket/base\n(require app/sequence-error)\n(displayln 'recovered)\n")
  (define before (digests target))
  (define args (artifact-args index (build-path work "fresh-sequence-out") entry))
  (define denied-sequence
    ;; The producer's host language used the installed formatter bytecode
    ;; before discovering its runtime dependency. Keep that toolchain input,
    ;; but forbid its sources and the entire copied runtime-provider tree.
    (append (remove (build-path repo "racket-src/io/format") denied)
            (list (build-path work "sequence")
                  (build-path repo "pkgs/webracket/private/kw.rkt"))
            (map io-format-provider-source-path
                 '(racket-src/io/format/main-web racket-src/io/format/printf-web
                   racket-src/io/format/printf-adapter))))
  ;; These installed bytecode files belong to the host language as well as
  ;; having separately published runtime implementations. Native expansion
  ;; keeps its own instances; it must not probe their unavailable sources.
  (define host-bytecode
    (for/list ([path (in-list
                     (cons (build-path repo "pkgs/webracket/private/kw.rkt")
                           (map io-format-provider-source-path
                                '(racket-src/io/format/main-web racket-src/io/format/printf-web
                                  racket-src/io/format/printf-adapter))))])
      (define compiled (get-compilation-bytecode-file path))
      (check-true (file-exists? compiled))
      (list (path->string path) (path->string compiled))))
  (define result (operation! "source-free-sequence" args denied-sequence host-bytecode))
  (check-run! result (string-append sequence-output "recovered\n"))
  (no-work! (operation! "source-free-sequence-no-op" args denied-sequence host-bytecode))
  (check-equal? (digests target) before))

(test-case "missing formatter Wasm is recovered from published bytecode and cached"
  (define target (build-path work "published-without-wasm"))
  (copy-directory/files package target)
  (define index (build-path target "artifact-index.rktd"))
  (define entry (hash-ref (hash-ref (read-build-index index) 'modules) io-format-provider-name))
  (define interface (hash-ref entry 'runtime))
  (delete-file (artifact-binary-path interface (read-module-interface interface)))
  (define before (digests target))
  (define args (artifact-args index (build-path work "recovered-out")))
  (define result (operation! "source-free-recover" args denied))
  (check-run! result "#changed\n")
  (check-equal? (compiled-ids result) '("fresh/main" "racket-src/io/format/main-web"))
  (check-equal? (hash-ref result 'recoveries) 1)
  (no-work! (operation! "source-free-recover-no-op" args denied))
  (check-equal? (digests target) before))

(define result-path (build-path work "results.json"))
(call-with-output-file result-path
  (lambda (out) (write-json (hasheq 'operations operations 'browsers browsers) out)) #:exists 'replace)
(printf "RESULTS ~a\n" result-path)
