#lang racket

(require json rackunit racket/runtime-path compiler/compilation-path syntax/modresolve
         "../pkgs/webracket-lib/compiler/module-artifact.rkt"
         "../pkgs/webracket-lib/compiler/expansion-artifact.rkt"
         "../pkgs/webracket-lib/compiler/build-modules.rkt")

(define-runtime-path repo "..")
(define-runtime-path fixtures "repro-generated-import-ownership")
(define driver (build-path repo "pkgs/webracket-lib/compiler/build-modules.rkt"))
(define worker (build-path repo "test/module-artifact-worker.rkt"))
(define work (simplify-path (make-temporary-file "generated-import-ownership-~a" 'directory (build-path repo "local"))))
(define source (build-path work "app"))
(define store (build-path work "store"))
(define output (build-path work "output"))
(define operations '())
(define browsers '())
(define compiled-host '())
(copy-directory/files fixtures source)

;; put! : path? string? -> void?
;;   Keep controlled inputs and execution receipts inside the test directory.
(define (put! path text)
  (make-directory* (path-only path))
  (display-to-file text path #:exists 'replace))

;; invoke : path-string? list? -> (values integer? string? string?)
;;   Capture exact output in a fresh process with the selected host toolchain.
(define (invoke executable args)
  (define out (open-output-string))
  (define err (open-output-string))
  (define status
    (parameterize ([current-directory repo] [current-output-port out] [current-error-port err]
                   [current-environment-variables (environment-variables-copy (current-environment-variables))])
      (putenv "PLTCOLLECTS" (format "~a:~a:" work (build-path repo "pkgs")))
      (apply system*/exit-code executable (map (lambda (v) (if (path? v) (path->string v) v)) args))))
  (values status (get-output-string out) (get-output-string err)))

;; build! : string? path? path? list? list? [path?] -> hash?
;;   Build through the source-isolation driver and retain actual stage counters.
(define (build! label entry dest options denied [cache store]) ; Default: reuse this test's artifact store.
  (define guard (build-path work (string-append label ".guard.rktd")))
  (put! guard (format "~s" (hasheq 'denied (map path->string denied) 'compiled-host compiled-host)))
  (define started (current-inexact-milliseconds))
  (define-values (status out err)
    (invoke (find-system-path 'exec-file)
            (append (if (null? compiled-host) '("-y") '())
                    (list worker driver guard "--dest" dest "--artifact-cache" cache "--strip-wasm-names")
                    options (list entry))))
  (put! (build-path work (string-append label ".log")) (string-append out err))
  (unless (zero? status) (error 'generated-import-test "~a: ~a~a" label out err))
  (check-equal? err "")
  (define r (hash-set* (string->jsexpr out) 'case label 'wallMilliseconds (- (current-inexact-milliseconds) started)))
  (set! operations (append operations (list r)))
  (printf "~a: ~a ms; expand ~a, recover ~a, compile ~a, link ~a\n" label
          (hash-ref r 'milliseconds) (hash-ref r 'expansions) (hash-ref r 'recoveries)
          (hash-ref r 'compilations) (hash-ref r 'links))
  (flush-output)
  r)

;; check-run! : hash? string? -> void?
;;   Check exact values and initializer output, not only exit status.
(define (check-run! r expected)
  (define-values (status out err) (invoke (find-executable-path "node") (list (hash-ref r 'host))))
  (put! (path-replace-extension (string->path (hash-ref r 'host)) #".execution.json")
        (jsexpr->string (hasheq 'exitCode status 'stdout out 'stderr err)))
  (check-equal? status 0 err)
  (check-equal? err "")
  (check-equal? out (string-append expected "#<void>\n")))

;; browser! : string? hash? string? -> void?
;;   Schedule exact browser output checks with all linked modules counted.
(define (browser! label r expected)
  (set! browsers (append browsers (list (hasheq 'case label 'host (hash-ref r 'host)
    'expected (list (string-append expected "#<void>")) 'wasmRequests (add1 (length (hash-ref r 'interfaces))))))))

;; no-work! : hash? -> void?
;;   Verify reuse at every stage rather than inferring it from a fast build.
(define (no-work! r)
  (for ([key '(expansions recoveries compilerInvocations compilations assemblies links)])
    (check-equal? (hash-ref r key) 0 (symbol->string key))))

;; snapshot : hash? -> hash?
;;   Track Wasm content, timestamps, and public interfaces independently.
(define (snapshot r)
  (for/hasheq ([path (in-list (cons (hash-ref r 'core) (hash-ref r 'interfaces)))])
    (define d (read-module-interface path))
    (define binary (artifact-binary-path path d))
    (values (hash-ref d 'id) (list (artifact-file-digest binary) (file-or-directory-modify-seconds binary)
                                  (hash-ref d 'interface-hash)))))

;; changed : hash? hash? -> list?
;;   Identify rebuilt modules without hard-coding generated artifact names.
(define (changed before after)
  (sort (for/list ([(id value) (in-hash after)] #:unless (equal? value (hash-ref before id #f))) id) symbol<?))

;; digests : path? -> hash?
;;   Check that recovering artifacts never rewrites the published input package.
(define (digests directory)
  (for/hash ([p (in-directory directory)] #:when (file-exists? p))
    (values (find-relative-path directory p) (artifact-file-digest p))))

(for ([name '("lazy" "match" "included" "reader" "kernel-number" "number-ownership")]
      [expected '("3\n" "3\n" "3\n" "3\n" "42\n" "(42 42 16 user-number)\n")])
  (test-case (format "~a repro works in serial and parallel builds" name)
    (define entry (build-path source (string-append name ".rkt")))
    (define-values (status out err) (invoke (find-system-path 'exec-file) (list entry)))
    (check-equal? status 0 err)
    (check-equal? err "")
    (check-equal? out expected)
    (define dest (build-path work (string-append name "-out")))
    (define options '("--prefix" "app" "--jobs" "1"))
    (define r (build! (string-append name "-cold") entry dest options '()))
    (check-run! r out)
    (define before (snapshot r))
    (define warm (build! (string-append name "-no-op") entry dest options '()))
    (no-work! warm)
    (check-equal? (snapshot warm) before)
    (check-run! warm out)
    (browser! name (build! (string-append name "-browser") entry
                          (build-path work (string-append name "-browser"))
                          '("--prefix" "app" "--browser" "--jobs" "8") '()) out)))

(test-case "user templates, incremental changes, and source-free expansion retain ownership"
  (define main (build-path source "main.rkt"))
  (define options '("--prefix" "app" "--jobs" "8"))
  (define expected "payload-init\n41\n3\n3\n")
  (define-values (status out err) (invoke (find-system-path 'exec-file) (list main)))
  (check-equal? status 0 err)
  (check-equal? err "")
  (check-equal? out expected)
  (define cold (build! "user-template" main output options '()))
  (check-run! cold expected)
  (define before (snapshot cold))
  (define warm (build! "user-template-no-op" main output options '()))
  (no-work! warm)
  (check-equal? (snapshot warm) before)
  (define payload (build-path source "payload.rkt"))
  (put! payload (string-replace (file->string payload) "41" "42"))
  (set! expected "payload-init\n42\n3\n3\n")
  (define edited (build! "implementation-edit" main output options '()))
  (check-run! edited expected)
  (check-equal? (changed before (snapshot edited)) '(app/payload))
  (check-equal? (hash-ref edited 'compilations) 1)
  (define macros (build-path source "macros.rkt"))
  (put! macros (string-replace (file->string macros) "'(1 2 3)" "'(1 2 4)"))
  (set! expected "payload-init\n42\n4\n3\n")
  (define macro-edit (build! "macro-edit" main output options '()))
  (check-run! macro-edit expected)
  (define updates (changed (snapshot edited) (snapshot macro-edit)))
  (check-not-false (memq 'app/main updates))
  (for ([id (in-list updates)]) (check-not-false (memq id '(app/main app/macros))))
  (define reused (build! "macro-edit-no-op" main output options '()))
  (no-work! reused)
  (check-run! reused expected)
  (define nested (build-path source "included/nested.rktl"))
  (put! nested (string-replace (file->string nested) "'(1 2 3)" "'(1 2 4)"))
  (set! expected "payload-init\n42\n4\n4\n")
  (define include-edit (build! "include-edit" main output options '()))
  (check-run! include-edit expected)
  (check-equal? (changed (snapshot macro-edit) (snapshot include-edit)) '(app/main))
  (check-equal? (hash-ref include-edit 'compilations) 1)
  (no-work! (build! "include-edit-no-op" main output options '()))
  (define browser-result (build! "user-browser" main (build-path work "browser")
                                 (append options '("--browser")) '()))
  (browser! "user-template" browser-result expected)
  (define published (build-path work "published"))
  (make-directory* published)
  (copy-file (hash-ref include-edit 'artifactIndex) (build-path published "artifact-index.rktd"))
  (copy-directory/files (build-path output "artifacts") (build-path published "artifacts"))
  (define index-path (build-path published "artifact-index.rktd"))
  (define index (read-build-index index-path))
  (define runtime (hash-ref (hash-ref (hash-ref index 'modules) 'app/main) 'runtime))
  (define missing (artifact-binary-path runtime (read-module-interface runtime)))
  (rename-file-or-directory missing (path-replace-extension missing #".unavailable"))
  (define immutable (digests published))
  (define unavailable (build-path work "unavailable"))
  (rename-file-or-directory source unavailable)
  (define host-sources (map (lambda (id) (resolve-module-path id #f)) '(racket/lazy-require racket/runtime-path)))
  (set! compiled-host (for/list ([p (in-list host-sources)])
                        (define bytecode (get-compilation-bytecode-file p))
                        (check-true (file-exists? bytecode))
                        (list (path->string p) (path->string bytecode))))
  (define denied (append host-sources (list source unavailable store output (build-path work "browser"))))
  (define consumer (build-path work "consumer/main.rkt"))
  (put! consumer "#lang webracket/base\n(require app/macros app/main)\n(displayln (answer))\n(displayln (compute-last))\n")
  (define recovery-options (list "--prefix" "consumer" "--jobs" "8" "--artifact-index" index-path))
  (define recovered (build! "source-free-recovery" consumer (build-path work "recovered")
                            recovery-options denied (build-path work "recovery-store")))
  (check-equal? (hash-ref recovered 'recoveries) 1)
  (check-equal? (hash-ref recovered 'expansions) 1)
  (check-run! recovered (string-append expected "4\n4\n"))
  (check-equal? (digests published) immutable)
  (define recovery-warm (build! "source-free-no-op" consumer (build-path work "recovered")
                                recovery-options denied (build-path work "recovery-store")))
  (no-work! recovery-warm)
  (check-run! recovery-warm (string-append expected "4\n4\n")))

(call-with-output-file (build-path work "results.json")
  (lambda (out) (write-json (hasheq 'operations operations 'browsers browsers) out) (newline out)) #:exists 'replace)
(printf "RESULTS ~a\n" (build-path work "results.json"))
