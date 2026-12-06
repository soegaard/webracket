#lang racket

(require json rackunit racket/runtime-path syntax/modresolve compiler/compilation-path
         "../pkgs/webracket-lib/compiler/module-artifact.rkt"
         "../pkgs/webracket-lib/compiler/expansion-artifact.rkt"
         "../pkgs/webracket-lib/compiler/build-modules.rkt"
         "../pkgs/webracket-lib/compiler/core-interface.rkt"
         "../pkgs/webracket-lib/compiler/link-modules.rkt")

(define-runtime-path repo "..")
(define-runtime-path fixtures "repro-flvectors")
(define driver (build-path repo "pkgs/webracket-lib/compiler/build-modules.rkt"))
(define linker (build-path repo "pkgs/webracket-lib/compiler/link-modules.rkt"))
(define worker (build-path repo "test/module-artifact-worker.rkt"))
(define work (simplify-path (make-temporary-file "flvectors-~a" 'directory (build-path repo "local"))))
(define source (build-path work "source"))
(define collection-roots (make-parameter (list source)))
(define output (build-path work "output"))
(define store (build-path work "store"))
(define main (build-path source "main.rkt"))
(define operations '())
(define browsers '())
(define latest #f)
(define native-host-bytecode '())
(define expected "(#t 40 10.0 790.0 #t #t #t #t #t)\n")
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
  (define host-bytecode (if (null? denied) '() native-host-bytecode))
  (put! guard (format "~s" (hasheq 'denied (map path->string denied) 'compiled-host host-bytecode)))
  (define start (current-inexact-milliseconds))
  (define-values (status out err)
    (invoke (find-system-path 'exec-file)
            (append (if (null? host-bytecode) '("-y") '()) (list worker tool guard) args)))
  (put! (build-path work (string-append label ".log")) (string-append out err))
  (unless (zero? status) (error 'flvectors "~a: ~a~a" label out err))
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

(test-case "repro: native racket/flonum imports execute construction and mutation"
  (define entry (build-path source "primitives.rkt"))
  (define r (build! "direct-repro" entry (build-path work "direct")))
  (check-run! r "3\n(#t #f 7.0)\n"))

(test-case "repro: racket/math uses flvectors and unsafe scalar comparisons"
  (define entry (build-path source "math.rkt"))
  (copy-file (build-path repo "test/repro-native-reexport/math.rkt") entry)
  (define r (build! "math-repro" entry (build-path work "math")))
  (check-run! r "3.141592653589793\n"))

(test-case "native copy and iteration work across Wasm modules"
  (define-values (status out err) (invoke (find-system-path 'exec-file) (list main)))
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

(test-case "flvector representation participates in the core ABI"
  (define descriptor (read-module-interface (hash-ref latest 'core)))
  (define types (hash-ref (hash-ref descriptor 'boundary) 'types))
  ;; Removing this new representation models an earlier incompatible core.
  ;; without-flvectors : datum? -> datum?
  ;;   Remove only the new array and heap declarations from an ABI model.
  (define (without-flvectors v)
    (cond [(pair? v)
           (for/list ([child (in-list v)]
                      #:unless (match child [`(type ,(or '$F64Array '$FlVector) ,_ ...) #t] [_ #f]))
             (without-flvectors child))]
          [else v]))
  (check-not-equal? types (without-flvectors types))
  (define old-boundary (hash-set (hash-ref descriptor 'boundary) 'types (without-flvectors types)))
  (check-not-equal? (core-interface-abi old-boundary 'node) (hash-ref descriptor 'runtime-abi))
  (define bad (build-path work "incompatible-core.wri"))
  (write-module-interface! bad (hash-set descriptor 'runtime-abi (core-interface-abi old-boundary 'node)))
  (check-exn #rx"incompatible runtime ABI"
             (lambda () (link-module-artifacts 'app/main bad (hash-ref latest 'interfaces)
                                                     (build-path work "bad-link")))))

(test-case "implementation and consumer edits rebuild only their own modules"
  (define before (snapshot latest))
  (define library (build-path source "lib/vectors.rkt"))
  (put! library (string-replace (file->string library) "v 0 10.0" "v 0 20.0"))
  (set! expected "(#t 40 20.0 800.0 #t #t #t #t #t)\n")
  (set! latest (build! "provider-edit" main output))
  (check-run! latest expected)
  (check-equal? (compiled-ids latest) '("app/lib/vectors"))
  (check-equal? (changed before (snapshot latest)) '("app/lib/vectors"))
  (check-equal? (cddr (hash-ref before 'app/lib/vectors)) (cddr (hash-ref (snapshot latest) 'app/lib/vectors)))
  (no-work! (build! "provider-edit-no-op" main output))
  (define before-consumer (snapshot latest))
  (put! main (string-append (file->string main) "(displayln 'consumer-edit)\n"))
  (set! latest (build! "consumer-edit" main output))
  (check-run! latest (string-append expected "consumer-edit\n"))
  (check-equal? (compiled-ids latest) '("app/main"))
  (check-equal? (changed before-consumer (snapshot latest)) '("app/main")))

(define published (build-path work "published"))
(define fresh (build-path work "fresh/main.rkt"))
(define denied (list source fixtures output store (build-path work "direct") (build-path work "math")))
(define index #f)
(define fresh-result #f)
(define fresh-expected "(3 20.0 23.0 #t)\n(1.0 #t 536870912 9223372036854775808)\n")

;; artifact-args : path? path? -> list?
;;   Build a new consumer from published interfaces with dependency sources denied.
(define (artifact-args catalog dest)
  (list "--dest" dest "--prefix" "fresh" "--artifact-cache" (build-path work "artifact-only-store")
        "--strip-wasm-names" "--artifact-only" "--artifact-index" catalog fresh))

(test-case "source-free consumers exchange flvectors with published providers"
  (set! index (package! latest published))
  ;; The compiler itself uses native flvectors. Permit its installed bytecode,
  ;; while denying source reads for both native and application dependencies.
  (define native-sources
    (map (lambda (spec) (resolve-module-path spec #f)) '(racket/flonum racket/private/vector-wraps)))
  (set! native-host-bytecode
        (for/list ([path (in-list native-sources)])
          (define compiled (get-compilation-bytecode-file path))
          (check-true (file-exists? compiled))
          (list (path->string path) (path->string compiled))))
  (set! denied (append denied native-sources))
  (put! fresh
        (string-append
         "#lang webracket/base\n"
         "(require racket/flonum app/lib/vectors\n"
         "         (only-in racket/flonum [fl- subtract-flonums] [fl< ordered-flonums?]))\n"
         "(define v (samples-copy (make-samples)))\n"
         "(change-first! v)\n"
         "(displayln (list (flvector-length v) (flvector-ref v 0) (samples-sum v)\n"
         "                 (eqv? (flvector-ref literal-sample 1) -0.0)))\n"
         "(define (invoke proc args) (apply proc args))\n"
         "(displayln (list (subtract-flonums 10.0 2.0 3.0 4.0)\n"
         "                 (invoke ordered-flonums? (list 1.0 2.0 3.0))\n"
         "                 (fl->exact-integer (->fl 536870912))\n"
         "                 (flbit-field -0.0 0 64)))\n"))
  (define before (digests published))
  (define args (artifact-args index (build-path work "fresh-output")))
  (set! fresh-result (operation! "source-free" args denied))
  (check-run! fresh-result fresh-expected)
  (check-equal? (compiled-ids fresh-result) '("fresh/main"))
  (no-work! (operation! "source-free-no-op" args denied))
  (check-equal? (digests published) before))

(test-case "runtime-only linking needs no expansion files or source"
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
  (check-run! r fresh-expected))

(test-case "source-free recovery recreates flvector literals and native provider code"
  (define target (build-path work "published-without-wasm"))
  (copy-directory/files published target)
  (define catalog (build-path target "artifact-index.rktd"))
  (define modules (hash-ref (read-build-index catalog) 'modules))
  (for ([id '(app/lib/vectors racket/flonum)])
    (define interface (hash-ref (hash-ref modules id) 'runtime))
    (delete-file (artifact-binary-path interface (read-module-interface interface))))
  (define before (digests target))
  (define args (artifact-args catalog (build-path work "recovered-output")))
  (define result (operation! "source-free-recovery" args denied))
  (check-run! result fresh-expected)
  (check-equal? (compiled-ids result) '("app/lib/vectors" "fresh/main" "racket/flonum"))
  (check-equal? (hash-ref result 'recoveries) 2)
  (no-work! (operation! "recovery-no-op" args denied))
  (check-equal? (digests target) before))

(test-case "browser and source-free browser consumers share flvector types"
  (define r (build! "browser" main (build-path work "browser") '("--browser")))
  (browser! "flvectors-native-provider" r (string-append expected "consumer-edit\n"))
  (define target (build-path work "published-browser"))
  (define catalog (package! r target))
  (define args (cons "--browser" (artifact-args catalog (build-path work "fresh-browser"))))
  (define fresh-r (operation! "source-free-browser" args (cons (build-path work "browser") denied)))
  (browser! "flvectors-source-free" fresh-r fresh-expected)
  (no-work! (operation! "source-free-browser-no-op" args denied)))

(define result-path (build-path work "results.json"))
(call-with-output-file result-path
  (lambda (out) (write-json (hasheq 'operations operations 'browsers browsers) out)) #:exists 'replace)
(printf "FLVECTOR-ARTIFACT-RESULTS ~a\n" result-path)
