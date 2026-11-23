#lang racket

(require json rackunit racket/runtime-path
         "../pkgs/webracket-lib/compiler/module-artifact.rkt"
         "../pkgs/webracket-lib/compiler/expansion-artifact.rkt"
         "../pkgs/webracket-lib/compiler/build-modules.rkt")

(define-runtime-path repo "..")
(define driver (build-path repo "pkgs/webracket-lib/compiler/build-modules.rkt"))
(define linker (build-path repo "pkgs/webracket-lib/compiler/link-modules.rkt"))
(define worker (build-path repo "test/module-artifact-worker.rkt"))
(define work (simplify-path (make-temporary-file "installed-modules-~a" 'directory (build-path repo "local"))))
(define installed (build-path work "installed"))
(define collection (build-path installed "discovery-fixture"))
(define source (build-path work "app"))
(define root (build-path source "main.rkt"))
(define output (build-path work "output"))
(define store (build-path work "store"))
(define operations '())
(define browsers '())
(define latest #f)
(define expected "value-init\nlibrary-init\n42\n")
(define collection-roots (make-parameter (list installed)))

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
  (put! guard (format "~s" (map path->string denied)))
  (define start (current-inexact-milliseconds))
  (define-values (status out err)
    (invoke (find-system-path 'exec-file) (append (list "-y" worker tool guard) args)))
  (put! (build-path work (string-append label ".log")) (string-append out err))
  (unless (zero? status) (error 'installed-module-test "~a: ~a~a" label out err))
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
                                               'wasmRequests (add1 (length (hash-ref result 'interfaces))))))))

(define main-text "#lang webracket/base\n(require discovery-fixture)\n(displayln (+ (answer) (extra)))\n")
(define library-text "#lang racket/base\n(require \"value.rkt\" (for-syntax racket/base \"helper.rkt\"))\n(provide answer extra)\n(displayln 'library-init)\n(define-syntax (extra stx) (datum->syntax stx number))\n(module unused racket/base (provide unused) (define unused 20))\n")
(put! root main-text)
(put! (build-path collection "main.rkt") library-text)
(put! (build-path collection "value.rkt") "#lang racket/base\n(require racket/include)\n(provide answer)\n(include \"constant.rktl\")\n(displayln 'value-init)\n(define (answer) constant)\n")
(put! (build-path collection "constant.rktl") "(define constant 40)\n")
(put! (build-path collection "helper.rkt") "#lang racket/base\n(provide number)\n(define number 2)\n")
(put! (build-path collection "primitives.rkt") "#lang racket/base\n(provide append (rename-out [add1 next]))\n")
(define primitive-root (build-path work "primitive/main.rkt"))
(put! primitive-root "#lang webracket/base\n(require (rename-in discovery-fixture/primitives [append imported-append]))\n(unless (and (eq? append imported-append) (eq? add1 next)) (error 'primitive-identity))\n(displayln (imported-append (list 1) (list (next 1))))\n")

(test-case "confirmed primitive re-export repro retains canonical and renamed bindings"
  (define r (build! "primitive-reexports" primitive-root (build-path work "primitive-out")))
  (define index (read-build-index (hash-ref r 'libraryIndex)))
  (define d (read-expansion-interface (hash-ref (hash-ref (hash-ref index 'modules) 'discovery-fixture/primitives) 'expansion)))
  (check-not-false (member '(append #%kernel append) (hash-ref d 'runtime-exports)))
  (check-not-false (member '(next #%kernel add1) (hash-ref d 'runtime-exports)))
  (check-run! r "(1 2)\n")
  (define b (build! "primitive-reexports-browser" primitive-root (build-path work "primitive-browser") '("--browser")))
  (browser! "primitive-reexports" b "(1 2)\n"))

(test-case "user-defined names matching core primitives retain their defining module"
  (define fake (build-path work "fake/main.rkt"))
  (put! (build-path work "fake/lib.rkt") "#lang racket/base\n(provide append)\n(define (append a b) 99)\n")
  (put! (build-path work "fake/alias.rkt") "#lang racket/base\n(require \"lib.rkt\")\n(provide append)\n")
  (put! fake "#lang webracket/base\n(require \"alias.rkt\")\n(displayln (append '() '()))\n")
  (check-run! (build! "same-name-user-binding" fake (build-path work "fake-out")) "99\n"))

(test-case "repro: installed provider binding is discovered without collection or alias flags"
  (define provider (build-path work "provider/main.rkt"))
  (put! provider "#lang webracket/base\n(require webracket/function)\n(displayln ((const 42)))\n")
  (define result (build! "provider-cold" provider (build-path work "provider-out")))
  (check-equal? (stage-ids result "expand") '("app/main" "webracket/function"))
  (check-run! result "42\n")
  (define b (build! "provider-browser" provider (build-path work "provider-browser") '("--browser")))
  (browser! "installed-provider" b "42\n"))

(test-case "existing provider policy and implicit runtime adapters are discovered"
  (define provider (build-path work "policy/main.rkt"))
  (put! provider "#lang webracket/base\n(require racket/hash)\n(displayln (hash-ref (hash-union (hash 'a 1) (hash 'b 2)) 'b))\n")
  (define result (build! "provider-policy" provider (build-path work "policy-out")))
  (check-equal? (stage-ids result "expand") '("app/main" "webracket/hash" "webracket/private/kw"))
  (check-run! result "2\n"))

(test-case "an explicit alias discovers its installed target in an empty store"
  (define main (build-path work "alias-provider/main.rkt"))
  (put! main "#lang webracket/base\n(require racket/function)\n(displayln ((const 42)))\n")
  (define r (build! "alias-provider" main (build-path work "alias-provider-out")
                    '("--alias" "racket/function" "webracket/function") '() (build-path work "alias-store")))
  (check-run! r "42\n"))

(test-case "explicit aliases override a rewritten provider name"
  (define main (build-path work "policy-override/main.rkt"))
  (put! main "#lang webracket/base\n(require racket/hash)\n(displayln (hash-ref (hash-union (hash 'a 1) (hash 'b 2)) 'b))\n")
  (put! (build-path work "policy-override/override.rkt") "#lang racket/base\n(provide hash-union)\n(define (hash-union . hashes) (hash 'b 99))\n")
  (define r (build! "policy-override" main (build-path work "policy-override-out") '("--alias" "racket/hash" "app/override")))
  (check-equal? (stage-ids r "expand") '("app/main" "app/override"))
  (check-run! r "99\n"))

(test-case "provider-owned re-exports never select the bootstrap format primitive"
  (define main (build-path work "format-export/main.rkt"))
  (put! main "#lang racket/base\n(provide format)\n")
  ;; Native re-exports can be published for host expansion without promising
  ;; a Wasm implementation. Diagnose an unsupported binding only when used.
  (define result (build! "format-export" main (build-path work "format-export-out")))
  (define descriptor (read-module-interface (hash-ref result 'rootInterface)))
  (check-false (assoc 'format (hash-ref descriptor 'exports)))
  (check-equal? (hash-ref descriptor 'unavailable-runtime-exports)
                '((format #%kernel format 0)))
  (check-run! result "")
  (define consumer (build-path work "format-export/consumer.rkt"))
  (put! consumer "#lang webracket/base\n(require (rename-in \"main.rkt\" [format exported-format]))\n(displayln (exported-format \"~a\" 42))\n")
  (check-exn #rx"unsupported native runtime binding format from #%kernel"
             (lambda () (build! "format-use" consumer (build-path work "format-use-out")))))

(test-case "repro: installed runtime and macro dependencies are automatically built"
  (define-values (status out err) (invoke (find-system-path 'exec-file) (list "-y" root)))
  (check-equal? status 0 err)
  (check-equal? out expected)
  (check-equal? err "")
  (define result (build! "library-cold"))
  (check-equal? (stage-ids result "expand") '("app/main" "discovery-fixture/helper" "discovery-fixture/main" "discovery-fixture/value"))
  (check-equal? (stage-ids result "compile" 'compilations) '("app/main" "discovery-fixture/main" "discovery-fixture/value"))
  (define index (read-build-index (hash-ref result 'libraryIndex)))
  (check-false (hash-has-key? (hash-ref index 'modules) 'app/main))
  (check-false (hash-has-key? (hash-ref (hash-ref index 'modules) 'discovery-fixture/helper) 'runtime))
  (for ([entry (in-hash-values (hash-ref index 'modules))] #:when (hash-ref entry 'expansion #f))
    (define d (read-expansion-interface (hash-ref entry 'expansion)))
    (for ([input (in-list (hash-ref d 'host-inputs))])
      (check-false (string-prefix? (car input) (path->string installed)))))
  (check-run! result expected))

(test-case "no-op checks actual bytes, mtimes, output, and zero stage counters"
  (define before (snapshot latest))
  (define r (build! "no-op"))
  (no-work! r)
  (check-equal? (snapshot r) before)
  (check-run! r expected))

(test-case "application edits compile only the application"
  (set! main-text (string-replace main-text "(extra)))" "(extra) 1))"))
  (put! root main-text)
  (define r (build! "app-edit"))
  (check-equal? (stage-ids r "expand") '("app/main"))
  (check-equal? (stage-ids r "compile" 'compilations) '("app/main"))
  (set! expected "value-init\nlibrary-init\n43\n")
  (check-run! r expected))

(test-case "an included library implementation changes only its Wasm and preserves its ABI"
  (define before (snapshot latest))
  (put! (build-path collection "constant.rktl") "(define constant 41)\n")
  (define r (build! "library-edit"))
  (check-equal? (stage-ids r "expand") '("discovery-fixture/value"))
  (check-equal? (stage-ids r "compile" 'compilations) '("discovery-fixture/value"))
  (check-equal? (changed before (snapshot r)) '("discovery-fixture/value"))
  (check-equal? (caddr (hash-ref before 'discovery-fixture/value)) (caddr (hash-ref (snapshot r) 'discovery-fixture/value)))
  (set! expected "value-init\nlibrary-init\n44\n")
  (check-run! r expected))

(test-case "macro dependency edits re-expand affected consumers"
  (put! (build-path collection "helper.rkt") "#lang racket/base\n(provide number)\n(define number 3)\n")
  (define r (build! "macro-edit"))
  (check-equal? (stage-ids r "expand") '("app/main" "discovery-fixture/helper" "discovery-fixture/main"))
  (check-equal? (stage-ids r "compile" 'compilations) '("app/main"))
  (set! expected "value-init\nlibrary-init\n45\n")
  (check-run! r expected))

(test-case "unused library files and submodule bodies preserve runtime Wasm"
  (define before (snapshot latest))
  (put! (build-path collection "unreachable.rkt") "#lang racket/base\n(error 'unreachable)\n")
  (no-work! (build! "unused-file"))
  (put! (build-path collection "main.rkt") (string-replace library-text "unused 20" "unused 21"))
  (define r (build! "unused-submodule"))
  (check-equal? (hash-ref r 'compilations) 0)
  (check-equal? (hash-ref r 'assemblies) 0)
  (check-equal? (snapshot r) before)
  (check-run! r expected))

(test-case "a second application reuses shared library expansions and Wasm"
  (define other (build-path work "other/main.rkt"))
  (put! other main-text)
  (define before (snapshot latest))
  (define r (build! "second-app" other (build-path work "other-out")))
  (check-equal? (stage-ids r "expand") '("app/main"))
  (check-equal? (stage-ids r "compile" 'compilations) '("app/main"))
  (check-equal? (hash-remove (snapshot r) 'app/main) (hash-remove before 'app/main))
  (check-run! r expected))

(define shadow (build-path work "shadow"))
(test-case "changed collection ownership invalidates the selected library"
  (make-directory* shadow)
  (copy-directory/files collection (build-path shadow "discovery-fixture"))
  (put! (build-path shadow "discovery-fixture/constant.rktl") "(define constant 42)\n")
  (parameterize ([collection-roots (list shadow installed)])
    (define r (build! "shadow"))
    (check-not-false (member "discovery-fixture/value" (stage-ids r "expand")))
    (check-run! r "value-init\nlibrary-init\n46\n"))
  (define r (build! "restore-owner"))
  (check-not-false (member "discovery-fixture/value" (stage-ids r "expand")))
  (check-run! r expected))

(test-case "explicit aliases win over installed discovery"
  (define override (build-path source "override.rkt"))
  (put! override "#lang racket/base\n(provide answer extra)\n(define (answer) 99)\n(define-syntax-rule (extra) 0)\n")
  (define r (build! "alias-override" root output '("--alias" "discovery-fixture" "app/override")))
  (check-equal? (stage-ids r "expand") '("app/main" "app/override"))
  (check-run! r "100\n")
  (check-run! (build! "restore-alias") expected))

(test-case "target and code-generation options occupy separate catalogs"
  (define r (build! "browser" root (build-path work "browser") '("--browser")))
  (browser! "installed-library" r expected)
  (define stripped (build! "stripped" root (build-path work "stripped") '("--strip-wasm-names")))
  (check-not-equal? (hash-ref r 'libraryIndex) (hash-ref stripped 'libraryIndex))
  (check-run! stripped expected)
  (no-work! (build! "node-still-warm")))

(define relocated (build-path work "relocated"))
(define unavailable (build-path work "unavailable"))
(define library-before #f)
(define denied '())
(test-case "repro: a fresh source-free consumer discovers a relocated catalog"
  (make-directory* relocated)
  (for ([dir (in-list (directory-list store #:build? #t))]
         #:when (string-prefix? (path->string (file-name-from-path dir)) "libraries-"))
    (copy-directory/files dir (build-path relocated (file-name-from-path dir))))
  (rename-file-or-directory installed unavailable)
  (set! denied (list installed unavailable shadow store output))
  (set! library-before (catalog-digests relocated))
  (define fresh (build-path work "fresh/main.rkt"))
  (put! fresh main-text)
  (define r (build! "source-free" fresh (build-path work "fresh-out") '("--artifact-only") denied relocated))
  (check-equal? (stage-ids r "expand") '("app/main"))
  (check-equal? (stage-ids r "compile" 'compilations) '("app/main"))
  (check-run! r expected)
  (check-equal? (catalog-digests relocated) library-before)
  (define b (build! "source-free-browser" fresh (build-path work "fresh-browser") '("--artifact-only" "--browser") denied relocated))
  (browser! "source-free-installed-library" b expected))

(test-case "primitive re-exports remain usable with dependency sources and private reports denied"
  (define fresh (build-path work "primitive-fresh/main.rkt"))
  (put! fresh (file->string primitive-root))
  (define r (build! "primitive-source-free" fresh (build-path work "primitive-fresh-out") '("--artifact-only") denied relocated))
  (check-run! r "(1 2)\n")
  (check-equal? (stage-ids r "compile" 'compilations) '("app/main")))

(test-case "explicit packages and aliases take precedence over the automatic catalog"
  (define producer (build-path work "override-producer/main.rkt"))
  (define producer-out (build-path work "override-producer-out"))
  (put! producer "#lang racket/base\n(provide answer extra)\n(define (answer) 99)\n(define-syntax-rule (extra) 0)\n")
  (define published
    (operation! "override-publish" driver
                (list "--prefix" "discovery-fixture" "--dest" producer-out producer)))
  (define package (build-path work "override-package"))
  (make-directory* package)
  (copy-file (hash-ref published 'artifactIndex) (build-path package "artifact-index.rktd"))
  (copy-directory/files (build-path producer-out "artifacts") (build-path package "artifacts"))
  (define main (build-path work "override-consumer/main.rkt"))
  (put! main main-text)
  (define r (build! "explicit-package" main (build-path work "override-consumer-out")
                    (list "--artifact-only" "--artifact-index" (build-path package "artifact-index.rktd"))
                    (append denied (list (path-only producer) producer-out)) relocated))
  (check-equal? (stage-ids r "expand") '("app/main"))
  (check-equal? (stage-ids r "compile" 'compilations) '("app/main"))
  (check-run! r "100\n")
  (put! (build-path work "override-consumer/override.rkt") (file->string producer))
  (define aliased (build! "explicit-alias-source-free" main (build-path work "override-alias-out")
                          '("--artifact-only" "--alias" "discovery-fixture" "app/override") denied relocated))
  (check-equal? (stage-ids aliased "expand") '("app/main" "app/override"))
  (check-run! aliased "100\n")
  (check-equal? (catalog-digests relocated) library-before))

(test-case "the installed provider source and bytecode can also be denied"
  (define main (build-path work "provider-fresh/main.rkt"))
  (put! main "#lang webracket/base\n(require (rename-in webracket/function [const constant]))\n(displayln ((constant 42)))\n")
  (define provider-denied (append denied (list (simplify-path (build-path repo "pkgs/webracket/function.rkt"))
                                               (simplify-path (build-path repo "pkgs/webracket/compiled/function_rkt.zo")))))
  (define r (build! "provider-source-free" main (build-path work "provider-fresh-out") '("--artifact-only") provider-denied relocated))
  (check-equal? (stage-ids r "compile" 'compilations) '("app/main"))
  (check-run! r "42\n")
  (define b (build! "provider-source-free-browser" main (build-path work "provider-fresh-browser") '("--artifact-only" "--browser") provider-denied relocated))
  (browser! "source-free-installed-provider" b "42\n"))

(test-case "an unused published submodule is discovered and materialized without source"
  (define fresh (build-path work "child/main.rkt"))
  (put! fresh "#lang webracket/base\n(require (submod discovery-fixture unused))\n(displayln unused)\n")
  (define r (build! "source-free-unused-child" fresh (build-path work "child-out") '("--artifact-only") denied relocated))
  (check-equal? (hash-ref r 'recoveries) 1)
  (check-equal? (hash-ref r 'expansions) 1)
  (check-run! r "21\n"))

(test-case "source-free missing library Wasm is recovered without modifying the catalog"
  (define index (read-build-index (hash-ref (build! "source-free-warm" (build-path work "fresh/main.rkt")
                                                   (build-path work "fresh-out") '("--artifact-only") denied relocated) 'libraryIndex)))
  (define interface (hash-ref (hash-ref (hash-ref index 'modules) 'discovery-fixture/value) 'runtime))
  (define binary (artifact-binary-path interface (read-module-interface interface)))
  (rename-file-or-directory binary (path-replace-extension binary #".unavailable"))
  (define before (package-digests (path-only (hash-ref latest 'libraryIndex))))
  (define r (build! "missing-library-wasm" (build-path work "fresh/main.rkt") (build-path work "fresh-out")
                    '("--artifact-only") (cons binary denied) relocated))
  (check-equal? (stage-ids r "compile" 'compilations) '("discovery-fixture/value"))
  (check-equal? (hash-ref r 'expansions) 0)
  (check-run! r expected)
  (check-equal? (package-digests (path-only (hash-ref r 'libraryIndex))) before)
  (define warm (build! "missing-library-wasm-warm" (build-path work "fresh/main.rkt") (build-path work "fresh-out")
                       '("--artifact-only") (cons binary denied) relocated))
  (no-work! warm)
  (check-run! warm expected))

(test-case "linking uses only runtime interfaces and Wasm with every producer tree denied"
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
  (define r (operation! "runtime-only-link" linker
                       (append (list "--dest" (build-path work "linked") "--root" "app/main" "--runtime" (car inputs))
                               (cdr inputs))
                       (append denied (list relocated source (build-path work "fresh") (build-path work "fresh-out")))))
  (check-run! r expected))

(call-with-output-file (build-path work "results.json")
  (lambda (out) (write-json (hasheq 'operations operations 'browsers browsers) out) (newline out)) #:exists 'replace)
(printf "RESULTS ~a\n" (build-path work "results.json"))
