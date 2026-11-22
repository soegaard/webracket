#lang racket

(require json rackunit racket/runtime-path racket/linklet syntax/modresolve compiler/compilation-path
         "../pkgs/webracket-lib/compiler/module-artifact.rkt"
         "../pkgs/webracket-lib/compiler/expansion-artifact.rkt"
         "../pkgs/webracket-lib/compiler/build-modules.rkt")

(define-runtime-path repo "..")
(define driver (build-path repo "pkgs/webracket-lib/compiler/build-modules.rkt"))
(define linker (build-path repo "pkgs/webracket-lib/compiler/link-modules.rkt"))
(define worker (build-path repo "test/module-artifact-worker.rkt"))
(define work (simplify-path (make-temporary-file "phase-provider-substitutions-~a" 'directory (build-path repo "local"))))
(define installed (build-path work "installed"))
(define collection (build-path installed "phase-provider-fixture"))
(define source (build-path work "app"))
(define root (build-path source "main.rkt"))
(define output (build-path work "output"))
(define store (build-path work "store"))
(define operations '())
(define browsers '())
(define latest #f)
(define expected "42\n43\n42\n40\n42\n")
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
  (unless (zero? status) (error 'phase-provider-test "~a: ~a~a" label out err))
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
                                               'wasmRequests (add1 (length (hash-ref result 'interfaces))))))))

(define-runtime-path syntax-repro "repro-phase-provider-syntax-list.rkt")
(define-runtime-path function-repro "repro-phase-provider-function.rkt")
(define native-results (make-hash))

(for ([fixture (in-list (list syntax-repro function-repro))]
      [label (in-list '("syntax-list" "native-function"))])
  (test-case (format "confirmed ~a repro matches native Racket and executes in Wasm" label)
    (define-values (status text err) (invoke (find-system-path 'exec-file) (list "-y" fixture)))
    (check-equal? status 0 err)
    (check-equal? text "42\n")
    (check-equal? err "")
    (define main (build-path work label "main.rkt"))
    (put! main (file->string fixture))
    (define r (build! label main (build-path work (string-append label "-out"))))
    (hash-set! native-results label r)
    (check-run! r text)
    (when (equal? label "syntax-list")
      (check-equal? (stage-ids r "compile" 'compilations) '("app/main"))
      (check-equal? (length (hash-ref r 'interfaces)) 2))
    (define b (build! (string-append label "-browser") main
                      (build-path work (string-append label "-browser")) '("--browser")))
    (browser! label b text)))

(test-case "implicit in-hash runtime helpers discover the existing iteration adapter"
  (define main (build-path work "in-hash/main.rkt"))
  (put! main "#lang racket/base\n(displayln (for/list ([(key value) (in-hash (hash 'a 42))]) value))\n")
  (define r (build! "in-hash" main (build-path work "in-hash-out")))
  (check-not-false (member 'webracket/private/for-hash-checks (linked-ids r)))
  (check-run! r "(42)\n"))

(test-case "all extracted hash checks preserve their contracts in Wasm"
  (define main (build-path work "hash-checks/main.rkt"))
  (define checks
    (for*/list ([stem '(hash immutable-hash mutable-hash)] [suffix '("" "-keys" "-values" "-pairs")])
      (define name (format "check-in-~a~a" stem suffix))
      (format "(displayln (void? (~a (~a))))\n"
              name (if (eq? stem 'mutable-hash) 'make-hash 'hash))))
  (put! main (string-append "#lang webracket/base\n(require webracket/private/for-hash-checks)\n" (apply string-append checks)))
  (check-run! (build! "hash-check-contracts" main (build-path work "hash-checks-out"))
              (apply string-append (make-list 12 "#t\n"))))

(for* ([stem '(hash immutable-hash mutable-hash)] [suffix '("" "-keys" "-values" "-pairs")])
  (define name (format "in-~a~a" stem suffix))
  (test-case (format "~a rejects invalid arguments in Wasm" name)
    (define main (build-path work "hash-error/main.rkt"))
    (put! main (format "#lang webracket/base\n(require webracket/private/for-hash-checks)\n(check-~a 0)\n" name))
    (define r (build! (string-append name "-error") main (build-path work "hash-error-out")))
    ;; Observe the process boundary, so the test does not depend on the
    ;; separate-compilation exception-handler provider.
    (define-values (status out err) (invoke (find-executable-path "node") (list (hash-ref r 'host))))
    (put! (build-path work (string-append name "-error-output.log")) (string-append out err))
    (check-equal? status 1)
    (define contract (case stem [(hash) "hash?"] [(immutable-hash) "(and/c hash? immutable?)"]
                           [(mutable-hash) "(and/c hash? (not/c immutable?))"]))
    (check-true (string-contains? out (format "~a: contract violation\n  expected: ~a\n  given: 0" name contract)))
    (check-true (string-contains? err "[Host] Uncaught WebAssembly exception:"))))

(test-case "native primitive imports and equally named user bindings keep distinct identities"
  (define main (build-path work "primitive-imports/main.rkt"))
  (put! main "#lang racket/base\n(require webracket/list (prefix-in user: \"user.rkt\"))\n(displayln (reverse '(1 2)))\n(displayln (user:reverse '(1 2)))\n")
  (put! (build-path work "primitive-imports/user.rkt") "#lang racket/base\n(provide reverse)\n(define (reverse xs) 'custom)\n")
  (define r (build! "primitive-imports" main (build-path work "primitive-imports-out")))
  (check-run! r "(2 1)\ncustom\n")
  (define index (read-build-index (hash-ref r 'artifactIndex)))
  (define descriptor (read-expansion-interface (hash-ref (hash-ref (hash-ref index 'modules) 'app/main) 'expansion)))
  (check-false (for/or ([row (in-list (hash-ref descriptor 'core-imports))]) (eq? (car row) 'user:reverse))))

(test-case "user imports named like iteration checks do not discover the native adapter"
  (define main (build-path work "user-check/main.rkt"))
  (put! main "#lang racket/base\n(require \"user.rkt\")\n(displayln (check-in-hash 0))\n")
  (put! (build-path work "user-check/user.rkt")
        "#lang racket/base\n(provide check-in-hash)\n(define (check-in-hash value) 'custom)\n")
  (define r (build! "user-check-binding" main (build-path work "user-check-out")))
  (check-run! r "custom\n")
  (check-false (member 'webracket/private/for-hash-checks (linked-ids r))))

(test-case "runtime procedures and macro exports of native racket/function remain usable"
  (define main (build-path work "function-exports/main.rkt"))
  (put! main "#lang webracket/base\n(require racket/function)\n(displayln ((thunk (identity 42))))\n(displayln ((thunk* 43) 1 2))\n(displayln ((const 44) 1 2))\n")
  (check-run! (build! "function-exports" main (build-path work "function-exports-out")) "42\n43\n44\n"))

(test-case "a template dependency shifted back to runtime selects the runtime provider"
  (define main (build-path work "template/main.rkt"))
  (put! main "#lang webracket/base\n(require \"macro.rkt\")\n(displayln (answer))\n")
  (put! (build-path work "template/macro.rkt") "#lang racket/base\n(require (for-syntax racket/base \"helper.rkt\"))\n(provide answer)\n(define-syntax (answer stx) (make-answer stx))\n")
  (put! (build-path work "template/helper.rkt") "#lang racket/base\n(require (for-template racket/base racket/list))\n(provide make-answer)\n(define (make-answer stx) #'(combinations (list 20 22 99) 2))\n")
  (define r (build! "template-runtime" main (build-path work "template-out")))
  (check-run! r "((20 22) (20 99) (22 99))\n")
  (check-not-false (member 'webracket/list (linked-ids r))))

(test-case "label and higher-phase installed providers stay in the host toolchain"
  (define main (build-path work "meta/main.rkt"))
  (put! main "#lang webracket/base\n(require (for-syntax racket/base) (for-meta 2 racket/base racket/list) (for-label racket/list))\n(begin-for-syntax\n (define-syntax (meta stx)\n  (define n 0)\n  (for-each (lambda (x) (set! n (+ n x))) '(20 22))\n  (datum->syntax stx n))\n (define n (meta)))\n(define-syntax (answer stx) (datum->syntax stx n))\n(displayln (answer))\n")
  (define r (build! "meta-and-label" main (build-path work "meta-out")))
  (check-run! r "42\n")
  (check-equal? (stage-ids r "compile" 'compilations) '("app/main"))
  (check-equal? (sort (linked-ids r) symbol<?) '(app/main module-protocol)))

(define main-text "#lang webracket/base\n(require phase-provider-fixture)\n(displayln (answer))\n(displayln (thunk-answer))\n(displayln (macro-answer))\n(displayln (value))\n(displayln bundle-answer)\n")
(put! root main-text)
(put! (build-path collection "main.rkt")
      "#lang racket/base\n(require racket/function (only-in racket/list first) \"value.rkt\" \"kernel.rkt\"\n (for-syntax racket/base racket/list \"helper.rkt\"))\n(provide answer thunk-answer macro-answer value bundle-answer)\n(define (answer) ((const (first '(42)))))\n(define (thunk-answer) ((thunk 43)))\n(define-syntax (macro-answer stx)\n (define n seed)\n (for-each (lambda (x) (set! n (+ n x))) '(20 20))\n (datum->syntax stx n))\n")
(put! (build-path collection "value.rkt") "#lang racket/base\n(provide value)\n(define (value) 40)\n")
(put! (build-path collection "helper.rkt") "#lang racket/base\n(provide seed)\n(define seed 2)\n")
(define kernel-text "(module kernel '#%kernel\n (#%provide bundle-answer)\n (define-values (bundle-answer) 42))\n")
(put! (build-path collection "kernel.rkt") kernel-text)
(define baseline #f)
(define before #f)

(test-case "mixed host/runtime imports preserve both identities and normalize the bundle repro"
  (define compiled
    (parameterize ([current-namespace (make-base-namespace)] [current-compile-target-machine #f])
      (compile (read-syntax #f (open-input-string kernel-text)))))
  (check-true (linklet-bundle? compiled))
  (check-false (linklet-directory? compiled))
  (set! baseline (build! "mixed-cold"))
  (check-run! baseline expected)
  (set! before (snapshot baseline))
  (define index (read-build-index (hash-ref baseline 'libraryIndex)))
  (define d (read-expansion-interface (hash-ref (hash-ref (hash-ref index 'modules) 'phase-provider-fixture/main) 'expansion)))
  (check-not-false (member '(0 webracket/list) (hash-ref d 'requires)))
  (check-false (member '(1 webracket/list) (hash-ref d 'requires)))
  (check-not-false (assoc 'racket/list (hash-ref d 'host-resolutions)))
  (define kernel-file (hash-ref (hash-ref (hash-ref index 'modules) 'phase-provider-fixture/kernel) 'expansion))
  (define kernel-d (read-expansion-interface kernel-file))
  (define published (parameterize ([read-accept-compiled #t])
                      (call-with-input-file (expansion-binary-path kernel-file kernel-d) read)))
  (check-true (linklet-directory? published))
  (check-equal? (hash-keys (linklet-directory->hash published)) '(#f))
  (check-equal? (call-with-values (lambda () (module-compiled-exports published)) list)
                (call-with-values (lambda () (module-compiled-exports compiled)) list)))

(test-case "unchanged builds retain bytes, timestamps, interfaces, and all zero work counters"
  (define r (build! "mixed-no-op"))
  (no-work! r)
  (check-equal? (snapshot r) before)
  (check-run! r expected))

(test-case "an application edit rebuilds only the application"
  (put! root (string-append main-text "(displayln 99)\n"))
  (define r (build! "app-edit"))
  (check-equal? (stage-ids r "expand") '("app/main"))
  (check-equal? (stage-ids r "compile" 'compilations) '("app/main"))
  (check-equal? (changed before (snapshot r)) '("app/main"))
  (check-run! r (string-append expected "99\n"))
  (put! root main-text)
  (set! before (snapshot (build! "app-restore"))))

(test-case "runtime-only edits preserve consumers and the core ABI"
  (put! (build-path collection "value.rkt") "#lang racket/base\n(provide value)\n(define (value) 41)\n")
  (define r (build! "runtime-edit"))
  (check-equal? (stage-ids r "expand") '("phase-provider-fixture/value"))
  (check-equal? (stage-ids r "compile" 'compilations) '("phase-provider-fixture/value"))
  (check-equal? (changed before (snapshot r)) '("phase-provider-fixture/value"))
  (set! expected "42\n43\n42\n41\n42\n")
  (check-run! r expected)
  (set! before (snapshot r)))

(test-case "host-phase implementation edits re-expand the macro consumer"
  (put! (build-path collection "helper.rkt") "#lang racket/base\n(provide seed)\n(define seed 3)\n")
  (define r (build! "macro-edit"))
  (check-equal? (stage-ids r "expand") '("app/main" "phase-provider-fixture/helper" "phase-provider-fixture/main"))
  (check-equal? (stage-ids r "compile" 'compilations) '("app/main"))
  (set! expected "42\n43\n43\n41\n42\n")
  (check-run! r expected)
  (define warm (build! "macro-edit-no-op"))
  (no-work! warm)
  (check-run! warm expected)
  (define b (build! "mixed-browser" root (build-path work "browser") '("--browser")))
  (browser! "mixed" b expected))

(define relocated (build-path work "published"))
(define denied '())
(define catalog-before #f)
(define fresh (build-path work "fresh/main.rkt"))

(test-case "fresh consumers expand and compile with dependency sources and private caches denied"
  (make-directory* relocated)
  (for ([dir (in-list (directory-list store #:build? #t))]
        #:when (string-prefix? (path->string (file-name-from-path dir)) "libraries-"))
    (copy-directory/files dir (build-path relocated (file-name-from-path dir))))
  (define unavailable (build-path work "installed-unavailable"))
  (rename-file-or-directory installed unavailable)
  (define host-sources
    (for/list ([spec '(racket/function racket/list syntax/name racket/private/arity racket/private/norm-arity)])
      (resolve-module-path spec #f)))
  (set! compiled-host
        (for/list ([path (in-list host-sources)])
          (define bytecode (get-compilation-bytecode-file path))
          (check-true (file-exists? bytecode))
          (list (path->string path) (path->string bytecode))))
  (set! denied (append (list installed unavailable store output source)
                       host-sources
                       (list (build-path repo "pkgs/webracket/list.rkt")
                             (build-path repo "pkgs/webracket/compiled/list_rkt.zo"))))
  (set! catalog-before (catalog-digests relocated))
  (put! fresh main-text)
  (define r (build! "source-free" fresh (build-path work "fresh-out") '("--artifact-only") denied relocated))
  (check-equal? (stage-ids r "expand") '("app/main"))
  (check-equal? (stage-ids r "compile" 'compilations) '("app/main"))
  (check-run! r expected)
  (define b (build! "source-free-browser" fresh (build-path work "fresh-browser") '("--artifact-only" "--browser") denied relocated))
  (browser! "source-free" b expected)
  (check-equal? (catalog-digests relocated) catalog-before))

(test-case "the normalized bundle and verified primitive imports recover without source or private reports"
  (define r (build! "source-free-warm" fresh (build-path work "fresh-out") '("--artifact-only") denied relocated))
  (no-work! r)
  (define index (read-build-index (hash-ref r 'libraryIndex)))
  (define list-record (hash-ref (hash-ref index 'modules) 'webracket/list))
  (define list-expansion (read-expansion-interface (hash-ref list-record 'expansion)))
  (check-true (for/or ([row (in-list (hash-ref list-expansion 'core-imports))])
                (equal? (cdr row) '(#%kernel reverse))))
  (define binaries
    (for/list ([id '(phase-provider-fixture/kernel webracket/list)])
      (define file (hash-ref (hash-ref (hash-ref index 'modules) id) 'runtime))
      (define binary (artifact-binary-path file (read-module-interface file)))
      (rename-file-or-directory binary (path-replace-extension binary #".unavailable"))
      binary))
  (define immutable (catalog-digests relocated))
  (define recovered (build! "bundle-and-primitive-recovery" fresh (build-path work "recovered") '("--artifact-only") (append binaries denied) relocated))
  (check-equal? (hash-ref recovered 'recoveries) 2)
  (check-equal? (stage-ids recovered "compile" 'compilations) '("app/main" "phase-provider-fixture/kernel" "webracket/list"))
  (check-run! recovered expected)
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
  (define r (operation! "runtime-only-link" linker
                       (append (list "--dest" (build-path work "linked") "--root" "app/main" "--runtime" (car inputs)) (cdr inputs))
                       (append denied (list relocated (path-only fresh) (build-path work "recovered") (build-path work "fresh-browser")))))
  (check-run! r expected)
  (check-equal? (hash-ref r 'compilations) 0)
  (check-equal? (hash-ref r 'assemblies) 0))

(call-with-output-file (build-path work "results.json")
  (lambda (out) (write-json (hasheq 'operations operations 'browsers browsers) out) (newline out)) #:exists 'replace)
(printf "RESULTS ~a\n" (build-path work "results.json"))
