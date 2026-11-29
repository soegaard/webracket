#lang racket

(require json rackunit racket/runtime-path syntax/modresolve compiler/compilation-path compiler/cm
         "../pkgs/webracket-lib/compiler/module-artifact.rkt"
         "../pkgs/webracket-lib/compiler/expansion-artifact.rkt"
         "../pkgs/webracket-lib/compiler/build-modules.rkt")

(define-runtime-path repo "..")
(define-runtime-path fixtures "repro-separate-ffi-binding")
(define driver (build-path repo "pkgs/webracket-lib/compiler/build-modules.rkt"))
(define worker (build-path repo "test/module-artifact-worker.rkt"))
(define work (simplify-path (make-temporary-file "separate-ffi-~a" 'directory (build-path repo "local"))))
(define source (build-path work "source"))
(define store (build-path work "store"))
(define output (build-path work "output"))
(define operations '())
(define browsers '())
(define latest #f)
(define browser-result #f)
(define compiled-host (make-parameter '()))
(copy-directory/files fixtures source)

;; put! : path? string? -> void?
;;   Save controlled inputs and receipts inside this verification directory.
(define (put! path text)
  (make-directory* (path-only path))
  (display-to-file text path #:exists 'replace))

;; invoke : path-string? list? -> (values integer? string? string?)
;;   Capture actual output from an isolated process using the selected Racket.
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

;; build! : string? path? path? [list?] [list?] [path?] -> hash?
;;   Record stage counts, separate timings, and source isolation for each build.
(define (build! label main destination [options '()] [denied '()] [cache store])
  ; Defaults: Node target, accessible sources, and a shared artifact cache.
  (define guard (build-path work (string-append label ".guard.rktd")))
  (put! guard (format "~s" (hasheq 'denied (map path->string denied) 'compiled-host (compiled-host))))
  (define start (current-inexact-milliseconds))
  (define-values (status out err)
    (invoke (find-system-path 'exec-file)
      (append (if (null? (compiled-host)) '("-y") '())
              (list worker driver guard "--dest" destination "--artifact-cache" cache)
              (if (member "--prefix" options) '() '("--prefix" "app")) options (list main))))
  (put! (build-path work (string-append label ".log")) (string-append out err))
  (unless (zero? status) (error 'separate-ffi "~a: ~a~a" label out err))
  (check-equal? err "")
  (define result (hash-set* (string->jsexpr out) 'case label 'wallMilliseconds (- (current-inexact-milliseconds) start)))
  (set! operations (append operations (list result)))
  (printf "~a: expand ~a, compile ~a, link ~a; ~a ms\n" label
          (hash-ref result 'expansions) (hash-ref result 'compilations)
          (hash-ref result 'links) (hash-ref result 'wallMilliseconds))
  (flush-output)
  result)

;; browser! : string? hash? string? -> void?
;;   Require exact output and artifact fetch counts in the separate browser batch.
(define (browser! label result expected)
  (set! browsers (append browsers
    (list (hasheq 'case label 'host (hash-ref result 'host)
                  'expected (list (string-append expected "#<void>"))
                  'wasmRequests (add1 (length (hash-ref result 'interfaces))))))))

;; check-run! : hash? string? -> void?
;;   Check values and initialization output, not just the process exit code.
(define (check-run! result expected)
  (define-values (status out err) (invoke (find-executable-path "node") (list (hash-ref result 'host))))
  (put! (path-replace-extension (string->path (hash-ref result 'host)) #".execution.json")
        (jsexpr->string (hasheq 'exitCode status 'stdout out 'stderr err)))
  (check-equal? status 0 err)
  (check-equal? err "")
  (check-equal? out (string-append expected "#<void>\n")))

;; no-work! : hash? -> void?
;;   Verify every cached stage is skipped.
(define (no-work! result)
  (for ([key '(expansions recoveries compilerInvocations compilations assemblies links)])
    (check-equal? (hash-ref result key) 0 (symbol->string key))))

;; snapshot : hash? -> hash?
;;   Compare artifact contents, modification times, and semantic interfaces.
(define (snapshot result)
  (for/hasheq ([path (in-list (cons (hash-ref result 'core) (hash-ref result 'interfaces)))])
    (define d (read-module-interface path))
    (define binary (artifact-binary-path path d))
    (values (hash-ref d 'id) (list (artifact-file-digest binary) (file-or-directory-modify-seconds binary)
                                  (hash-ref d 'interface-hash)))))

;; check-no-placeholder! : hash? -> void?
;;   A host placeholder must not be published or linked as executable Wasm.
(define (check-no-placeholder! result)
  (for ([path (in-list (hash-ref result 'interfaces))])
    (define d (read-module-interface path))
    (check-not-equal? (hash-ref d 'id) 'webracket/private/ffi)
    (check-false (assoc 'webracket/private/ffi (hash-ref d 'imports '()))))
  (define core (read-module-interface (hash-ref result 'core)))
  (check-not-false (hash-ref (hash-ref (hash-ref core 'boundary) 'exports) "$unsafe-ffi-primitive" #f)))

;; publish! : hash? path? -> path?
;;   Relocate only the public index, interfaces, Wasm, and expansion directories.
(define (publish! result destination)
  (make-directory* destination)
  (define original (string->path (hash-ref result 'artifactIndex)))
  (copy-file original (build-path destination "artifact-index.rktd"))
  (copy-directory/files (build-path (path-only original) "artifacts") (build-path destination "artifacts"))
  (build-path destination "artifact-index.rktd"))

(test-case "the host placeholder remains native during expansion"
  (define lookup (dynamic-require 'webracket/private/ffi 'unsafe-ffi-primitive))
  (check-true (procedure? (lookup 'js-create-element)))
  (check-exn #rx"js-create-element: unsafe FFI primitive placeholder"
             (lambda () ((lookup 'js-create-element) "main"))))

(test-case "both original browser repros resolve the real primitive"
  (for ([name '("raw-document" "facade-document")])
    (define result (build! name (build-path source (string-append name ".rkt"))
                           (build-path work name) '("--browser")))
    (check-no-placeholder! result)
    (browser! name result "#t\n")
    (define cached (build! (string-append name "-cached") (build-path source (string-append name ".rkt"))
                           (build-path work name) '("--browser")))
    (no-work! cached)))

(test-case "re-exports, shadowing, host phases, and dormant children preserve their roles"
  (set! latest (build! "node-cold" (build-path source "main.rkt") output))
  (check-run! latest "ffi-wrapper-init\n#t\n#t\n#t\n#t\nuser-binding\n41\n")
  (check-no-placeholder! latest)
  (define index (read-build-index (hash-ref latest 'artifactIndex)))
  (define modules (hash-ref index 'modules))
  (check-false (hash-ref (hash-ref modules (module-id 'app/main '(test))) 'runtime #f))
  (check-false (for/or ([path (in-list (hash-ref latest 'interfaces))])
                 (eq? (hash-ref (read-module-interface path) 'id) 'webracket/unsafe/document)))
  (for ([id '(app/library app/alias)])
    (define d (read-module-interface (hash-ref (hash-ref modules id) 'runtime)))
    (check-equal? (assoc 'lookup (hash-ref d 'exports)) '(lookup #%kernel unsafe-ffi-primitive)))
  (define before (snapshot latest))
  (define cached (build! "node-no-op" (build-path source "main.rkt") output))
  (no-work! cached)
  (check-equal? (snapshot cached) before)
  (check-run! cached "ffi-wrapper-init\n#t\n#t\n#t\n#t\nuser-binding\n41\n"))

(test-case "public DOM wrappers initialize before entry and only once"
  (set! browser-result (build! "browser-initializer" (build-path source "browser-main.rkt")
                               (build-path work "browser") '("--browser")))
  (check-no-placeholder! browser-result)
  (browser! "browser-initializer" browser-result "dom-wrapper-init\nffi-wrapper-init\nMAIN\n#t\n#t\n41\n"))

(test-case "ordinary browser mode and missing-name diagnostics remain compatible"
  (define destination (build-path work "ordinary"))
  (define-values (status out err)
    (invoke (find-system-path 'exec-file)
            (list "-y" (build-path repo "webracket.rkt") "--browser" "--dest" destination
                  (build-path source "raw-document.rkt"))))
  (put! (build-path work "ordinary.log") (string-append out err))
  (check-equal? status 0 (string-append out err))
  (define wasm-count
    (count (lambda (path) (equal? (path-get-extension path) #".wasm")) (directory-list destination)))
  (set! browsers (append browsers
    (list (hasheq 'case "ordinary-browser" 'host (path->string (build-path destination "raw-document.html"))
                  'expected '("#t\n#<void>") 'wasmRequests wasm-count))))
  (define result (build! "missing-name" (build-path source "missing.rkt") (build-path work "missing")))
  (define-values (exit out* err*) (invoke (find-executable-path "node") (list (hash-ref result 'host))))
  (put! (build-path work "missing-name.execution.json")
        (jsexpr->string (hasheq 'exitCode exit 'stdout out* 'stderr err*)))
  (check-equal? exit 0 err*)
  (check-equal? err* "")
  (for ([text '("unsafe-ffi-primitive" "registered unsafe FFI primitive symbol?" "missing-ffi-binding")])
    (check-true (string-contains? out* text)))
  (check-false (string-contains? out* "placeholder")))

(test-case "old placeholder metadata must be regenerated"
  (define index (read-build-index (hash-ref latest 'artifactIndex)))
  (define path (hash-ref (hash-ref (hash-ref index 'modules) 'app/library) 'expansion))
  (define d (read-expansion-interface path))
  (define old (build-path work "old.wre"))
  (define host (hash-ref d 'host))
  (put! old (format "~s" (hash-set d 'host (list* (car host) 9 (cddr host)))))
  (check-exn #rx"incompatible Racket expansion host" (lambda () (read-expansion-interface old))))

(test-case "an implementation-only edit rebuilds only its library"
  (define before (snapshot latest))
  (define library (build-path source "library.rkt"))
  (put! library (string-replace (file->string library) "(define (answer) 41)" "(define (answer) 42)"))
  (set! latest (build! "implementation-edit" (build-path source "main.rkt") output))
  (check-run! latest "ffi-wrapper-init\n#t\n#t\n#t\n#t\nuser-binding\n42\n")
  (check-equal? (for/list ([e (in-list (hash-ref latest 'events))] #:when (positive? (hash-ref e 'compilations 0)))
                  (hash-ref e 'module)) '("app/library"))
  (define after (snapshot latest))
  (for ([(id state) (in-hash before)] #:unless (eq? id 'app/library)) (check-equal? (hash-ref after id) state))
  (check-equal? (last (hash-ref after 'app/library)) (last (hash-ref before 'app/library)))
  (no-work! (build! "edited-no-op" (build-path source "main.rkt") output)))

(test-case "source-free consumers and recovered Wasm preserve the FFI binding"
  (define packages
    (for/list ([result (list latest browser-result)] [label '("node" "browser")])
      (define index-path (publish! result (build-path work (string-append label "-published"))))
      (define index (read-build-index index-path))
      (define runtime (hash-ref (hash-ref (hash-ref index 'modules) 'app/library) 'runtime))
      (define binary (artifact-binary-path runtime (read-module-interface runtime)))
      (rename-file-or-directory binary (path-replace-extension binary #".unavailable"))
      (when (equal? label "browser")
        (define document (hash-ref (hash-ref (hash-ref index 'modules) 'webracket/unsafe/document) 'runtime))
        (define wasm (artifact-binary-path document (read-module-interface document)))
        (rename-file-or-directory wasm (path-replace-extension wasm #".unavailable")))
      index-path))
  (define hidden (build-path work "source-unavailable"))
  (rename-file-or-directory source hidden)
  (define ffi-source (resolve-module-path 'webracket/private/ffi #f))
  (managed-compile-zo ffi-source)
  (define ffi-bytecode (get-compilation-bytecode-file ffi-source))
  (check-true (file-exists? ffi-bytecode))
  (define denied (list source hidden output store (build-path work "browser") ffi-source
                       (resolve-module-path 'webracket/unsafe/document #f)
                       (resolve-module-path 'webracket/unsafe/standard #f)))
  (parameterize ([compiled-host (list (list (path->string ffi-source) (path->string ffi-bytecode)))])
    (for ([index (in-list packages)] [label '("node" "browser")] [answer '("42" "41")])
      (define browser? (equal? label "browser"))
      (define fresh (build-path work (string-append label "-consumer") "main.rkt"))
      (put! fresh
        (string-append "#lang webracket/base\n(require \"../app/alias.rkt\")\n"
                       (if browser?
                           "(require \"../app/initializer.rkt\" (only-in webracket/unsafe/document js-create-element) (only-in webracket/primitives external?))\n"
                           "")
                       "(displayln ((lookup 'js-finite?) 1.0))\n(displayln (answer))\n"
                       (if browser?
                           "(displayln tag)\n(displayln (external? (js-create-element \"section\")))\n(displayln (external? ((lookup 'js-create-element) \"aside\")))\n"
                           "")))
      (define destination (build-path work (string-append label "-recovered")))
      (define cache (build-path work (string-append label "-recovery-store")))
      (define options (append (if (equal? label "browser") '("--browser") '())
                              (list "--prefix" "consumer" "--artifact-only" "--artifact-index" index)))
      (define result (build! (string-append label "-source-free") fresh destination options denied cache))
      (check-equal? (hash-ref result 'recoveries) (if browser? 2 1))
      (check-equal? (hash-ref result 'expansions) 1)
      (check-equal? (hash-ref result 'compilations) (if browser? 3 2))
      (check-no-placeholder! result)
      (define expected (string-append "ffi-wrapper-init\n" (if browser? "dom-wrapper-init\n" "")
                                      "#t\n" answer "\n" (if browser? "MAIN\n#t\n#t\n" "")))
      (if (equal? label "browser") (browser! "source-free" result expected) (check-run! result expected))
      (define before (snapshot result))
      (define cached (build! (string-append label "-source-free-no-op") fresh destination options denied cache))
      (no-work! cached)
      (check-equal? (snapshot cached) before))))

(call-with-output-file (build-path work "results.json")
  (lambda (out) (write-json (hasheq 'operations operations 'browsers browsers) out) (newline out)) #:exists 'replace)
(printf "RESULTS ~a\n" (build-path work "results.json"))
