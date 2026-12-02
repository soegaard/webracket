#lang racket

;; Exercise the same binding initialization through ordinary compilation,
;; separate compilation, and recovery from published expansion artifacts.
(require json rackunit racket/runtime-path
         (only-in "../pkgs/webracket-lib/compiler/assembler.rkt" wasm-tools-executable)
         "../pkgs/webracket-lib/compiler/module-artifact.rkt"
         "../pkgs/webracket-lib/compiler/build-modules.rkt")
(define-runtime-path repo "..")
(define-runtime-path fixtures "repro-initializer-splitting")
(define work (simplify-path (make-temporary-file "initializer-splitting-~a" 'directory (build-path repo "local"))))
(define source (build-path work "source"))
(define store (build-path work "store"))
(define output (build-path work "output"))
(define worker (build-path repo "test/module-artifact-worker.rkt"))
(define driver (build-path repo "pkgs/webracket-lib/compiler/build-modules.rkt"))
(define linker (build-path repo "pkgs/webracket-lib/compiler/link-modules.rkt"))
(define operations '())
(define browsers '())
(define shapes '())
(define latest #f)
(copy-directory/files fixtures source)

;; put! : path? string? -> void?
;;   Write controlled inputs and receipts only in this test's private directory.
(define (put! path text)
  (make-directory* (path-only path))
  (display-to-file text path #:exists 'replace))

;; invoke! : string? path? list? -> string?
;;   Capture the complete result and require a successful process with no errors.
(define (invoke! label executable args)
  (define out (open-output-string))
  (define err (open-output-string))
  (define status
    (parameterize ([current-directory repo] [current-output-port out] [current-error-port err]
                   [current-environment-variables (environment-variables-copy (current-environment-variables))])
      (putenv "WEBRACKET_COMPILE_SERVER" "0")
      (putenv "PLTCOLLECTS" (format "~a:~a:" source (build-path repo "pkgs")))
      (apply system*/exit-code executable (map ~a args))))
  (put! (build-path work (string-append label ".stdout.log")) (get-output-string out))
  (put! (build-path work (string-append label ".stderr.log")) (get-output-string err))
  (unless (zero? status) (error 'initializer-splitting "~a: ~a~a" label (get-output-string out) (get-output-string err)))
  (check-equal? (get-output-string err) "")
  (get-output-string out))

;; operation! : string? path? list? [list?] -> hash?
;;   Inherit source denial in fresh compiler workers; default: no denied paths.
(define (operation! label tool args [denied '()])
  (define guard (build-path work (string-append label ".guard.rktd")))
  (put! guard (format "~s" (map path->string denied)))
  (define started (current-inexact-milliseconds))
  (define text (invoke! label (find-system-path 'exec-file) (append (list "-y" worker tool guard) args)))
  (define result (hash-set* (string->jsexpr text) 'case label
                            'wallMilliseconds (- (current-inexact-milliseconds) started)))
  (set! operations (append operations (list result)))
  (printf "~a: ~a ms; compile ~a, recover ~a, link ~a\n" label
          (hash-ref result 'wallMilliseconds) (hash-ref result 'compilations)
          (hash-ref result 'recoveries 0) (hash-ref result 'links 1))
  (flush-output)
  result)

;; build! : string? -> hash?
;;   Reuse this run's separate-compilation artifacts and published output.
(define (build! label)
  (operation! label driver (list "--browser" "--strip-wasm-names" "--prefix" "app"
                                "--dest" output "--artifact-cache" store (build-path source "main.rkt"))))

;; snapshot : hash? -> hash?
;;   Compare binary content, timestamps and public interface by module identity.
(define (snapshot result)
  (for/hasheq ([path (in-list (cons (hash-ref result 'core) (hash-ref result 'interfaces)))])
    (define descriptor (read-module-interface path))
    (define binary (artifact-binary-path path descriptor))
    (values (hash-ref descriptor 'id)
            (list (artifact-file-digest binary) (file-or-directory-modify-seconds binary)
                  (hash-ref descriptor 'interface-hash)))))

;; publication : hash? -> hash?
;;   Check that a no-op preserves every public HTML/Wasm file and its timestamp.
(define (publication result)
  (for/hash ([path (in-list (directory-list (path-only (string->path (hash-ref result 'host))) #:build? #t))]
             #:when (member (path-get-extension path) '(#".html" #".wasm")))
    (values (file-name-from-path path) (list (artifact-file-digest path) (file-or-directory-modify-seconds path)))))

;; no-work! : hash? -> void?
;;   Require the cache hit to avoid compilation, recovery, linking and workers.
(define (no-work! result)
  (for ([key '(expansions recoveries compilations assemblies links workerProcesses expansionWorkerProcesses)])
    (check-equal? (hash-ref result key) 0 (symbol->string key))))

;; bounded-provider! : string? hash? -> void?
;;   Check the actual binary, including one regenerated without source access.
(define (bounded-provider! label result)
  (define interface
    (for/first ([path (in-list (hash-ref result 'interfaces))]
                 #:when (eq? (hash-ref (read-module-interface path) 'id) 'app/provider)) path))
  (check-not-false interface)
  (define binary (artifact-binary-path interface (read-module-interface interface)))
  (define wat (invoke! (string-append label "-shape") (wasm-tools-executable) (list "print" binary)))
  (define declarations (regexp-match* #px"(?m:^    \\(local [^\n]*\\))" wat))
  (check-true (pair? declarations) "the disassembly contains local declarations")
  (define largest
    (apply max
           (for/list ([declaration declarations])
             (length (regexp-match* #px"\\(ref [^)]+\\)|\\b(?:i32|i64|f32|f64|v128|funcref|externref)\\b"
                                    declaration)))))
  (check-true (<= largest 128) "initializer locals stay bounded after artifact recovery")
  (set! shapes (append shapes (list (hasheq 'case label 'largestLocalCount largest
                                           'binaryBytes (file-size binary)
                                           'binaryDigest (artifact-file-digest binary))))))

;; queue! : string? hash? natural? [#:expected string?] -> void?
;;   Freeze only deployment files for a separate, exact-output browser check.
(define (queue! label result version
                #:expected [expected (format "(initializer-splitting-ok ~a)\n#<void>" version)]) ; Default: fixture success.
  (define host (string->path (hash-ref result 'host)))
  (define destination (build-path work "browsers" label))
  (make-directory* destination)
  (for ([path (in-list (directory-list (path-only host) #:build? #t))]
        #:when (member (path-get-extension path) '(#".html" #".wasm")))
    (copy-file path (build-path destination (file-name-from-path path))))
  (set! browsers
        (append browsers
                (list (hasheq 'case label
                              'host (path->string (build-path destination (file-name-from-path host)))
                              'expected (list expected)
                              'wasmRequests (add1 (length (hash-ref result 'interfaces))))))))

(test-case "native fixture and ordinary runtime modes retain binding semantics"
  (define native (invoke! "native" (find-system-path 'exec-file) (list "-y" (build-path source "main.rkt"))))
  (check-equal? native "(initializer-splitting-ok 1)\n")
  (for* ([mode '("--split-runtime" "--no-split-runtime")] [debug? '(#f #t)])
    (define label (format "ordinary~a-~a" mode debug?))
    (define destination (build-path work label))
    (invoke! (string-append label "-compile") (find-system-path 'exec-file)
             (append (list "-y" (build-path repo "webracket.rkt") "--node" "--no-stdlib"
                           "--no-io-format-provider" mode "--dest" destination
                           "--provider-cache-dir" (build-path work "provider-cache")
                           "--runtime-provider-cache-dir" (build-path work "runtime-cache"))
                     (if debug? '("--debug-allocations" "--debug-procedures") '())
                     (list (build-path source "main.rkt"))))
    (check-equal? (invoke! label (find-executable-path "node") (list (build-path destination "main.js")))
                  (string-append native "#<void>\n"))))

(test-case "fresh separate compilation and no-op"
  (set! latest (build! "cold"))
  (check-equal? (hash-ref latest 'compilations) 2)
  (bounded-provider! "cold" latest)
  (queue! "splitting-cold" latest 1)
  (define before (snapshot latest))
  (define published (publication latest))
  (no-work! (build! "no-op"))
  (check-equal? (snapshot latest) before)
  (check-equal? (publication latest) published))

(test-case "implementation-only edit rebuilds only the provider module"
  (define before (snapshot latest))
  (define provider (build-path source "provider.rkt"))
  (put! provider (string-replace (file->string provider) "(define version 1)" "(define version 2)"))
  (set! latest (build! "implementation-edit"))
  (check-equal? (hash-ref latest 'compilations) 1)
  (bounded-provider! "implementation-edit" latest)
  (define after (snapshot latest))
  (check-equal? (for/list ([(id entry) (in-hash after)] #:unless (equal? entry (hash-ref before id))) id)
                '(app/provider))
  (check-equal? (third (hash-ref before 'app/provider)) (third (hash-ref after 'app/provider)))
  (queue! "splitting-implementation-edit" latest 2))

(test-case "source-free linking and missing-Wasm recovery preserve shared bindings"
  (define published (build-path work "published"))
  (define original (string->path (hash-ref latest 'artifactIndex)))
  (make-directory* published)
  (define index-path (build-path published "artifact-index.rktd"))
  (copy-file original index-path)
  (copy-directory/files (build-path (path-only original) "artifacts") (build-path published "artifacts"))
  (define index (read-build-index index-path))
  (define interfaces (for/list ([entry (in-hash-values (hash-ref index 'modules))] #:when (hash-ref entry 'runtime #f))
                       (hash-ref entry 'runtime)))
  (define hidden (build-path work "unavailable-source"))
  (rename-file-or-directory source hidden)
  (define denied (list source hidden store output))
  (define linked
    (operation! "source-free-link" linker
                 (append (list "--root" "app/main" "--runtime" (hash-ref index 'core)
                               "--dest" (build-path work "source-free-link")) interfaces) denied))
  (for ([key '(sourceExtractions compilations assemblies)]) (check-equal? (hash-ref linked key) 0))
  (queue! "splitting-source-free-link" (hash-set linked 'interfaces interfaces) 2)
  (define provider (hash-ref (hash-ref (hash-ref index 'modules) 'app/provider) 'runtime))
  (define binary (artifact-binary-path provider (read-module-interface provider)))
  (rename-file-or-directory binary (path-add-extension binary #".unavailable"))
  (define consumer (build-path work "consumer/main.rkt"))
  (put! consumer "#lang webracket/base\n(require \"../app/main.rkt\")\n")
  (define options (list "--browser" "--prefix" "consumer" "--artifact-only" "--artifact-index" index-path
                        "--dest" (build-path work "recovered") "--artifact-cache" (build-path work "recovery-cache") consumer))
  (define recovered (operation! "source-free-recovery" driver options denied))
  (check-equal? (hash-ref recovered 'expansions) 1)
  (check-equal? (hash-ref recovered 'recoveries) 1)
  (check-equal? (hash-ref recovered 'compilations) 2)
  (bounded-provider! "source-free-recovery" recovered)
  (queue! "splitting-source-free-recovery" recovered 2)
  (define before (publication recovered))
  (no-work! (operation! "recovery-no-op" driver options denied))
  (check-equal? (publication recovered) before))

(call-with-output-file (build-path work "results.json")
  (lambda (out) (write-json (hasheq 'operations operations 'browsers browsers 'shapes shapes) out) (newline out)))
(printf "RESULTS ~a\n" (build-path work "results.json"))
