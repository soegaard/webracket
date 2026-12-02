#lang racket
(require json rackunit racket/runtime-path
         "../pkgs/webracket-lib/compiler/module-artifact.rkt"
         "../pkgs/webracket-lib/compiler/build-modules.rkt")
(define-runtime-path repo "..")
(define-runtime-path fixtures "repro-browser-module-loader")
(define worker (build-path repo "test/module-artifact-worker.rkt"))
(define driver (build-path repo "pkgs/webracket-lib/compiler/build-modules.rkt"))
(define work (simplify-path (make-temporary-file "browser-module-loader-~a" 'directory (build-path repo "local"))))
(define source (build-path work "source"))
(define store (build-path work "store"))
(define output (build-path work "output"))
(define operations '())
(define browsers '())
(define latest #f)
(define expected "shared-init\nleft-init\nright-init\nmain-init\n(1 2 3)")
(define edited "shared-init\nleft-init\nright-init\nmain-init\n(11 12 13)")
(copy-directory/files fixtures source)

;; put! : path? (or/c string? bytes?) -> void?
;;   Keep controlled source edits and receipts in this run's private directory.
(define (put! path text)
  (make-directory* (path-only path))
  (display-to-file text path #:exists 'replace))

;; build! : string? path? path? [list?] [list?] [path?] -> hash?
;;   Compile with source denial inherited by each worker; defaults reuse this run's cache.
(define (build! label main destination [options '()] [denied '()] [cache store])
  (define guard (build-path work (string-append label ".guard.rktd")))
  (put! guard (format "~s" (map path->string denied)))
  (define out (open-output-string))
  (define err (open-output-string))
  (define started (current-inexact-milliseconds))
  (define status
    (parameterize ([current-directory repo] [current-output-port out] [current-error-port err]
                   [current-environment-variables (environment-variables-copy (current-environment-variables))])
      (putenv "WEBRACKET_COMPILE_SERVER" "0")
      (putenv "PLTCOLLECTS" (format "~a:~a:" source (build-path repo "pkgs")))
      (apply system*/exit-code (find-system-path 'exec-file)
        (map ~a (append (list "-y" worker driver guard "--browser" "--strip-wasm-names"
                              "--dest" destination "--artifact-cache" cache)
                        (if (member "--prefix" options) '() '("--prefix" "app"))
                        options (list main))))))
  (define transcript (string-append (get-output-string out) (get-output-string err)))
  (put! (build-path work (string-append label ".log")) transcript)
  (unless (zero? status) (error 'browser-module-loader "~a: ~a" label transcript))
  (check-equal? (get-output-string err) "")
  (define result (hash-set* (string->jsexpr (get-output-string out)) 'case label
                            'wallMilliseconds (- (current-inexact-milliseconds) started)))
  (set! operations (append operations (list result)))
  (printf "~a: ~a ms; expand ~a, compile ~a, recover ~a, link ~a\n" label
          (hash-ref result 'wallMilliseconds) (hash-ref result 'expansions)
          (hash-ref result 'compilations) (hash-ref result 'recoveries) (hash-ref result 'links))
  (flush-output)
  result)

;; snapshot : hash? -> hash?
;;   Compare binaries, modification times and interfaces by logical module identity.
(define (snapshot result)
  (for/hasheq ([path (in-list (cons (hash-ref result 'core) (hash-ref result 'interfaces)))])
    (define descriptor (read-module-interface path))
    (define binary (artifact-binary-path path descriptor))
    (values (hash-ref descriptor 'id)
            (list (artifact-file-digest binary) (file-or-directory-modify-seconds binary)
                  (hash-ref descriptor 'interface-hash)))))

;; publication : hash? -> hash?
;;   Track every published loader and Wasm file across no-op builds.
(define (publication result)
  (for/hash ([path (in-list (directory-list (path-only (string->path (hash-ref result 'host))) #:build? #t))]
             #:when (member (path-get-extension path) '(#".html" #".wasm")))
    (values (file-name-from-path path) (list (artifact-file-digest path) (file-or-directory-modify-seconds path)))))

;; no-work! : hash? -> void?
;;   Require a true no-op, including no worker startup or publication changes.
(define (no-work! result)
  (for ([key '(expansions recoveries compilerInvocations compilations assemblies links sdkMilliseconds workerProcesses expansionWorkerProcesses)])
    (check-equal? (hash-ref result key) 0 (symbol->string key))))

;; queue! : string? hash? string? [boolean?] -> void?
;;   Freeze a deployment; optionally make export reflection fail in every browser.
(define (queue! label result expected [force? #f]) ; Default: native reflection behavior.
  (define host (string->path (hash-ref result 'host)))
  (for ([profile? '(#f #t)])
    (define name (if profile? (string-append label "-profile") label))
    (define destination (build-path work "browsers" name))
    (make-directory* (path-only destination))
    (copy-directory/files (path-only host) destination)
    (define copied (build-path destination (file-name-from-path host)))
    (define html (file->string copied))
    (define specs (string->jsexpr (cadr (regexp-match #px"const separateModuleSpecs = ([^;]+);" html))))
    (define enabled
      (if profile?
          (string-append
           "globalThis.__WEBRACKET_PROFILE_STARTUP__ = true;\n"
           "const timer = setInterval(() => { const p = globalThis.__webracketStartupProfile;"
           "if (!p || p.snapshot().finished === null) return; clearInterval(timer); const s=p.snapshot();"
           "if (s.outcome !== 'ok' || s.diagnostics.length || s.spans.some(x => x.status !== 'ok' || x.selfMs < 0)) throw new Error('invalid startup profile');"
           "const actual=s.spans.filter(x => x.kind==='initialize' && x.name.startsWith('module/')).map(x => x.name);"
           "if (JSON.stringify(actual)!==JSON.stringify(" (jsexpr->string (map (lambda (s) (hash-ref s 'id)) specs)) ")) throw new Error('initializer profile order differs');"
           "if (s.spans.filter(x => x.kind==='entry').length !== 1 || s.marks.filter(x => x.name==='program-instantiated').length !== 1) throw new Error('missing entry/instantiation boundary');"
           "document.body.setAttribute('data-startup-profile','PASS'); }, 10);\n")
          ""))
    (put! copied (string-replace html "<head>"
      (string-append "<head><script>" enabled
        (if force? "WebAssembly.Module.exports = () => { throw new TypeError('forced reflection failure'); };" "")
        "</script>")))
    (set! browsers (append browsers
      (list (hasheq 'case name 'host (path->string copied) 'expected (list (string-append expected "\n#<void>"))
                    'actions (if profile? (list (hasheq 'action "attribute" 'selector "body" 'name "data-startup-profile" 'expected "PASS")) '())
                    'wasmRequests (add1 (length (hash-ref result 'interfaces)))))))))

(test-case "deterministic preparation bounds and failure regressions"
  (define out (open-output-string))
  (define status
    (parameterize ([current-output-port out] [current-error-port out])
      (system*/exit-code (find-executable-path "node") "--test" "--test-reporter=tap"
                        (build-path repo "test/check-browser-module-loader.mjs")
                        (build-path repo "test/check-startup-profile.mjs"))))
  (put! (build-path work "queue-tests.log") (get-output-string out))
  (check-equal? status 0)
  (check-regexp-match #rx"# pass 20" (get-output-string out))
  (check-regexp-match #rx"# fail 0" (get-output-string out)))

(test-case "native control and cold browser build preserve shared initialization"
  (define out (open-output-string))
  (parameterize ([current-output-port out])
    (check-true (system* (find-system-path 'exec-file) "-y" (build-path source "main.rkt"))))
  (check-equal? (get-output-string out) (string-append expected "\n"))
  (set! latest (build! "cold-1" (build-path source "main.rkt") output '("--browser-load-concurrency" "1")))
  (queue! "loader-1" latest expected))

(test-case "changing only concurrency relinks without rebuilding any Wasm"
  (define before (snapshot latest))
  (for ([limit '(4 8)])
    (set! latest (build! (format "limit-~a" limit) (build-path source "main.rkt") output
                         (list "--browser-load-concurrency" (~a limit))))
    (for ([key '(expansions recoveries compilerInvocations compilations assemblies sdkMilliseconds workerProcesses expansionWorkerProcesses)])
      (check-equal? (hash-ref latest key) 0 (symbol->string key)))
    (check-equal? (hash-ref latest 'links) 1)
    (check-equal? (hash-ref latest 'browserLoadConcurrency) limit)
    (check-equal? (snapshot latest) before)
    (queue! (format "loader-~a" limit) latest expected))
  (queue! "loader-reflection-throws" latest expected #t)
  (define published (publication latest))
  (no-work! (build! "no-op-8" (build-path source "main.rkt") output '("--browser-load-concurrency" "8")))
  (check-equal? (publication latest) published))

(test-case "implementation-only edit rebuilds only the shared module"
  (define before (snapshot latest))
  (define shared (build-path source "shared.rkt"))
  (put! shared (string-replace (file->string shared) "(box 0)" "(box 10)"))
  (set! latest (build! "implementation-edit" (build-path source "main.rkt") output '("--browser-load-concurrency" "8")))
  (check-equal? (hash-ref latest 'compilations) 1)
  (define after (snapshot latest))
  (check-equal? (for/list ([(id entry) (in-hash after)] #:unless (equal? entry (hash-ref before id))) id)
                '(app/shared))
  (check-equal? (third (hash-ref before 'app/shared)) (third (hash-ref after 'app/shared)))
  (queue! "loader-implementation-edit" latest edited))

(test-case "source-free linking, consumer compilation, and missing-Wasm recovery"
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
  (define guard (build-path work "link.guard.rktd"))
  (put! guard (format "~s" (map path->string denied)))
  (for ([limit '(1 4 8)])
    (define label (format "source-free-link-~a" limit))
    (define out (open-output-string))
    (define err (open-output-string))
    (define status
      (parameterize ([current-output-port out] [current-error-port err])
        (apply system*/exit-code (find-system-path 'exec-file)
          (map ~a (append (list "-y" worker (build-path repo "pkgs/webracket-lib/compiler/link-modules.rkt") guard
                                "--root" "app/main" "--runtime" (hash-ref index 'core)
                                "--dest" (build-path work label) "--browser-load-concurrency" limit) interfaces)))))
    (put! (build-path work (string-append label ".log")) (string-append (get-output-string out) (get-output-string err)))
    (check-equal? status 0 (get-output-string err))
    (define result (string->jsexpr (get-output-string out)))
    (check-equal? (hash-ref result 'compilations) 0)
    (check-equal? (hash-ref result 'sourceExtractions) 0)
    (set! operations (append operations (list (hash-set result 'case label))))
    (queue! label (hash-set result 'interfaces interfaces) edited))
  (define shared (hash-ref (hash-ref (hash-ref index 'modules) 'app/shared) 'runtime))
  (define binary (artifact-binary-path shared (read-module-interface shared)))
  (rename-file-or-directory binary (path-add-extension binary #".unavailable"))
  (define consumer (build-path work "consumer/main.rkt"))
  (put! consumer "#lang webracket/base\n(require \"../app/main.rkt\")\n")
  (define destination (build-path work "source-free"))
  (define cache (build-path work "source-free-cache"))
  (define options (list "--prefix" "consumer" "--artifact-only" "--artifact-index" index-path "--browser-load-concurrency" "4"))
  (define result (build! "source-free" consumer destination options denied cache))
  (check-equal? (hash-ref result 'expansions) 1)
  (check-equal? (hash-ref result 'recoveries) 1)
  (check-equal? (hash-ref result 'compilations) 2)
  (queue! "loader-source-free-recovery" result edited #t)
  (define before (publication result))
  (no-work! (build! "source-free-no-op" consumer destination options denied cache))
  (check-equal? (publication result) before))

(test-case "real browser errors prevent instantiation and application entry"
  (define helper (file->string (build-path repo "pkgs/webracket-lib/compiler/runtime-js/module-loader.js")))
  (define checker (file->string (build-path repo "pkgs/webracket-lib/compiler/runtime-js/module-interface.js")))
  (for ([kind '(magic compile interface)]
        [binary (list #"<html>not wasm</html>" #"\0asm\1\0" #"\0asm\1\0\0\0")])
    (define label (format "loader-reject-~a" kind))
    (define directory (build-path work "browsers" label))
    (define host (build-path directory "main.html"))
    (put! (build-path directory "bad.wasm") binary)
    (put! host
      (string-append "<!doctype html><html><head></head><body><script type=\"module\">\nconsole.log('WebRacket browser runtime starting');\n" checker helper
        "\nconst loader = createBrowserModuleLoader([{id:'rejected',out:'bad.wasm',interface:'expected'}],4,"
        "{compile: bytes => WebAssembly.compile(bytes),check:checkModuleInterface});\n"
        "let failure; try { const module = await loader.get('rejected'); await WebAssembly.instantiate(module);"
        " throw new Error('unexpected application entry'); } catch (error) { failure = error; }\n"
        "if (!failure.message.includes('Failed preparing WebRacket module rejected')) throw failure;\n"
        "await new Promise(resolve => setTimeout(resolve, 0));\nconsole.log('" label "');\n</script></body></html>"))
    (set! browsers (append browsers (list (hasheq 'case label 'host (path->string host)
                                                 'expected (list label) 'wasmRequests 1))))))

(call-with-output-file (build-path work "results.json")
  (lambda (out) (write-json (hasheq 'operations operations 'browsers browsers) out) (newline out)))
(printf "RESULTS ~a\n" (build-path work "results.json"))
