#lang racket

(require json rackunit racket/runtime-path
         "../pkgs/webracket-lib/compiler/module-artifact.rkt"
         "../pkgs/webracket-lib/compiler/build-modules.rkt"
         "../pkgs/webracket-lib/compiler/cli-lib.rkt"
         "../pkgs/webracket-lib/compiler/module-worker-pool.rkt")

(define-runtime-path repo "..")
(define-runtime-path fixtures "repro-parallel-wasm")
(define driver (build-path repo "pkgs/webracket-lib/compiler/build-modules.rkt"))
(define worker (build-path repo "test/module-artifact-worker.rkt"))
(define work (simplify-path (make-temporary-file "parallel-wasm-~a" 'directory (build-path repo "local"))))
(define source (build-path work "source"))
(define store (build-path work "store"))
(define operations '())
(define browsers '())
(define latest #f)
(define browser-result #f)
(define backend (string->symbol (or (getenv "WEBRACKET_TEST_WASM_WORKER_BACKEND") "processes")))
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

;; build! : string? path? path? integer? [list?] [list?] [path?] -> hash?
;;   Retain stage counts, worker events, timings, and source-isolation evidence.
(define (build! label main destination jobs [options '()] [denied '()] [cache store])
  ; Defaults: Node target, accessible sources, and a shared artifact cache.
  (define backend-option (member "--wasm-worker-backend" options))
  (define selected-backend (if backend-option (string->symbol (cadr backend-option)) backend))
  (define guard (build-path work (string-append label ".guard.rktd")))
  (put! guard (format "~s" (hasheq 'denied (map path->string denied))))
  (define start (current-inexact-milliseconds))
  (define-values (status out err)
    (invoke (find-system-path 'exec-file)
      (append (list "-y" worker driver guard "--dest" destination "--artifact-cache" cache
                    "--strip-wasm-names" "--jobs" (number->string jobs))
              (if (member "--prefix" options) '() '("--prefix" "app")) options (list main))))
  (put! (build-path work (string-append label ".log")) (string-append out err))
  (unless (zero? status) (error 'parallel-wasm "~a: ~a~a" label out err))
  (check-equal? err "")
  (define result (hash-set* (string->jsexpr out) 'case label 'wallMilliseconds (- (current-inexact-milliseconds) start)))
  (set! operations (append operations (list result)))
  (check-true (<= (hash-ref result 'peakWorkers) jobs))
  (check-true (<= (hash-ref result 'workerProcesses) jobs))
  (check-equal? (hash-ref result 'workerBackend) (symbol->string selected-backend))
  (when (eq? selected-backend 'threads)
    (check-equal? (hash-ref result 'workerProcesses) 0)
    (check-equal? (hash-ref result 'workerThreads) (min jobs (hash-ref result 'compilations))))
  (check-true (<= (hash-ref result 'peakExpansionWorkers) jobs))
  (check-true (<= (hash-ref result 'expansionWorkerProcesses) jobs))
  (printf "~a: expand ~a, compile ~a, workers ~a, link ~a; ~a ms\n" label
          (hash-ref result 'expansions) (hash-ref result 'compilations)
          (hash-ref result 'peakWorkers) (hash-ref result 'links) (hash-ref result 'wallMilliseconds))
  (flush-output)
  result)

;; expected : integer? [integer?] -> list?
;;   Describe initialization order, values, and shared identity independently of scheduling.
(define (expected answer [macro-delta 0]) ; Default: the unchanged identity macro.
  (list "shared-init" "left-init" "right-init" "main-init"
        (number->string (+ answer macro-delta)) (number->string (add1 answer)) "true" "#<void>"))

;; check-run! : hash? list? -> void?
;;   Require exact values and initialization output, not just successful execution.
(define (check-run! result messages)
  (define-values (status out err) (invoke (find-executable-path "node") (list (hash-ref result 'host))))
  (put! (path-replace-extension (string->path (hash-ref result 'host)) #".execution.json")
        (jsexpr->string (hasheq 'exitCode status 'stdout out 'stderr err)))
  (check-equal? status 0 err)
  (check-equal? err "")
  (check-equal? out (string-append (string-join messages "\n") "\n")))

;; browser! : string? hash? list? -> void?
;;   Queue exact browser output and successful artifact-fetch assertions.
(define (browser! label result messages)
  (set! browsers (append browsers
    (list (hasheq 'case label 'host (hash-ref result 'host) 'expected messages
                  'wasmRequests (add1 (length (hash-ref result 'interfaces))))))))

;; no-work! : hash? -> void?
;;   Cache hits must neither compile nor start an idle worker process.
(define (no-work! result)
  (for ([key '(expansions recoveries compilerInvocations compilations assemblies links workerProcesses workerThreads peakWorkers
                         expansionWorkerProcesses peakExpansionWorkers expansionPoolMilliseconds)])
    (check-equal? (hash-ref result key) 0 (symbol->string key))))

;; snapshot : hash? -> hash?
;;   Compare exact binary content, timestamps, and semantic interface hashes.
(define (snapshot result)
  (for/hasheq ([path (in-list (cons (hash-ref result 'core) (hash-ref result 'interfaces)))])
    (define d (read-module-interface path))
    (define binary (artifact-binary-path path d))
    (values (hash-ref d 'id) (list (artifact-file-digest binary) (file-or-directory-modify-seconds binary)
                                  (hash-ref d 'interface-hash)))))

;; compiled : hash? -> list?
;;   Identify the exact units that reached Wasm compilation.
(define (compiled result)
  (sort (for/list ([e (in-list (hash-ref result 'events))]
                   #:when (and (equal? (hash-ref e 'stage) "compile") (positive? (hash-ref e 'compilations 0))))
          (hash-ref e 'module)) string<?))

;; check-dormant! : hash? -> void?
;;   Retain the unused child's expansion declaration without emitting its Wasm.
(define (check-dormant! result)
  (define index (read-build-index (hash-ref result 'artifactIndex)))
  (define modules (hash-ref index 'modules))
  (check-false (hash-ref (hash-ref modules (module-id 'app/main '(test))) 'runtime #f))
  (check-false (for/or ([p (in-list (hash-ref result 'interfaces))])
                 (eq? (hash-ref (read-module-interface p) 'id) 'webracket/unsafe/document))))

(define main (build-path source "main.rkt"))
(define output (build-path work "node-4"))
(define reference-interfaces #f)
(for ([jobs '(1 2 4)])
  (test-case (format "~a workers preserve diamond initialization, macro expansion, and shared identity" jobs)
    (define destination (build-path work (format "node-~a" jobs)))
    (define result (build! (format "cold-~a" jobs) main destination jobs))
    (check-run! result (expected 41))
    (check-dormant! result)
    (check-equal? (compiled result) '("app/left" "app/macros" "app/main" "app/right" "app/shared"))
    (define expanded
      (for/list ([e (in-list (hash-ref result 'expansionWorkerEvents))] #:when (equal? (hash-ref e 'kind) "start"))
        (hash-ref e 'module)))
    (check-equal? (length expanded) (if (= jobs 1) 0 (hash-ref result 'expansions)))
    (check-equal? (length expanded) (length (remove-duplicates expanded)))
    (for ([id (in-list expanded)]) (check-false (string-contains? id "#")))
    ;; Tiny expansions can finish before a sibling becomes ready; deterministic
    ;; overlap is checked by the barrier macros in test-parallel-expansion.rkt.
    (when (> jobs 1) (check-true (positive? (hash-ref result 'expansionWorkerProcesses))))
    (define interfaces (for/hasheq ([(id state) (in-hash (snapshot result))]) (values id (last state))))
    (if reference-interfaces (check-equal? interfaces reference-interfaces) (set! reference-interfaces interfaces))
    (define before (snapshot result))
    (define cached (build! (format "no-op-~a-to-~a" jobs (- 5 jobs)) main destination (- 5 jobs)))
    (no-work! cached)
    (check-equal? (snapshot cached) before)
    (define alternate (if (eq? backend 'threads) "processes" "threads"))
    (define switched
      (build! (format "backend-switch-~a" jobs) main destination jobs (list "--wasm-worker-backend" alternate)))
    (no-work! switched)
    (check-equal? (snapshot switched) before)
    (no-work! (build! (format "backend-switch-back-~a" jobs) main destination jobs))
    (set! latest result)))

(test-case "an implementation edit compiles only the owner and preserves dependent artifacts"
  (define before (snapshot latest))
  (define path (build-path source "shared.rkt"))
  (put! path (string-replace (file->string path) "(define (answer) 41)" "(define (answer) 42)"))
  (set! latest (build! "implementation-edit" main output 4))
  (check-equal? (compiled latest) '("app/shared"))
  (check-equal? (hash-ref latest 'expansions) 1)
  (check-run! latest (expected 42))
  (define after (snapshot latest))
  (for ([(id state) (in-hash before)] #:unless (eq? id 'app/shared)) (check-equal? (hash-ref after id) state))
  (check-equal? (last (hash-ref after 'app/shared)) (last (hash-ref before 'app/shared)))
  (no-work! (build! "implementation-no-op" main output 2)))

(test-case "macro and interface changes invalidate affected consumers"
  (define path (build-path source "macros.rkt"))
  (put! path (string-replace (file->string path) "generated))" "(+ generated 1)))"))
  (set! latest (build! "macro-edit" main output 4))
  (check-not-false (member "app/main" (compiled latest)))
  (check-false (member "app/shared" (compiled latest)))
  (check-run! latest (expected 42 1))
  (define shared (build-path source "shared.rkt"))
  (put! shared (string-append (file->string shared) "\n(provide added)\n(define added 7)\n"))
  (set! latest (build! "interface-edit" main output 4))
  (check-equal? (compiled latest) '("app/left" "app/main" "app/right" "app/shared"))
  (check-run! latest (expected 42 1))
  (no-work! (build! "interface-no-op" main output 1)))

(test-case "an interrupted pool leaves the previous published build and cache usable"
  (define manifest (build-path output "build.json"))
  (define index (build-path output "artifact-index.rktd"))
  (define state (build-path output ".build-cache/state.rktd"))
  (define paths (list manifest index state (string->path (hash-ref latest 'host))))
  (define before (map file->bytes paths))
  (define path (build-path source "shared.rkt"))
  (put! path (string-replace (file->string path) "(define (answer) 42)" "(define (answer) 43)"))
  (define cfg (webracket-cli-command-payload
               (parse-webracket-cli (vector "--node" "--strip-wasm-names" "--dest" (path->string output) (path->string main)))))
  (parameterize ([current-module-worker-observer (lambda (_) (error 'test "cancelled after worker start"))])
    (check-exn #rx"cancelled after worker start"
      (lambda () (build-module-graph cfg #:prefix "app" #:artifact-cache store #:jobs 4 #:wasm-worker-backend backend))))
  (check-equal? (map file->bytes paths) before)
  (check-run! latest (expected 42 1))
  (set! latest (build! "retry-after-cancellation" main output 4))
  (check-equal? (compiled latest) '("app/shared"))
  (check-run! latest (expected 43 1)))

(for ([jobs '(1 2 4)])
  (test-case (format "~a-worker browser loader preserves initialization and cached output" jobs)
    (define destination (build-path work (format "browser-~a" jobs)))
    (set! browser-result (build! (format "browser-~a" jobs) main destination jobs '("--browser")))
    (browser! (format "parallel-~a" jobs) browser-result (expected 43 1))
    (no-work! (build! (format "browser-no-op-~a" jobs) main destination jobs '("--browser")))))

(test-case "selected submodules retain parent initialization and dormant sibling semantics"
  (define result (build! "selected-child" main (build-path work "selected") 4 '("--submodule" "worker")))
  (check-run! result (append (drop-right (expected 43 1) 1) '("selected-child" "#<void>")))
  (check-dormant! result))

(test-case "workers recover missing Wasm from relocated publications with dependency sources denied"
  (define packages
    (for/list ([result (list latest browser-result)] [label '("node" "browser")])
      (define destination (build-path work (string-append label "-published")))
      (make-directory* destination)
      (define original (string->path (hash-ref result 'artifactIndex)))
      (define index-path (build-path destination "artifact-index.rktd"))
      (copy-file original index-path)
      (copy-directory/files (build-path (path-only original) "artifacts") (build-path destination "artifacts"))
      (define index (read-build-index index-path))
      (for ([id '(app/shared app/left app/right)])
        (define path (hash-ref (hash-ref (hash-ref index 'modules) id) 'runtime))
        (define binary (artifact-binary-path path (read-module-interface path)))
        (rename-file-or-directory binary (path-replace-extension binary #".unavailable")))
      index-path))
  (define hidden (build-path work "source-unavailable"))
  (rename-file-or-directory source hidden)
  (define denied (append (list source hidden store)
                        (for/list ([n '(1 2 4)]) (build-path work (format "node-~a" n)))
                        (for/list ([n '(1 2 4)]) (build-path work (format "browser-~a" n)))))
  (for ([index (in-list packages)] [label '("node" "browser")] [jobs '(2 4)])
    (define fresh (build-path work (string-append label "-consumer") "main.rkt"))
    (put! fresh (string-append "#lang webracket/base\n(require \"../app/left.rkt\" \"../app/right.rkt\" \"../app/macros.rkt\")\n"
                             "(js-log \"main-init\")\n(js-log (identity-value (left)))\n(js-log (right))\n(js-log (eq? shared same))\n"))
    (define options (append (if (equal? label "browser") '("--browser") '())
                            (list "--prefix" "consumer" "--artifact-only" "--artifact-index" index)))
    (define destination (build-path work (string-append label "-recovered")))
    (define cache (build-path work (string-append label "-recovery-store")))
    (when (equal? label "node")
      (define published-binaries
        (for/list ([path (in-directory (path-only index))]
                   #:when (member (path-get-extension path) '(#".wasm" #".unavailable"))) path))
      (define compiled-only
        (build! "source-free-compile-only" fresh destination jobs (cons "--compile-only" options)
                (append denied published-binaries) cache))
      (check-false (hash-ref compiled-only 'host))
      (check-equal? (hash-ref compiled-only 'compilations) 1)
      (check-equal? (hash-ref compiled-only 'links) 0))
    (define result (build! (string-append label "-source-free") fresh destination jobs options denied cache))
    (check-equal? (hash-ref result 'recoveries) 3)
    (check-equal? (hash-ref result 'expansions) (if (equal? label "node") 0 1))
    (check-equal? (hash-ref result 'compilations) (if (equal? label "node") 3 4))
    (if (equal? label "browser") (browser! "parallel-source-free" result (expected 43 1))
        (check-run! result (expected 43 1)))
    (define before (snapshot result))
    (define cached (build! (string-append label "-source-free-no-op") fresh destination (- 5 jobs) options denied cache))
    (no-work! cached)
    (check-equal? (snapshot cached) before)))

(call-with-output-file (build-path work "results.json")
  (lambda (out) (write-json (hasheq 'operations operations 'browsers browsers) out) (newline out)) #:exists 'replace)
(printf "RESULTS ~a\n" (build-path work "results.json"))
