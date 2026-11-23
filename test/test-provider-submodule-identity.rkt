#lang racket

(require json rackunit racket/runtime-path syntax/modresolve compiler/compilation-path
         "../pkgs/webracket-lib/compiler/module-artifact.rkt"
         "../pkgs/webracket-lib/compiler/expansion-artifact.rkt"
         "../pkgs/webracket-lib/compiler/build-modules.rkt")

(define-runtime-path repo "..")
(define-runtime-path namespace-repro "repro-provider-namespace")
(define-runtime-path phase-repro "repro-provider-list-phases")
(define driver (build-path repo "pkgs/webracket-lib/compiler/build-modules.rkt"))
(define worker (build-path repo "test/module-artifact-worker.rkt"))
(define work (simplify-path (make-temporary-file "provider-submodule-identity-~a" 'directory (build-path repo "local"))))
(define collection-roots (make-parameter '()))
(define compiled-host (make-parameter '()))
(define operations '())
(define browsers '())
(define cases (make-hash))

;; put! : path? string? -> void?
;;   Keep fixtures and receipts inside this run's private output directory.
(define (put! path text)
  (make-directory* (path-only path))
  (display-to-file text path #:exists 'replace))

;; invoke : path-string? list? -> (values integer? string? string?)
;;   Capture complete output in a fresh process with explicit collection roots.
(define (invoke executable args)
  (define out (open-output-string))
  (define err (open-output-string))
  (define status
    (parameterize ([current-directory repo] [current-output-port out] [current-error-port err]
                   [current-environment-variables (environment-variables-copy (current-environment-variables))])
      (putenv "WEBRACKET_COMPILE_SERVER" "0")
      (putenv "PLTCOLLECTS" (string-append (string-join (map path->string (append (collection-roots) (list (build-path repo "pkgs")))) ":") ":"))
      (apply system*/exit-code executable (map (lambda (v) (if (path? v) (path->string v) v)) args))))
  (values status (get-output-string out) (get-output-string err)))

;; build! : string? path? path? path? [list?] [list?] -> hash?
;;   Preserve stage counters, timings, and actual diagnostics for every build.
(define (build! label main dest store [options '()] [denied '()]) ; Defaults: ordinary parent selection and available inputs.
  (define guard (build-path work (string-append label ".guard.rktd")))
  (put! guard (format "~s" (hasheq 'denied (map path->string denied) 'compiled-host (compiled-host))))
  (define start (current-inexact-milliseconds))
  (define-values (status out err)
    (invoke (find-system-path 'exec-file)
            (append (if (null? (compiled-host)) '("-y") '())
                    (list worker driver guard "--dest" dest "--artifact-cache" store)
                    (if (member "--prefix" options) '() '("--prefix" "app"))
                    options (list main))))
  (put! (build-path work (string-append label ".log")) (string-append out err))
  (unless (zero? status) (error 'provider-identity-test "~a: ~a~a" label out err))
  (check-equal? err "")
  (define result (hash-set* (string->jsexpr out) 'case label 'wallMilliseconds (- (current-inexact-milliseconds) start)))
  (set! operations (append operations (list result)))
  (printf "~a: ~a ms; expand ~a, compile ~a, assemble ~a, link ~a\n"
          label (hash-ref result 'milliseconds) (hash-ref result 'expansions)
          (hash-ref result 'compilations) (hash-ref result 'assemblies) (hash-ref result 'links))
  (flush-output)
  result)

;; check-run! : hash? string? -> void?
;;   Check exact values, initialization output, and unexpected errors.
(define (check-run! result text)
  (define-values (status out err) (invoke (find-executable-path "node") (list (hash-ref result 'host))))
  (check-equal? status 0 err)
  (check-equal? err "")
  (check-equal? out (string-append text "#<void>\n")))

;; stage-ids : hash? string? -> list?
;;   Count real compilation work, excluding declaration-only refreshes.
(define (stage-ids result stage)
  (sort (for/list ([e (in-list (hash-ref result 'events))]
                   #:when (and (equal? (hash-ref e 'stage) stage)
                               (or (not (equal? stage "compile")) (positive? (hash-ref e 'compilations 0)))))
          (hash-ref e 'module)) string<?))

;; linked-ids : hash? -> list?
;;   Include cached modules as well as newly emitted Wasm.
(define (linked-ids result)
  (sort (map (lambda (p) (hash-ref (read-module-interface p) 'id)) (hash-ref result 'interfaces)) symbol<?))

;; snapshot : hash? -> hash?
;;   Detect binary, timestamp, or public-interface changes without generated names.
(define (snapshot result)
  (for/hasheq ([p (in-list (cons (hash-ref result 'core) (hash-ref result 'interfaces)))])
    (define d (read-module-interface p))
    (define binary (artifact-binary-path p d))
    (values (hash-ref d 'id) (list (artifact-file-digest binary) (file-or-directory-modify-seconds binary)
                                  (hash-ref d 'interface-hash)))))

;; no-work! : hash? -> void?
;;   Verify every stage counter instead of inferring cache reuse from timing.
(define (no-work! result)
  (for ([key '(expansions recoveries compilerInvocations compilations assemblies links)])
    (check-equal? (hash-ref result key) 0 (symbol->string key))))

;; dormant! : hash? symbol? -> void?
;;   Require the child expansion artifact while forbidding its runtime artifact.
(define (dormant! result parent)
  (define index (read-build-index (hash-ref result 'artifactIndex)))
  (define child (hash-ref (hash-ref index 'modules) (module-id parent '(test))))
  (check-false (hash-ref child 'runtime #f))
  (check-true (file-exists? (hash-ref child 'expansion)))
  (for ([id (in-list (linked-ids result))])
    (check-false (regexp-match? #rx"rackunit|#74657374" (symbol->string id)))))

;; browser! : string? hash? string? -> void?
;;   Save expected messages and fetch counts for the actual Chrome smoke runner.
(define (browser! label result text)
  (set! browsers (append browsers (list (hasheq 'case label 'host (hash-ref result 'host)
                                               'expected (list (string-append text "#<void>"))
                                               'wasmRequests (add1 (length (hash-ref result 'interfaces))))))))

(for ([fixture (in-list (list namespace-repro phase-repro))]
      [label '("namespace" "phase")]
      [parent '(app/formats/subject formats/subject)]
      [expected '("42\n" "#t\n")])
  (test-case (format "~a repro: native control, fresh build, no-op, and browser output" label)
    (define source (build-path work label "source"))
    (make-directory* (path-only source))
    (copy-directory/files fixture source)
    (define main (build-path source "main.rkt"))
    (define output (build-path work label "output"))
    (define store (build-path work label "store"))
    (parameterize ([collection-roots (list source)])
      (define-values (status out err) (invoke (find-system-path 'exec-file) (list main)))
      (check-equal? status 0 err)
      (check-equal? out expected)
      (check-equal? err "")
      (define cold (build! (string-append label "-cold") main output store))
      (check-run! cold expected)
      (dormant! cold parent)
      (define before (snapshot cold))
      (define warm (build! (string-append label "-no-op") main output store))
      (no-work! warm)
      (check-equal? (snapshot warm) before)
      (check-run! warm expected)
      ;; Inspect all emitted interfaces, including private intermediate products.
      (for* ([base (in-list (list output store))] [p (in-directory base)]
             #:when (equal? (path-get-extension p) #".wri"))
        (check-true (hash-has-key? before (hash-ref (read-module-interface p) 'id))))
      (define browser (build! (string-append label "-browser") main (build-path work label "browser") store '("--browser")))
      (dormant! browser parent)
      (browser! label browser expected)
      (hash-set! cases label (hasheq 'source source 'main main 'output output 'store store 'cold cold 'expected expected)))))

(test-case "native contract submodule MPIs survive dormant publication and source-free decoding"
  (define result (hash-ref (hash-ref cases "phase") 'cold))
  (define index (read-build-index (hash-ref result 'artifactIndex)))
  (define modules (hash-ref index 'modules))
  (define child (hash-ref modules (module-id 'formats/subject '(test))))
  (define path (hash-ref child 'expansion))
  (define d (read-expansion-interface path))
  (check-not-false (member (vector (module-id 'syntax/contract '(runtime))) (vector->list (hash-ref d 'module-path-indexes))))
  (check-not-false (member 'rackunit/main (hash-ref d 'deferred-runtime-requires)))
  (define root (read-expansion-interface (hash-ref (hash-ref modules 'app/main) 'expansion)))
  (check-not-false (member '(0 formats/subject) (hash-ref root 'requires)))
  (check-not-false (member '(0 formats/subject) (hash-ref root 'initialization-requires)))
  (define-values (_report recovered _result)
    (recover-expansion-artifact path (filter values (map (lambda (entry) (hash-ref entry 'expansion #f)) (hash-values modules)))))
  (check-equal? (hash-ref recovered 'manifest-hash) (hash-ref d 'manifest-hash)))

(test-case "selecting the inherited child executes its preserved provider bindings"
  (define c (hash-ref cases "namespace"))
  (define subject (build-path (hash-ref c 'source) "formats/subject.rkt"))
  (parameterize ([collection-roots (list (hash-ref c 'source))])
    (define options (list "--project-root" (hash-ref c 'source) "--submodule" "test"))
    (define r (build! "selected-child" subject (build-path work "selected") (hash-ref c 'store) options))
    (check-not-false (member (module-id 'app/formats/subject '(test)) (linked-ids r)))
    (check-run! r "2\n")
    (define b (build! "selected-browser" subject (build-path work "selected-browser") (hash-ref c 'store) (cons "--browser" options)))
    (browser! "selected-child" b "2\n")))

(test-case "a plain .rktl import retains its interface and initialization dependency"
  (define source (build-path work "plain"))
  (put! (build-path source "formats/value.rktl") "#lang racket/base\n(provide answer)\n(displayln 'library-init)\n(define answer 42)\n")
  (put! (build-path source "main.rkt") "#lang webracket/base\n(require \"formats/value.rktl\")\n(displayln answer)\n")
  (parameterize ([collection-roots (list source)])
    (define r (build! "plain-rktl" (build-path source "main.rkt") (build-path work "plain-out") (build-path work "plain-store")))
    (check-run! r "library-init\n42\n")
    (check-not-false (member 'formats/value (linked-ids r)))))

(test-case "runtime and dormant edits invalidate only their affected artifacts"
  (define c (hash-ref cases "namespace"))
  (define source (hash-ref c 'source))
  (define before (snapshot (hash-ref c 'cold)))
  (parameterize ([collection-roots (list source)])
    ;; Keep source locations unchanged so this isolates runtime code invalidation.
    (define helper (build-path source "helper.rkt"))
    (put! helper (string-replace (file->string helper) "42" "43"))
    (define r (build! "implementation-edit" (hash-ref c 'main) (hash-ref c 'output) (hash-ref c 'store)))
    (check-equal? (stage-ids r "expand") '("app/helper"))
    (check-equal? (stage-ids r "compile") '("app/helper"))
    (check-run! r "43\n")
    (define after (snapshot r))
    (for ([(id state) (in-hash before)] #:unless (eq? id 'app/helper)) (check-equal? (hash-ref after id) state))
    (define subject (build-path source "formats/subject.rkt"))
    (put! subject (string-replace (file->string subject) "(list #f 2)" "(list #f 3)"))
    (define dormant (build! "dormant-edit" (hash-ref c 'main) (hash-ref c 'output) (hash-ref c 'store)))
    (check-equal? (stage-ids dormant "expand") '("app/formats/subject"))
    (for ([key '(compilations assemblies links)]) (check-equal? (hash-ref dormant key) 0))
    (check-equal? (snapshot dormant) after)
    (check-run! dormant "43\n")
    (define warm (build! "edit-no-op" (hash-ref c 'main) (hash-ref c 'output) (hash-ref c 'store)))
    (no-work! warm)))

(for ([label '("namespace" "phase")]
      [dependency '(app/helper formats/subject)]
      [require-spec '("../app/helper.rkt" "../formats/subject.rktl")]
      [binding '(answer sentinel)]
      [expected '("43\n" "#t\n")])
  (test-case (format "~a source-free recovery, replayed imports, and cache reuse" label)
    (define c (hash-ref cases label))
    (define published (build-path work label "published"))
    (copy-directory/files (hash-ref c 'output) published)
    (define index-file (build-path published "artifact-index.rktd"))
    (define index (read-build-index index-file))
    (define runtime (hash-ref (hash-ref (hash-ref index 'modules) dependency) 'runtime))
    (define binary (artifact-binary-path runtime (read-module-interface runtime)))
    (rename-file-or-directory binary (path-replace-extension binary #".unavailable"))
    (define fresh (build-path work label "fresh/main.rkt"))
    (put! fresh (format "#lang webracket/base\n(require racket/list ~s)\n(displayln ~a)\n(module+ test (displayln (ormap values (list #f 2))))\n" require-spec binding))
    (define unavailable (build-path work label "source-unavailable"))
    (rename-file-or-directory (hash-ref c 'source) unavailable)
    (define host-sources
      (cons (resolve-module-path 'racket/list #f)
            (for/list ([p (in-directory (path-only (resolve-module-path 'rackunit #f)))]
                       #:when (equal? (path-get-extension p) #".rkt")) p)))
    (define host-binaries
      (for/list ([p (in-list host-sources)]
                  #:do [(define bytecode (get-compilation-bytecode-file p))]
                  #:when (file-exists? bytecode))
        (list (path->string p) (path->string bytecode))))
    (define denied (append host-sources (list (hash-ref c 'source) unavailable (hash-ref c 'store) (hash-ref c 'output)
                                             (build-path repo "pkgs/webracket/list.rkt")
                                             (build-path repo "pkgs/webracket/compiled/list_rkt.zo"))))
    (define dest (build-path work label "recovered"))
    (define store (build-path work label "recovery-store"))
    (define options (list "--prefix" "consumer" "--artifact-index" index-file))
    (parameterize ([compiled-host host-binaries])
      (define r (build! (string-append label "-source-free") fresh dest store options denied))
      (check-equal? (hash-ref r 'recoveries) 1)
      (check-equal? (stage-ids r "expand") '("consumer/main"))
      (check-run! r expected)
      (dormant! r 'consumer/main)
      (define before (snapshot r))
      (define warm (build! (string-append label "-source-free-no-op") fresh dest store options denied))
      (no-work! warm)
      (check-equal? (snapshot warm) before)
      (check-run! warm expected)
      (define selected (build! (string-append label "-source-free-selected") fresh (build-path work label "recovered-child") store
                               (append options '("--submodule" "test")) denied))
      (check-run! selected (string-append expected "2\n")))))

(call-with-output-file (build-path work "results.json")
  (lambda (out) (write-json (hasheq 'operations operations 'browsers browsers) out) (newline out)) #:exists 'replace)
(printf "RESULTS ~a\n" (build-path work "results.json"))
