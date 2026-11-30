#lang racket
(require json rackunit racket/runtime-path
         "../pkgs/webracket-lib/compiler/module-artifact.rkt"
         "../pkgs/webracket-lib/compiler/build-modules.rkt")
(define-runtime-path repo "..")
(define-runtime-path fixtures "repro-safari-loader")
(define worker (build-path repo "test/module-artifact-worker.rkt"))
(define driver (build-path repo "pkgs/webracket-lib/compiler/build-modules.rkt"))
(define work (simplify-path (make-temporary-file "safari-loader-~a" 'directory (build-path repo "local"))))
(define source (build-path work "source"))
(define store (build-path work "store"))
(define output (build-path work "output"))
(define operations '())
(define browsers '())
(define latest #f)
(copy-directory/files fixtures source)

;; put! : path? string? -> void?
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
  (unless (zero? status) (error 'safari-loader "~a: ~a" label transcript))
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
  (for/hasheq ([path (in-list (hash-ref result 'interfaces))])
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
  (for ([key '(expansions recoveries compilations assemblies links workerProcesses expansionWorkerProcesses)])
    (check-equal? (hash-ref result key) 0 (symbol->string key))))

;; queue! : string? hash? string? [boolean?] -> void?
;;   Freeze a deployment; optionally make export reflection fail in every browser.
(define (queue! label result expected [force? #f]) ; Default: native reflection behavior.
  (define host (string->path (hash-ref result 'host)))
  (define destination (build-path work "browsers" label))
  (make-directory* (path-only destination))
  (copy-directory/files (path-only host) destination)
  (define copied (build-path destination (file-name-from-path host)))
  (when force?
    (check-true (string-contains? (file->string copied) "<head>"))
    (put! copied (string-replace (file->string copied) "<head>"
      "<head><script>WebAssembly.Module.exports = () => { throw new TypeError('forced reflection failure'); };</script>")))
  (set! browsers (append browsers
    (list (hasheq 'case label 'host (path->string copied) 'expected (list (string-append expected "\n#<void>"))
                  'wasmRequests (add1 (length (hash-ref result 'interfaces))))))))

(test-case "two-module startup repro compiles and a no-op preserves every published file"
  (set! latest (build! "cold" (build-path source "main.rkt") output))
  (queue! "safari-loader-native" latest "(safari-loader-ok 41 42)")
  (queue! "safari-loader-reflection-throws" latest "(safari-loader-ok 41 42)" #t)
  (define before (publication latest))
  (no-work! (build! "no-op" (build-path source "main.rkt") output))
  (check-equal? (publication latest) before))

(test-case "implementation-only edit rebuilds only its module"
  (define before (snapshot latest))
  (define library (build-path source "library.rkt"))
  (put! library (string-replace (file->string library) "(box 40)" "(box 50)"))
  (set! latest (build! "implementation-edit" (build-path source "main.rkt") output))
  (check-equal? (hash-ref latest 'compilations) 1)
  (define after (snapshot latest))
  (check-equal? (for/list ([(id entry) (in-hash after)] #:unless (equal? entry (hash-ref before id))) id)
                '(app/library))
  (check-equal? (third (hash-ref before 'app/library)) (third (hash-ref after 'app/library)))
  (queue! "safari-loader-implementation-edit" latest "(safari-loader-ok 51 52)"))

(test-case "source-free consumer compilation and recovery preserve the loader check"
  (define published (build-path work "published"))
  (define original (string->path (hash-ref latest 'artifactIndex)))
  (make-directory* published)
  (define index-path (build-path published "artifact-index.rktd"))
  (copy-file original index-path)
  (copy-directory/files (build-path (path-only original) "artifacts") (build-path published "artifacts"))
  (define index (read-build-index index-path))
  (define library (hash-ref (hash-ref (hash-ref index 'modules) 'app/library) 'runtime))
  (define binary (artifact-binary-path library (read-module-interface library)))
  (rename-file-or-directory binary (path-add-extension binary #".unavailable"))
  (define hidden (build-path work "unavailable-source"))
  (rename-file-or-directory source hidden)
  (define consumer (build-path work "consumer/main.rkt"))
  (put! consumer (string-replace (file->string (build-path fixtures "main.rkt"))
                                 "\"library.rkt\"" "\"../app/library.rkt\""))
  (define destination (build-path work "source-free"))
  (define cache (build-path work "source-free-cache"))
  (define options (list "--prefix" "consumer" "--artifact-only" "--artifact-index" index-path))
  (define denied (list source hidden store output))
  (define result (build! "source-free" consumer destination options denied cache))
  (check-equal? (hash-ref result 'expansions) 1)
  (check-equal? (hash-ref result 'recoveries) 1)
  (check-equal? (hash-ref result 'compilations) 2)
  (queue! "safari-loader-source-free" result "(safari-loader-ok 51 52)" #t)
  (define before (publication result))
  (no-work! (build! "source-free-no-op" consumer destination options denied cache))
  (check-equal? (publication result) before))

(call-with-output-file (build-path work "results.json")
  (lambda (out) (write-json (hasheq 'operations operations 'browsers browsers) out) (newline out)))
(printf "RESULTS ~a\n" (build-path work "results.json"))
