#lang racket

(require json rackunit racket/runtime-path syntax/modresolve compiler/cm compiler/compilation-path
         "../pkgs/webracket-lib/compiler/module-artifact.rkt"
         "../pkgs/webracket-lib/compiler/build-modules.rkt")

(define-runtime-path repo "..")
(define-runtime-path fixtures "repro-domrect-wrappers")
(define worker (build-path repo "test/module-artifact-worker.rkt"))
(define driver (build-path repo "pkgs/webracket-lib/compiler/build-modules.rkt"))
(define linker (build-path repo "pkgs/webracket-lib/compiler/link-modules.rkt"))
(define work (simplify-path (make-temporary-file "domrect-artifacts-~a" 'directory (build-path repo "local"))))
(define source (build-path work "source"))
(define store (build-path work "store"))
(define output (build-path work "output"))
(define operations '())
(define browsers '())
(define latest #f)
(define published #f)
(define compiled-host (make-parameter '()))
(copy-directory/files fixtures source)

;; put! : path? string? -> void?
;;   Keep controlled inputs and receipts in this run's private directory.
(define (put! path text)
  (make-directory* (path-only path))
  (display-to-file text path #:exists 'replace))

;; invoke : list? -> (values integer? string? string?)
;;   Run the selected Racket and retain its full output.
(define (invoke args)
  (define out (open-output-string))
  (define err (open-output-string))
  (define status
    (parameterize ([current-directory repo] [current-output-port out] [current-error-port err]
                   [current-environment-variables (environment-variables-copy (current-environment-variables))])
      (putenv "WEBRACKET_COMPILE_SERVER" "0")
      (putenv "PLTCOLLECTS" (format "~a:~a:" source (build-path repo "pkgs")))
      (apply system*/exit-code (find-system-path 'exec-file)
             (map (lambda (value) (if (path? value) (path->string value) value)) args))))
  (values status (get-output-string out) (get-output-string err)))

;; build! : string? path? path? [list?] [list?] [path?] -> hash?
;;   Build in an isolated process, including the guard in every worker.
(define (build! label main destination [options '()] [denied '()] [cache store])
  ; Defaults: ordinary artifact discovery, accessible sources, and the shared store.
  (define guard (build-path work (string-append label ".guard.rktd")))
  (put! guard (format "~s" (hasheq 'denied (map path->string denied) 'compiled-host (compiled-host))))
  (define start (current-inexact-milliseconds))
  (define-values (status out err)
    (invoke (append (if (null? (compiled-host)) '("-y") '())
                    (list worker driver guard "--browser" "--strip-wasm-names"
                          "--dest" destination "--artifact-cache" cache)
                    (if (member "--prefix" options) '() '("--prefix" "app"))
                    options (list main))))
  (put! (build-path work (string-append label ".log")) (string-append out err))
  (unless (zero? status) (error 'domrect-artifacts "~a: ~a~a" label out err))
  (check-equal? err "")
  (define result (hash-set* (string->jsexpr out) 'case label
                            'wallMilliseconds (- (current-inexact-milliseconds) start)))
  (set! operations (append operations (list result)))
  (printf "~a: expand ~a, compile ~a, recover ~a, link ~a; ~a ms\n" label
          (hash-ref result 'expansions) (hash-ref result 'compilations)
          (hash-ref result 'recoveries) (hash-ref result 'links) (hash-ref result 'wallMilliseconds))
  (flush-output)
  result)

;; browser! : string? path-string? string? integer? -> void?
;;   Freeze each deployment before later builds change the original output.
(define (browser! label host expected count)
  (define destination (build-path work "browsers" label))
  (make-directory* destination)
  (define original (string->path host))
  (for ([path (in-list (directory-list (path-only original) #:build? #t))]
        #:when (and (file-exists? path) (member (path-get-extension path) '(#".wasm" #".html"))))
    (copy-file path (build-path destination (file-name-from-path path))))
  (set! browsers (append browsers
    (list (hasheq 'case label 'host (path->string (build-path destination (file-name-from-path original)))
                  'expected (list (string-append expected "\n#<void>")) 'wasmRequests count)))))

;; queue! : string? hash? string? -> void?
;;   Queue a separate-module browser run with the actual reachable module count.
(define (queue! label result expected)
  (browser! label (hash-ref result 'host) expected (add1 (length (hash-ref result 'interfaces)))))

;; no-work! : hash? -> void?
;;   Assert that a no-op starts no compiler stages or workers.
(define (no-work! result)
  (for ([key '(expansions recoveries compilerInvocations compilations assemblies links
                         workerProcesses expansionWorkerProcesses)])
    (check-equal? (hash-ref result key) 0 (symbol->string key))))

;; snapshot : hash? -> hash?
;;   Track semantic interfaces, binary bytes, and modification times.
(define (snapshot result)
  (for/hasheq ([path (in-list (cons (hash-ref result 'core) (hash-ref result 'interfaces)))])
    (define descriptor (read-module-interface path))
    (define binary (artifact-binary-path path descriptor))
    (values (hash-ref descriptor 'id)
            (list (artifact-file-digest binary) (file-or-directory-modify-seconds binary)
                  (hash-ref descriptor 'interface-hash)))))

;; publication : hash? -> hash?
;;   Check the loader and public Wasm files as well as private build records.
(define (publication result)
  (define directory (path-only (string->path (hash-ref result 'host))))
  (for/hash ([path (in-list (directory-list directory #:build? #t))]
             #:when (and (file-exists? path) (member (path-get-extension path) '(#".html" #".wasm"))))
    (values (file-name-from-path path) (list (artifact-file-digest path) (file-or-directory-modify-seconds path)))))

;; publish! : hash? -> path?
;;   Relocate only published interfaces, expansion directories and binaries.
(define (publish! result)
  (define destination (build-path work "published"))
  (define original (string->path (hash-ref result 'artifactIndex)))
  (make-directory* destination)
  (copy-file original (build-path destination "artifact-index.rktd"))
  (copy-directory/files (build-path (path-only original) "artifacts") (build-path destination "artifacts"))
  (build-path destination "artifact-index.rktd"))

(test-case "original rectangle accessor repro and unchanged build"
  (define result (build! "rectangle" (build-path source "rectangle.rkt") (build-path work "rectangle")))
  (queue! "rectangle-separate" result "(rectangle 10.0 20.0 100.0 40.0)")
  (define before (publication result))
  (no-work! (build! "rectangle-no-op" (build-path source "rectangle.rkt") (build-path work "rectangle")))
  (check-equal? (publication result) before))

(test-case "element, client and Range rectangles share the accessor type"
  (set! latest (build! "wrappers" (build-path source "main.rkt") output))
  (queue! "wrappers-separate" latest "(domrect-wrappers-ok 93 100.0)")
  (define before (snapshot latest))
  (define public-before (publication latest))
  (no-work! (build! "wrappers-no-op" (build-path source "main.rkt") output))
  (check-equal? (snapshot latest) before)
  (check-equal? (publication latest) public-before))

(test-case "ordinary browser compilation preserves the same wrapper behavior"
  (for ([name '("rectangle" "main")]
        [expected '("(rectangle 10.0 20.0 100.0 40.0)" "(domrect-wrappers-ok 93 100.0)")])
    (define destination (build-path work (string-append "ordinary-" name)))
    (define start (current-inexact-milliseconds))
    (define-values (status out err)
      (invoke (list "-y" (build-path repo "webracket.rkt") "--browser" "--strip-wasm-names"
                    "--provider-cache-dir" (build-path work "ordinary-provider-cache")
                    "--runtime-provider-cache-dir" (build-path work "ordinary-runtime-cache")
                    "--dest" destination (build-path source (string-append name ".rkt")))))
    (put! (build-path work (string-append "ordinary-" name ".log")) (string-append out err))
    (check-equal? status 0 (string-append out err))
    (define binaries (filter (lambda (path) (equal? (path-get-extension path) #".wasm"))
                             (directory-list destination #:build? #t)))
    (set! operations (append operations
      (list (hasheq 'case (string-append "ordinary-" name) 'wallMilliseconds (- (current-inexact-milliseconds) start)
                    'wasmBytes (apply + (map file-size binaries))))))
    (browser! (string-append "ordinary-" name)
              (path->string (build-path destination (string-append name ".html"))) expected (length binaries))))

(test-case "implementation-only edit changes one Wasm module and keeps its consumers"
  (define before (snapshot latest))
  (define library (build-path source "library.rkt"))
  (put! library (string-replace (file->string library) "(define (rectangle-width) 100)" "(define (rectangle-width) 120)"))
  (set! latest (build! "implementation-edit" (build-path source "main.rkt") output))
  (check-equal? (for/list ([event (in-list (hash-ref latest 'events))]
                          #:when (positive? (hash-ref event 'compilations 0)))
                  (hash-ref event 'module)) '("app/library"))
  (define after (snapshot latest))
  (for ([(id state) (in-hash before)] #:unless (eq? id 'app/library))
    (check-equal? (hash-ref after id) state))
  (check-equal? (last (hash-ref after 'app/library)) (last (hash-ref before 'app/library)))
  (check-not-equal? (car (hash-ref after 'app/library)) (car (hash-ref before 'app/library)))
  (queue! "implementation-edit" latest "(domrect-wrappers-ok 93 120.0)")
  (no-work! (build! "edited-no-op" (build-path source "main.rkt") output))
  (set! published (publish! latest)))

(test-case "incompatible producer interface cannot link to the previous consumer"
  (define library (build-path source "library.rkt"))
  (define original (file->string library))
  (put! library (string-replace original "(provide make-fixture-rectangle rectangle-width)"
                                        "(provide make-fixture-rectangle)"))
  (define changed (build! "interface-edit" library (build-path work "interface-edit")))
  (define old-index (read-build-index published))
  (define replacement
    (for/first ([path (in-list (hash-ref changed 'interfaces))]
                 #:when (eq? (hash-ref (read-module-interface path) 'id) 'app/library)) path))
  (define old-modules
    (for/list ([(id entry) (in-hash (hash-ref old-index 'modules))]
                #:when (hash-ref entry 'runtime #f))
      (if (eq? id 'app/library) replacement (hash-ref entry 'runtime))))
  (define-values (status out err)
    (invoke (append (list "-y" linker "--runtime" (hash-ref old-index 'core) "--root" "app/main"
                          "--dest" (build-path work "rejected-link")) old-modules)))
  (put! (build-path work "interface-rejected.log") (string-append out err))
  (check-not-equal? status 0)
  (check-regexp-match #rx"dependency interface mismatch: app/main requires app/library" err)
  (put! library original))

(test-case "published wrappers support source-free consumers and missing-Wasm recovery"
  (define index (read-build-index published))
  (define entry (hash-ref (hash-ref index 'modules) 'browser/private/shared-library-structs))
  (define runtime (hash-ref entry 'runtime))
  (define binary (artifact-binary-path runtime (read-module-interface runtime)))
  (rename-file-or-directory binary (path-replace-extension binary #".unavailable"))
  (define hidden (build-path work "source-unavailable"))
  (rename-file-or-directory source hidden)
  (define ffi-source (resolve-module-path 'webracket/private/ffi #f))
  (managed-compile-zo ffi-source)
  (define bytecode (get-compilation-bytecode-file ffi-source))
  (check-true (file-exists? bytecode))
  (define denied (list source hidden store output (build-path repo "pkgs/browser")
                       (build-path repo "pkgs/webracket/unsafe") ffi-source))
  (define fresh (build-path work "consumer/main.rkt"))
  (put! fresh (string-replace (file->string (build-path fixtures "main.rkt"))
                             "\"library.rkt\"" "\"../app/library.rkt\""))
  (define destination (build-path work "source-free"))
  (define cache (build-path work "recovered-store"))
  (define options (list "--prefix" "consumer" "--artifact-only" "--artifact-index" published))
  (parameterize ([compiled-host (list (list (path->string ffi-source) (path->string bytecode)))])
    (define result (build! "source-free" fresh destination options denied cache))
    (check-equal? (hash-ref result 'expansions) 1)
    (check-equal? (hash-ref result 'recoveries) 1)
    (check-equal? (hash-ref result 'compilations) 2)
    (queue! "source-free-recovery" result "(domrect-wrappers-ok 93 120.0)")
    (define before (snapshot result))
    (define public-before (publication result))
    (no-work! (build! "source-free-no-op" fresh destination options denied cache))
    (check-equal? (snapshot result) before)
    (check-equal? (publication result) public-before)))

(call-with-output-file (build-path work "results.json")
  (lambda (out) (write-json (hasheq 'operations operations 'browsers browsers) out) (newline out)) #:exists 'replace)
(printf "RESULTS ~a\n" (build-path work "results.json"))
