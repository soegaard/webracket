#lang racket

(require json rackunit racket/runtime-path syntax/modresolve compiler/compilation-path
         "../pkgs/webracket-lib/compiler/module-artifact.rkt"
         "../pkgs/webracket-lib/compiler/expansion-artifact.rkt"
         "../pkgs/webracket-lib/compiler/build-modules.rkt"
         "../pkgs/webracket-lib/compiler/webify/handler-normalization.rkt")

(define-runtime-path repo "..")
(define-runtime-path repro "repro-native-reexport")
(define driver (build-path repo "pkgs/webracket-lib/compiler/build-modules.rkt"))
(define worker (build-path repo "test/module-artifact-worker.rkt"))
(define work (simplify-path (make-temporary-file "native-reexports-~a" 'directory (build-path repo "local"))))
(define source (build-path work "source"))
(define output (build-path work "output"))
(define store (build-path work "store"))
(define operations '())
(define browsers '())
(define latest #f)
(define compiled-host (make-parameter '()))
(copy-directory/files repro source)

;; put! : path? string? -> void?
;;   Keep controlled inputs and complete receipts inside the run directory.
(define (put! path text)
  (make-directory* (path-only path))
  (display-to-file text path #:exists 'replace))

;; invoke : path-string? list? -> (values integer? string? string?)
;;   Capture actual output from an isolated process using the repository packages.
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

;; build! : string? path? path? [list?] [list?] [path?] [regexp?] -> (or/c hash? #f)
;;   Check expected failures or record separate expansion, compilation, and linking work.
(define (build! label main dest [options '()] [denied '()] [cache store] [failure #f])
  ; Defaults: Node, accessible dependencies, shared cache, and successful compilation.
  (define guard (build-path work (string-append label ".guard.rktd")))
  (put! guard (format "~s" (hasheq 'denied (map path->string denied) 'compiled-host (compiled-host))))
  (define start (current-inexact-milliseconds))
  (define-values (status out err)
    (invoke (find-system-path 'exec-file)
            (append (if (null? (compiled-host)) '("-y") '()) (list worker driver guard "--dest" dest "--artifact-cache" cache)
                    (if (member "--prefix" options) '() '("--prefix" "app")) options (list main))))
  (put! (build-path work (string-append label ".log")) (string-append out err))
  (cond
    [failure
     (check-not-equal? status 0)
     (check-regexp-match failure (string-append out err))
     #f]
    [else
     (unless (zero? status) (error 'native-reexport-test "~a: ~a~a" label out err))
     (check-equal? err "")
     (define r (hash-set* (string->jsexpr out) 'case label 'wallMilliseconds (- (current-inexact-milliseconds) start)))
     (set! operations (append operations (list r)))
     (printf "~a: ~a ms; expand ~a, compile ~a, assemble ~a, link ~a\n"
             label (hash-ref r 'milliseconds) (hash-ref r 'expansions)
             (hash-ref r 'compilations) (hash-ref r 'assemblies) (hash-ref r 'links))
     (flush-output)
     r]))

;; check-run! : hash? string? -> void?
;;   Verify values, initialization order, and the absence of runtime errors.
(define (check-run! result expected)
  (define-values (status out err) (invoke (find-executable-path "node") (list (hash-ref result 'host))))
  (check-equal? status 0 err)
  (check-equal? err "")
  (check-equal? out (string-append expected "#<void>\n")))

;; no-work! : hash? -> void?
;;   A cached build must perform no compilation stages, regardless of elapsed time.
(define (no-work! result)
  (for ([key '(expansions recoveries compilerInvocations compilations assemblies links)])
    (check-equal? (hash-ref result key) 0 (symbol->string key))))

;; snapshot : hash? -> hash?
;;   Compare binary contents, timestamps, and interfaces without generated names.
(define (snapshot result)
  (for/hasheq ([p (in-list (cons (hash-ref result 'core) (hash-ref result 'interfaces)))])
    (define d (read-module-interface p))
    (define binary (artifact-binary-path p d))
    (values (hash-ref d 'id) (list (artifact-file-digest binary) (file-or-directory-modify-seconds binary)
                                  (hash-ref d 'interface-hash)))))

;; browser! : string? hash? string? -> void?
;;   Save exact messages and fetch counts for the Chrome checker.
(define (browser! label result expected)
  (set! browsers (append browsers (list (hasheq 'case label 'host (hash-ref result 'host)
                                               'expected (list (string-append expected "#<void>"))
                                               'wasmRequests (add1 (length (hash-ref result 'interfaces))))))))

;; descriptor : hash? symbol? -> hash?
;;   Locate a module interface using its stable logical identity.
(define (descriptor result id)
  (for/first ([p (in-list (hash-ref result 'interfaces))]
               #:do [(define d (read-module-interface p))] #:when (eq? (hash-ref d 'id) id)) d))

(test-case "library repro preserves native aliases without emitting unavailable cells"
  (define main (build-path source "main.rkt"))
  (define-values (status out err) (invoke (find-system-path 'exec-file) (list main)))
  (check-equal? status 0 err)
  (check-equal? out "42\n7\n")
  (check-equal? err "")
  (set! latest (build! "library-cold" main output))
  (check-run! latest out)
  (define d (descriptor latest 'app/library))
  (check-equal? (hash-ref d 'unavailable-runtime-exports) '((stop #%unsafe unsafe-assert-unreachable 0)))
  (check-false (assoc 'stop (hash-ref d 'exports)))
  (check-equal? (assoc 'first (hash-ref d 'exports)) '(first #%kernel unsafe-car))
  (define before (snapshot latest))
  (define warm (build! "library-no-op" main output))
  (no-work! warm)
  (check-equal? (snapshot warm) before)
  (check-run! warm out)
  (define b (build! "library-browser" main (build-path work "library-browser") '("--browser")))
  (browser! "library" b out))

(for ([file '("hint.rkt")]
      [label '("hint")]
      [expected '("42\n")])
  (test-case (format "~a repro matches native Racket and supports cached compilation" label)
    (define main (build-path source file))
    (define dest (build-path work label))
    (define-values (status out err) (invoke (find-system-path 'exec-file) (list main)))
    (check-equal? status 0 err)
    (check-equal? out expected)
    (check-equal? err "")
    (define r (build! (string-append label "-cold") main dest))
    (check-run! r expected)
    (define warm (build! (string-append label "-no-op") main dest))
    (no-work! warm)
    (check-run! warm expected)
    (define b (build! (string-append label "-browser") main (build-path work (string-append label "-browser")) '("--browser")))
    (browser! label b expected)))

(test-case "math repro publishes native re-exports before reaching the missing formatting provider"
  (define main (build-path source "math.rkt"))
  (define-values (status out err) (invoke (find-system-path 'exec-file) (list main)))
  (check-equal? status 0 err)
  (check-equal? out "3.141592653589793\n")
  (check-equal? err "")
  ;; The original failure happened during publication of unsafe/ops. The next
  ;; provider limitation is deliberately visible here; this is not a successful
  ;; math build or evidence that pi executes in separate mode.
  (define dest (build-path work "math"))
  (build! "math-runtime-limit" main dest '() '() store
          #rx"import dependency has no export table entry\n  dependency: 'racket-src/io/format/main-web")
  (define unsafe
    (for*/first ([directory (in-list (list dest store))]
                  [path (in-directory directory)] #:when (equal? (path-get-extension path) #".wre")
                 #:do [(define d (read-expansion-interface path))]
                 #:when (eq? (hash-ref d 'id) 'racket/unsafe/ops)) d))
  (check-not-false unsafe)
  (check-equal? (assoc 'unsafe-assert-unreachable (hash-ref unsafe 'unavailable-runtime-exports))
                '(unsafe-assert-unreachable #%unsafe unsafe-assert-unreachable 0)))

(test-case "renamed chains preserve native compile-time values and supported runtime primitives"
  (put! (build-path source "chain.rkt")
        "#lang racket/base\n(require \"library.rkt\")\n(provide answer (rename-out [stop unavailable] [first head]))\n")
  (put! (build-path source "phases.rkt")
        "#lang webracket/base\n(require \"chain.rkt\" (for-syntax racket/base \"chain.rkt\"))\n(define-syntax (native-value? stx) (datum->syntax stx (procedure? unavailable)))\n(displayln (native-value?))\n(displayln (answer))\n(displayln (head '(9)))\n")
  (define r (build! "renamed-phases" (build-path source "phases.rkt") (build-path work "phases")))
  (check-run! r "#t\n42\n9\n")
  (check-equal? (hash-ref (descriptor r 'app/chain) 'unavailable-runtime-exports)
                '((unavailable #%unsafe unsafe-assert-unreachable 0)))
  (define b (build! "renamed-phases-browser" (build-path source "phases.rkt") (build-path work "phases-browser") '("--browser")))
  (browser! "renamed-phases" b "#t\n42\n9\n"))

(test-case "native macro ownership survives publication with dependency sources unavailable"
  (define producer (build-path work "hint"))
  (define published (build-path work "hint-published"))
  (copy-directory/files producer published)
  (define native-sources
    (for/list ([spec '(racket/performance-hint racket/stxparam racket/private/stxparamkey)])
      (resolve-module-path spec #f)))
  (define bytecode
    (for/list ([path (in-list native-sources)])
      (define compiled (get-compilation-bytecode-file path))
      (check-true (file-exists? compiled))
      (list (path->string path) (path->string compiled))))
  (define main (build-path work "hint-consumer/main.rkt"))
  (put! main "#lang webracket/base\n(require \"../app/hint.rkt\" racket/performance-hint)\n(define-inline (next x) (+ x 2))\n(displayln (next 42))\n")
  (define options (list "--prefix" "consumer" "--artifact-index" (build-path published "artifact-index.rktd")))
  (define denied (append (list source producer store) native-sources))
  (define cache (build-path work "hint-recovery-store"))
  (parameterize ([compiled-host bytecode])
    (define r (build! "hint-source-free" main (build-path work "hint-recovered") options denied cache))
    (check-run! r "42\n44\n")
    (no-work! (build! "hint-source-free-no-op" main (build-path work "hint-recovered") options denied cache))))

(for ([name '("direct" "call" "value")]
      [program '("(require (only-in '#%unsafe unsafe-assert-unreachable))\n(provide unsafe-assert-unreachable)\n(unsafe-assert-unreachable)"
                 "(require \"library.rkt\")\n(stop)"
                 "(require \"chain.rkt\")\n(displayln (procedure? unavailable))")])
  (test-case (format "~a runtime use reports the native owner" name)
    (define main (build-path source (string-append name ".rkt")))
    (put! main (string-append "#lang webracket/base\n" program "\n"))
    (build! name main (build-path work name) '() '() store
            #rx"unsupported native runtime binding unsafe-assert-unreachable from #%unsafe at phase 0")))

(test-case "shadowed names and literals never become native primitive demands"
  (put! (build-path source "shadow.rkt")
        (string-append "#lang webracket/base\n(require (prefix-in native: \"library.rkt\"))\n(define (unsafe-assert-unreachable) 42)\n"
                       "(displayln (unsafe-assert-unreachable))\n"
                       "(displayln ((lambda (unsafe-assert-unreachable) (unsafe-assert-unreachable)) (lambda () 43)))\n"
                       "(displayln (let-values ([(unsafe-assert-unreachable) (lambda () 44)]) (unsafe-assert-unreachable)))\n"
                       "(displayln (letrec-values ([(unsafe-assert-unreachable) (lambda () 45)]) (unsafe-assert-unreachable)))\n"
                       "(displayln ((case-lambda [(unsafe-assert-unreachable) (unsafe-assert-unreachable)]) (lambda () 46)))\n"
                       "(displayln 'unsafe-assert-unreachable)\n"))
  (check-run! (build! "shadow" (build-path source "shadow.rkt") (build-path work "shadow"))
              "42\n43\n44\n45\n46\nunsafe-assert-unreachable\n")
  (check-equal? (linklet-free-variables
                '(linklet ((imported)) (local) (begin (define-values (local) 1))
                   (lambda (a . b) (letrec-values ([(c) (lambda () a)]) (list b c local imported)))) )
                '(begin list))
  (check-equal? (linklet-free-variables '(linklet (((foreign local))) () local foreign)) '(begin foreign))
  (check-equal? (linklet-free-variables '(linklet (((local foreign))) () local foreign) #:normalized? #t) '(begin foreign)))

(test-case "dormant unsupported code is retained and rejected when selected"
  (define main (build-path source "dormant.rkt"))
  (put! main "#lang webracket/base\n(displayln 42)\n(module+ test (require (only-in '#%unsafe unsafe-assert-unreachable)) (provide unsafe-assert-unreachable) (unsafe-assert-unreachable))\n")
  (define r (build! "dormant" main (build-path work "dormant")))
  (check-run! r "42\n")
  (define index (read-build-index (hash-ref r 'artifactIndex)))
  (define child (hash-ref (hash-ref index 'modules) (module-id 'app/dormant '(test))))
  (check-false (hash-ref child 'runtime #f))
  (check-true (file-exists? (hash-ref child 'expansion)))
  (void (build! "selected-dormant" main (build-path work "selected-dormant") '("--submodule" "test") '() store
                #rx"unsupported native runtime binding unsafe-assert-unreachable from #%unsafe")))

(test-case "native availability is validated and contributes to interface fingerprints"
  (define d (descriptor latest 'app/library))
  (define without (hash-set d 'unavailable-runtime-exports '()))
  (check-not-equal? (artifact-interface-hash d) (artifact-interface-hash without))
  (check-equal? (hash-ref d 'runtime-abi) (hash-ref without 'runtime-abi))
  (for ([rows '(((stop #%unsafe unsafe-assert-unreachable))
                ((stop #%unsafe unsafe-assert-unreachable 0) (stop #%unsafe unsafe-assert-unreachable 0))
                ((answer #%unsafe unsafe-assert-unreachable 0)))])
    (check-exn #rx"invalid native re-export metadata"
               (lambda () (check-unavailable-exports! (hash-set d 'unavailable-runtime-exports rows) (hash-ref d 'exports)))))
  (check-exn #rx"invalid native re-export metadata"
             (lambda () (check-unavailable-exports! (hash-set d 'native-export-version 99) (hash-ref d 'exports)))))

(test-case "an implementation edit rebuilds only the changed library"
  (define before (snapshot latest))
  (define library (build-path source "library.rkt"))
  (put! library (string-replace (file->string library) "42" "43"))
  (set! latest (build! "implementation-edit" (build-path source "main.rkt") output))
  (check-run! latest "43\n7\n")
  (check-equal? (for/list ([e (in-list (hash-ref latest 'events))]
                          #:when (and (equal? (hash-ref e 'stage) "compile") (positive? (hash-ref e 'compilations 0))))
                  (hash-ref e 'module)) '("app/library"))
  (define after (snapshot latest))
  (for ([(id state) (in-hash before)] #:unless (eq? id 'app/library)) (check-equal? (hash-ref after id) state))
  (check-equal? (last (hash-ref after 'app/library)) (last (hash-ref before 'app/library)))
  (no-work! (build! "edited-no-op" (build-path source "main.rkt") output))
  (void (build! "edited-browser" (build-path source "main.rkt") (build-path work "edited-browser") '("--browser"))))

(test-case "source-free recovery preserves native re-exports, diagnostics, and cache reuse"
  (define published (build-path work "published"))
  (copy-directory/files output published)
  (define index-path (build-path published "artifact-index.rktd"))
  (define index (read-build-index index-path))
  (define lib-path (hash-ref (hash-ref (hash-ref index 'modules) 'app/library) 'runtime))
  (define binary (artifact-binary-path lib-path (read-module-interface lib-path)))
  (rename-file-or-directory binary (path-replace-extension binary #".unavailable"))
  (define hidden (build-path work "source-unavailable"))
  (rename-file-or-directory source hidden)
  (define denied (list source hidden output store))
  (define cache (build-path work "recovery-store"))
  (define fresh (build-path work "fresh/main.rkt"))
  (define options (list "--prefix" "consumer" "--artifact-index" index-path))
  (put! fresh "#lang webracket/base\n(require \"../app/library.rkt\" (for-syntax racket/base \"../app/library.rkt\"))\n(define-syntax (native-value? stx) (datum->syntax stx (procedure? stop)))\n(displayln (native-value?))\n(displayln (answer))\n(displayln (first '(7)))\n")
  (define r (build! "source-free" fresh (build-path work "recovered") options denied cache))
  (check-equal? (hash-ref r 'recoveries) 1)
  (check-equal? (hash-ref r 'expansions) 1)
  (check-run! r "#t\n43\n7\n")
  (check-equal? (hash-ref (descriptor r 'app/library) 'unavailable-runtime-exports)
                '((stop #%unsafe unsafe-assert-unreachable 0)))
  (define before (snapshot r))
  (define warm (build! "source-free-no-op" fresh (build-path work "recovered") options denied cache))
  (no-work! warm)
  (check-equal? (snapshot warm) before)
  (define browser-published (build-path work "browser-published"))
  (copy-directory/files (build-path work "edited-browser") browser-published)
  (define browser-options (list "--prefix" "consumer" "--browser" "--artifact-index" (build-path browser-published "artifact-index.rktd")))
  (define b (build! "source-free-browser" fresh (build-path work "recovered-browser") browser-options
                    (cons (build-path work "edited-browser") denied) (build-path work "browser-recovery-store")))
  (browser! "source-free" b "#t\n43\n7\n")
  (put! (build-path work "fresh/bad.rkt") "#lang webracket/base\n(require \"../app/library.rkt\")\n(displayln (procedure? stop))\n")
  (void (build! "source-free-error" (build-path work "fresh/bad.rkt") (build-path work "recovered-bad") options denied cache
                #rx"unsupported native runtime binding unsafe-assert-unreachable from #%unsafe")))

(call-with-output-file (build-path work "results.json")
  (lambda (out) (write-json (hasheq 'operations operations 'browsers browsers) out) (newline out)) #:exists 'replace)
(printf "RESULTS ~a\n" (build-path work "results.json"))
