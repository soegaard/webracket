#lang racket

(require json rackunit racket/runtime-path syntax/modresolve compiler/compilation-path
         "../pkgs/webracket-lib/compiler/module-artifact.rkt"
         "../pkgs/webracket-lib/compiler/expansion-artifact.rkt"
         "../pkgs/webracket-lib/compiler/build-modules.rkt"
         (only-in "../pkgs/webracket-lib/compiler/webify/module-composer.rkt" webify-module-cell-id)
         (only-in "../pkgs/webracket-lib/compiler/driver.rkt"
                  current-provider-expansion-substitute webracket/base-provider-substitute
                  webracket/base-substitute-module-requires))

(define-runtime-path repo "..")
(define-runtime-path repro "repro-contract-provider-imports")
(define driver (build-path repo "pkgs/webracket-lib/compiler/build-modules.rkt"))
(define worker (build-path repo "test/module-artifact-worker.rkt"))
(define work (simplify-path (make-temporary-file "contract-provider-imports-~a" 'directory (build-path repo "local"))))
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
     (unless (zero? status) (error 'contract-provider-test "~a: ~a~a" label out err))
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

;; expand-with-policy : list? -> syntax?
;;   Exercise source import selection in a fresh native expansion namespace.
(define (expand-with-policy body)
  (parameterize ([current-namespace (make-base-namespace)]
                 [current-provider-expansion-substitute
                  (lambda (name phase)
                    (define routed (webracket/base-provider-substitute name phase))
                    (if (and (not (eq? routed name)) (provider-needs-native-expansion? name)) name routed))])
    (expand (webracket/base-substitute-module-requires
             (datum->syntax #f `(module probe racket/base ,@body))))))

(test-case "contract provider selection agrees across canonical, lib, and file paths"
  (for ([name '(racket/contract racket/contract/base racket/contract/combinator
               racket/contract/private/guts racket/contract/private/prop)])
    (define file (resolve-module-path name #f))
    (for ([spec (list name `(lib ,(format "~a.rkt" name)) `(file ,(path->string file)))])
      (check-true (provider-needs-native-expansion? spec))))
  (check-false (provider-needs-native-expansion? 'webracket/contract))
  (check-false (provider-needs-native-expansion? 'racket/list)))

(test-case "valid import combinations preserve native names, phases, and shared identity"
  (for ([body
         '(((require racket/contract/combinator racket/contract/base))
           ((require racket/contract/base racket/contract/combinator))
           ((require racket/contract/combinator) (require racket/contract/base))
           ((require (except-in racket/contract/combinator make-contract)
                     (rename-in racket/contract/base [complex/c renamed-complex/c])))
           ((require (prefix-in c: racket/contract/combinator)
                     (prefix-in b: racket/contract/base) (for-syntax racket/base))
            (begin-for-syntax
              (unless (free-identifier=? #'c:contract-continuation-mark-key #'b:contract-continuation-mark-key)
                (error 'test "shared native contract identity changed"))
              (unless (procedure? b:check-tail-contract) (error 'test "missing native helper"))))
           ((require (for-syntax racket/base racket/contract/combinator racket/contract/base))
            (begin-for-syntax (define c (complex/c real? real?))))
           ((require (for-meta 2 racket/base racket/contract/combinator racket/contract/base)))
           ((require (for-template racket/contract/combinator racket/contract/base)))
           ((require (for-label racket/contract/combinator racket/contract/base)))
           ((require racket/contract/combinator) (define (complex/c x) (+ x 1)))
           ((require racket/contract/combinator racket/contract/base)
            (provide (all-from-out racket/contract/combinator racket/contract/base))))])
    (check-not-exn (lambda () (expand-with-policy body)) (format "~s" body))))

(test-case "substitution does not add names absent from the requested provider"
  (check-exn #rx"not included"
    (lambda () (expand-with-policy '((require (only-in racket/contract/combinator complex/c))))))
  (check-exn #rx"unbound identifier"
    (lambda () (expand-with-policy '((require racket/contract/combinator) complex/c)))))

(test-case "the original import-pair repro executes and reuses its artifacts"
  (define main (build-path source "pair.rkt"))
  (define-values (status out err) (invoke (find-system-path 'exec-file) (list main)))
  (check-equal? status 0 err)
  (check-equal? out "42\n")
  (check-equal? err "")
  (define r (build! "pair-cold" main (build-path work "pair")))
  (check-run! r out)
  (define before (snapshot r))
  (define warm (build! "pair-no-op" main (build-path work "pair")))
  (no-work! warm)
  (check-equal? (snapshot warm) before)
  (check-run! warm out)
  (define b (build! "pair-browser" main (build-path work "pair-browser") '("--browser")))
  (browser! "pair" b out))

(test-case "sequence fixture clears the keyword cycle and reports its independent file-port limitation"
  (define main (build-path source "sequence.rkt"))
  (define-values (status out err) (invoke (find-system-path 'exec-file) (list main)))
  (check-equal? status 0 err)
  (check-equal? out "(0 1 2)\n")
  (check-equal? err "")
  ;; The keyword cycle is fixed. This larger dependency graph now reaches a
  ;; separate unsupported output/copy-file calls in racket/private/kw-file.
  ;; Their traversal order does not guarantee which arity error appears first.
  ;; Keep that limitation explicit; this is not a successful sequence build.
  (void (build! "sequence-runtime-limit" main (build-path work "sequence") '() '()
                (build-path work "sequence-store")
                #rx"primapp: too many arguments\n  in: \\(#%plain-app (call-with-output-file|open-output-file|with-output-to-file|copy-file) "))
  (check-regexp-match #rx"runtime racket/private/kw-file"
                      (file->string (build-path work "sequence-runtime-limit.log")))
  (check-false (regexp-match? #rx"expansion dependency cycle"
                             (file->string (build-path work "sequence-runtime-limit.log")))))

;; library-text : integer? -> string?
;;   Include a runtime contract, a native macro helper, and an unused test child.
(define (library-text increment)
  (format (string-append "#lang racket/base\n"
           "(require racket/contract/combinator racket/contract/base\n"
           " (only-in racket/contract define/contract) (for-syntax racket/base))\n"
           "(provide answer native-helper? (rename-out [contract-continuation-mark-key contract-key]))\n"
           "(define/contract (answer x) (-> integer? integer?) (+ x ~a))\n"
           "(define-syntax (native-helper? stx) (datum->syntax stx (procedure? check-tail-contract)))\n"
           "(module+ test (require rackunit racket/contract/combinator racket/contract/base)\n"
           " (displayln 'dormant-test-ran) (check-equal? (answer 40) ~a))\n") increment (+ 40 increment)))

(define main-text
  (string-append "#lang webracket/base\n(require \"library.rkt\")\n"
                 "(displayln (native-helper?))\n(displayln (answer 40))\n"))

(test-case "runtime routing, phase helpers, and dormant test metadata survive together"
  (put! (build-path source "library.rkt") (library-text 2))
  (put! (build-path source "main.rkt") main-text)
  (define-values (status out err) (invoke (find-system-path 'exec-file) (list (build-path source "main.rkt"))))
  (check-equal? status 0 err)
  (check-equal? out "#t\n42\n")
  (check-equal? err "")
  (set! latest (build! "library-cold" (build-path source "main.rkt") output))
  (check-run! latest "#t\n42\n")
  (check-not-false (descriptor latest 'webracket/contract))
  (define index (read-build-index (hash-ref latest 'artifactIndex)))
  (define d (read-expansion-interface (hash-ref (hash-ref (hash-ref index 'modules) 'app/library) 'expansion)))
  (for ([name '(racket/contract/base racket/contract/combinator)])
    (check-not-false (assoc name (hash-ref d 'host-resolutions))))
  (define child (hash-ref (hash-ref index 'modules) (module-id 'app/library '(test))))
  (check-false (hash-ref child 'runtime #f))
  (check-true (file-exists? (hash-ref child 'expansion)))
  (for ([p (in-list (hash-ref latest 'interfaces))])
    (check-false (regexp-match? #rx"rackunit|#74657374" (symbol->string (hash-ref (read-module-interface p) 'id))))))

(test-case "contract erasure still applies to generated native wrappers"
  (define main (build-path source "erasure.rkt"))
  (put! main (string-append "#lang webracket/base\n(require racket/contract/combinator racket/contract/base\n"
                           " (only-in racket/contract define/contract))\n"
                           "(define/contract (unchecked x) (-> integer? string?) x)\n(displayln (unchecked 42))\n"))
  (define-values (status _out err) (invoke (find-system-path 'exec-file) (list main)))
  (check-not-equal? status 0)
  (check-regexp-match #rx"contract" err)
  (check-run! (build! "erasure" main (build-path work "erasure")) "42\n"))

(test-case "an implementation edit rebuilds only its owning runtime module"
  (define before (snapshot latest))
  (put! (build-path source "library.rkt") (library-text 3))
  (set! latest (build! "implementation-edit" (build-path source "main.rkt") output))
  (check-run! latest "#t\n43\n")
  (check-equal? (for/list ([e (in-list (hash-ref latest 'events))]
                          #:when (and (equal? (hash-ref e 'stage) "compile") (positive? (hash-ref e 'compilations 0))))
                  (hash-ref e 'module)) '("app/library"))
  (define after (snapshot latest))
  (for ([(id state) (in-hash before)] #:unless (eq? id 'app/library))
    (check-equal? (hash-ref after id) state))
  (check-equal? (last (hash-ref after 'app/library)) (last (hash-ref before 'app/library)))
  (no-work! (build! "edited-no-op" (build-path source "main.rkt") output))
  (define b (build! "edited-browser" (build-path source "main.rkt") (build-path work "edited-browser") '("--browser")))
  (browser! "library" b "#t\n43\n"))

(test-case "published contract imports recover with producer and host dependency sources denied"
  (define published (build-path work "published"))
  (copy-directory/files output published)
  (define index-path (build-path published "artifact-index.rktd"))
  (define index (read-build-index index-path))
  (define lib-path (hash-ref (hash-ref (hash-ref index 'modules) 'app/library) 'runtime))
  (define binary (artifact-binary-path lib-path (read-module-interface lib-path)))
  (rename-file-or-directory binary (path-replace-extension binary #".unavailable"))
  (define hidden (build-path work "source-unavailable"))
  (rename-file-or-directory source hidden)
  (define contract-source (resolve-module-path 'racket/contract #f))
  (define host-sources
    (cons contract-source
      (for/list ([path (in-directory (path-replace-extension contract-source #""))]
                  #:when (equal? (path-get-extension path) #".rkt")) path)))
  (define bytecode
    (for/list ([path (in-list host-sources)]
                #:do [(define compiled (get-compilation-bytecode-file path))]
                #:when (file-exists? compiled))
      (list (path->string path) (path->string compiled))))
  (define denied
    (append host-sources (list source hidden output store
                              (build-path repo "pkgs/webracket/contract.rkt")
                              (build-path repo "pkgs/webracket/compiled/contract_rkt.zo"))))
  (define main (build-path work "fresh/main.rkt"))
  (put! main (string-replace main-text "\"library.rkt\"" "\"../app/library.rkt\""))
  (define options (list "--prefix" "consumer" "--artifact-index" index-path))
  (define cache (build-path work "recovery-store"))
  (parameterize ([compiled-host bytecode])
    (define r (build! "source-free" main (build-path work "recovered") options denied cache))
    (check-equal? (hash-ref r 'recoveries) 1)
    (check-equal? (hash-ref r 'expansions) 1)
    (check-run! r "#t\n43\n")
    ;; The original recovery bug kept the interface rows but omitted all five
    ;; generated contract-wrapper globals from the Wasm export section.
    (for ([interface (in-list (hash-ref r 'interfaces))]
            #:do [(define d (read-module-interface interface))]
            #:when (eq? (hash-ref d 'id) 'app/library))
      (define actual (wasm-export-names (artifact-binary-path interface d)))
      (for ([row (in-list (hash-ref d 'exports))])
        (check-not-false (member (symbol->string (webify-module-cell-id 'app/library (car row))) actual))))
    (define before (snapshot r))
    (define warm (build! "source-free-no-op" main (build-path work "recovered") options denied cache))
    (no-work! warm)
    (check-equal? (snapshot warm) before)
    (check-run! warm "#t\n43\n")
    (define browser-published (build-path work "browser-published"))
    (copy-directory/files (build-path work "edited-browser") browser-published)
    (define browser-options
      (list "--prefix" "consumer" "--browser" "--artifact-index" (build-path browser-published "artifact-index.rktd")))
    (define b (build! "source-free-browser" main (build-path work "recovered-browser") browser-options
                      (cons (build-path work "edited-browser") denied) (build-path work "browser-recovery-store")))
    (browser! "source-free" b "#t\n43\n")))

(call-with-output-file (build-path work "results.json")
  (lambda (out) (write-json (hasheq 'operations operations 'browsers browsers) out) (newline out)) #:exists 'replace)
(printf "RESULTS ~a\n" (build-path work "results.json"))

