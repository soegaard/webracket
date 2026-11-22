#lang racket

(require json rackunit racket/runtime-path
         "../pkgs/webracket-lib/compiler/module-artifact.rkt"
         "../pkgs/webracket-lib/compiler/expansion-artifact.rkt"
         "../pkgs/webracket-lib/compiler/build-modules.rkt"
         "../pkgs/webracket-lib/compiler/module-phase.rkt")

(define-runtime-path repo "..")
(define driver (build-path repo "pkgs/webracket-lib/compiler/build-modules.rkt"))
(define linker (build-path repo "pkgs/webracket-lib/compiler/link-modules.rkt"))
(define worker (build-path repo "test/module-artifact-worker.rkt"))
(define work (simplify-path (make-temporary-file "missing-artifacts-~a" 'directory (build-path repo "local"))))
(define operations '())
(define browsers '())
(define sdk #f)
(define compiler (build-path repo "pkgs/webracket-lib/compiler/compile-module.rkt"))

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
    (parameterize ([current-directory repo] [current-output-port out] [current-error-port err])
      (apply system*/exit-code executable (map (lambda (v) (if (path? v) (path->string v) v)) args))))
  (values status (get-output-string out) (get-output-string err)))

;; operation! : string? path? list? [list?] -> hash?
;;   Guard unavailable inputs and retain separate stage timings.
(define (operation! label tool args [denied '()]) ; Default: no extra denied paths.
  (define guard (build-path work (string-append label ".denied.rktd")))
  (put! guard (format "~s" (map path->string denied)))
  (define start (current-inexact-milliseconds))
  (define-values (status out err)
    (invoke (find-system-path 'exec-file) (append (list "-y" worker tool guard) args)))
  (put! (build-path work (string-append label ".log")) (string-append out err))
  (unless (zero? status) (error 'missing-artifact-test "~a: ~a~a" label out err))
  (check-equal? err "")
  (define r (hash-set* (string->jsexpr out) 'case label 'wallMilliseconds (- (current-inexact-milliseconds) start)))
  (set! operations (append operations (list r)))
  (printf "~a: ~a ms; expand ~a, compile ~a, assemble ~a, link ~a\n"
          label (hash-ref r 'milliseconds) (hash-ref r 'expansions 0)
          (hash-ref r 'compilations) (hash-ref r 'assemblies)
          (hash-ref r 'links (if (equal? (hash-ref r 'operation #f) "link") 1 0)))
  (flush-output)
  r)

;; build! : string? path? path? [list?] [boolean?] -> hash?
;;   Select a root or nested entry while sharing only a published core SDK.
(define (build! label source dest [children '()] [browser? #f]) ; Defaults: root entry, Node target.
  (operation! label driver
              (append (list (if browser? "--browser" "--node") "--dest" dest "--prefix" "demo")
                      (if (and sdk (not browser?)) (list "--artifact-index" sdk) '())
                      (append-map (lambda (child) (list "--submodule" (symbol->string child))) children)
                      (list source))))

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

;; native-output : path? -> (values string? string?)
;;   Distinguish native module visits from runtime initialization in a fresh namespace.
(define (native-output main)
  (define expansion (open-output-string))
  (define runtime (open-output-string))
  (parameterize ([current-namespace (make-base-namespace)] [current-directory (path-only main)]
                 [current-load-relative-directory (path-only main)] [read-accept-reader #t])
    (define code
      (parameterize ([current-output-port expansion])
        (compile (call-with-input-file main (lambda (in) (read-syntax main in))))))
    (parameterize ([current-output-port expansion] [current-module-declare-name (make-resolved-module-path main)])
      (eval code))
    (parameterize ([current-output-port runtime]) (dynamic-require main #f)))
  (values (get-output-string expansion) (get-output-string runtime)))

;; keep-sdk! : hash? -> void?
;;   Reuse the independent core without claiming ownership of fixture modules.
(define (keep-sdk! result)
  (define index (call-with-input-file (hash-ref result 'artifactIndex) read))
  (define directory (build-path work "sdk"))
  (make-directory* directory)
  (copy-directory/files (build-path (path-only (hash-ref result 'artifactIndex)) "artifacts") (build-path directory "artifacts"))
  (for ([path (in-directory (build-path directory "artifacts"))] #:when (file-exists? path))
    (define original (build-path (path-only (hash-ref result 'artifactIndex)) (find-relative-path directory path)))
    (file-or-directory-modify-seconds path (file-or-directory-modify-seconds original)))
  (set! sdk (build-path directory "artifact-index.rktd"))
  (put! sdk (format "~s" (hash-set index 'modules (hasheq 'module-protocol (hash-ref (hash-ref index 'modules) 'module-protocol))))))

;; package! : hash? path? -> path?
;;   Publish only the immutable package, excluding source and private reports.
(define (package! result directory)
  (make-directory* directory)
  (define index (string->path (hash-ref result 'artifactIndex)))
  (copy-directory/files (build-path (path-only index) "artifacts") (build-path directory "artifacts"))
  (define output (build-path directory "artifact-index.rktd"))
  (copy-file index output)
  (for ([p (in-directory directory)] #:when (file-exists? p))
    (define original (build-path (path-only index) (find-relative-path directory p)))
    (file-or-directory-modify-seconds p (file-or-directory-modify-seconds original)))
  output)

;; package-digests : path? -> hash?
;;   Assert that generating artifacts never modifies the input package.
(define (package-digests directory)
  (for/hash ([p (in-directory directory)] #:when (file-exists? p))
    (values (find-relative-path directory p) (artifact-file-digest p))))

(define sources (build-path work "producer-source"))
(define producer-out (build-path work "producer-out"))
(define lib (build-path sources "lib.rkt"))
(define seed (build-path sources "seed.rkt"))
(define lib-text "#lang racket/base\n(require (for-syntax racket/base))\n(provide answer (for-syntax phase-answer))\n(define (answer) 42)\n(begin-for-syntax (define (phase-answer) 77))\n(module child racket/base (provide child-answer) (define (child-answer) 99))\n")
(put! lib lib-text)
(put! seed "#lang racket/base\n(require (for-syntax \"lib.rkt\"))\n(displayln 'producer)\n")
(define cases
  (list (list "runtime" "(require demo/lib)\n(displayln (answer))\n" 'demo/lib "42\n")
        (list "phase" "(require (for-template demo/lib))\n(displayln (phase-answer))\n" 'demo/lib@1 "77\n")
        (list "submodule" "(require (submod demo/lib child))\n(displayln (child-answer))\n" (module-id 'demo/lib '(child)) "99\n")))
(define producer #f)
(define package #f)
(define shared (build-path work "shared-cache"))
(define denied '())
(define results (make-hash))

;; consume! : string? string? path? path? [list?] -> hash?
;;   Build a new consumer against relocated artifacts and a shared content cache.
(define (consume! label name index destination [extra '()] #:cache [cache shared]) ; Defaults: compile and link, shared cache.
  (operation! label driver
              (append (list "--node" "--dest" destination "--prefix" "client" "--artifact-index" index
                            "--artifact-cache" cache) extra (list (build-path work "consumer" (string-append name ".rkt"))))
              denied))

(test-case "repros: a published expansion-only module, unused code phase, and unused submodule have no Wasm"
  (set! producer (build! "publish-repros" seed producer-out))
  (check-run! producer "producer\n")
  (set! package (package! producer (build-path work "package")))
  (define entries (hash-ref (read-build-index package) 'modules))
  (for ([row (in-list cases)])
    (match-define (list name body id expected) row)
    (check-false (hash-ref (hash-ref entries id) 'runtime #f))
    (check-true (path? (hash-ref (hash-ref entries id) 'expansion)))
    (define native (build-path sources (string-append name ".rkt")))
    (put! native (string-append "#lang racket/base\n" (string-replace body "demo/lib" "\"lib.rkt\"")))
    (define-values (_visit output) (native-output native))
    (check-equal? output expected)
    (put! (build-path work "consumer" (string-append name ".rkt")) (string-append "#lang racket/base\n" body)))
  (define unavailable (path-add-extension sources #".unavailable"))
  (define private (path-add-extension producer-out #".unavailable"))
  (rename-file-or-directory sources unavailable)
  (rename-file-or-directory producer-out private)
  (set! denied (list sources unavailable producer-out private)))

(test-case "all three missing units compile source-free and produce the native results"
  (define before (package-digests (path-only package)))
  (for ([row (in-list cases)])
    (match-define (list name body id expected) row)
    (define r (consume! (string-append name "-cold") name package (build-path work (string-append name "-out"))))
    (check-equal? (stage-ids r "recover" 'recoveries) (list (symbol->string id)))
    (check-equal? (stage-ids r "compile" 'compilations) (sort (list (format "client/~a" name) (symbol->string id)) string<?))
    (check-run! r expected)
    (hash-set! results name r))
  (check-equal? before (package-digests (path-only package))))

(test-case "warm builds do no recovery, expansion, code generation, assembly, or linking"
  (for ([row (in-list cases)])
    (match-define (list name body id expected) row)
    (define before (snapshot (hash-ref results name)))
    (define r (consume! (string-append name "-warm") name package (build-path work (string-append name "-out"))))
    (for ([field '(recoveries expansions compilations assemblies links)]) (check-equal? (hash-ref r field) 0))
    (check-equal? (snapshot r) before)
    (check-run! r expected)))

(test-case "a relocated package and a second consumer reuse generated units across build directories"
  (define relocated (build-path work "relocated-package"))
  (copy-directory/files (path-only package) relocated)
  (define index (build-path relocated "artifact-index.rktd"))
  (put! (build-path work "consumer/second.rkt") "#lang racket/base\n(require demo/lib)\n(displayln (answer))\n")
  (define r (consume! "second-consumer" "second" index (build-path work "second-out")))
  (check-equal? (hash-ref r 'recoveries) 0)
  (check-equal? (stage-ids r "compile" 'compilations) '("client/second"))
  (check-equal? (hash-ref (snapshot r) 'demo/lib) (hash-ref (snapshot (hash-ref results "runtime")) 'demo/lib))
  (check-run! r "42\n"))

(test-case "missing local Wasm regenerates only that unit and retains the consumer binary"
  (define before (snapshot (hash-ref results "runtime")))
  (define path
    (for/first ([path (in-list (hash-ref (hash-ref results "runtime") 'interfaces))]
                #:when (eq? (hash-ref (read-module-interface path) 'id) 'demo/lib)) path))
  (delete-file (artifact-binary-path path (read-module-interface path)))
  (define r (consume! "missing-cache-binary" "runtime" package (build-path work "runtime-out")))
  (check-equal? (hash-ref r 'recoveries) 0)
  (check-equal? (hash-ref r 'expansions) 0)
  (check-equal? (stage-ids r "compile" 'compilations) '("demo/lib"))
  (check-equal? (hash-ref (snapshot r) 'client/runtime) (hash-ref before 'client/runtime))
  (check-equal? (caddr (hash-ref (snapshot r) 'demo/lib)) (caddr (hash-ref before 'demo/lib)))
  (check-run! r "42\n")
  (hash-set! results "runtime" r))

(test-case "compilation needs no pre-existing dependency Wasm and linking needs no expansion artifacts"
  (define wasm (for/list ([p (in-directory (path-only package))] #:when (equal? (path-get-extension p) #".wasm")) p))
  (for ([p (in-list wasm)]) (rename-file-or-directory p (path-add-extension p #".unavailable")))
  (define old-denied denied)
  (set! denied (append wasm (list shared) denied))
  (define r (consume! "source-free-compile" "runtime" package (build-path work "compile-only") '("--compile-only")
                      #:cache (build-path work "source-free-cache")))
  (check-equal? (hash-ref r 'links) 0)
  (check-equal? (hash-ref r 'recoveries) 1)
  (for ([p (in-list wasm)]) (rename-file-or-directory (path-add-extension p #".unavailable") p))
  (set! denied old-denied)
  (define paths
    (for/list ([p (in-list (cons (hash-ref r 'core) (hash-ref r 'interfaces)))] [i (in-naturals)])
      (define dir (build-path work "link-inputs" (number->string i)))
      (make-directory* dir)
      (define d (read-module-interface p))
      (define target (build-path dir (file-name-from-path p)))
      (copy-file p target)
      (copy-file (artifact-binary-path p d) (build-path dir (hash-ref d 'wasm)))
      target))
  (define linked
    (operation! "source-free-link" linker
                (append (list "--runtime" (car paths) "--root" "client/runtime" "--dest" (build-path work "linked")) (cdr paths))
                (append denied (list (path-only package) shared (build-path work "source-free-cache")
                                     (build-path work "compile-only") (build-path work "consumer")))))
  (for ([field '(sourceExtractions compilations assemblies)]) (check-equal? (hash-ref linked field) 0))
  (check-run! linked "42\n"))

;; republish! : string? string? -> path?
;;   Build a changed producer in isolation, then remove its sources again.
(define (republish! label text)
  (rename-file-or-directory (path-add-extension sources #".unavailable") sources)
  (rename-file-or-directory (path-add-extension producer-out #".unavailable") producer-out)
  (put! lib text)
  (define r (build! (string-append "publish-" label) seed producer-out))
  (define index (package! r (build-path work (string-append "package-" label))))
  (rename-file-or-directory sources (path-add-extension sources #".unavailable"))
  (rename-file-or-directory producer-out (path-add-extension producer-out #".unavailable"))
  index)

(test-case "implementation-only package edits preserve consumer Wasm and public interfaces"
  (define before (snapshot (hash-ref results "runtime")))
  (set! lib-text (string-replace lib-text "42" "43"))
  (set! package (republish! "body-edit" lib-text))
  (define r (consume! "body-edit" "runtime" package (build-path work "runtime-out")))
  (check-equal? (hash-ref r 'expansions) 0)
  (check-equal? (stage-ids r "compile" 'compilations) '("demo/lib"))
  (check-equal? (changed before (snapshot r)) '("demo/lib"))
  (check-equal? (caddr (hash-ref before 'demo/lib)) (caddr (hash-ref (snapshot r) 'demo/lib)))
  (check-run! r "43\n")
  (hash-set! results "runtime" r))

(test-case "unused phase and submodule edits preserve reachable Wasm despite a changed directory"
  (define before (snapshot (hash-ref results "runtime")))
  (set! lib-text (string-replace (string-replace lib-text "77" "78") "99" "100"))
  (set! package (republish! "unused-edit" lib-text))
  (define r (consume! "unused-edit" "runtime" package (build-path work "runtime-out")))
  (check-equal? (hash-ref r 'recoveries) 1)
  (check-equal? (hash-ref r 'expansions) 1) ; Phase-one code is a legitimate expansion input.
  (check-equal? (hash-ref r 'compilations) 0)
  (check-equal? (snapshot r) before)
  (check-run! r "43\n"))

(test-case "adding an unused published child preserves existing runtime code and timestamps"
  (define before (snapshot (hash-ref results "runtime")))
  (set! lib-text (string-append lib-text "(module extra racket/base (provide unused) (define unused 123))\n"))
  (set! package (republish! "added-child" lib-text))
  (define r (consume! "added-child" "runtime" package (build-path work "runtime-out")))
  (check-equal? (hash-ref r 'recoveries) 1)
  (for ([field '(compilations assemblies links)]) (check-equal? (hash-ref r field) 0))
  (check-equal? (snapshot r) before)
  (check-run! r "43\n"))

(test-case "compiler options use separate generated artifact cache entries"
  (define r (consume! "stripped" "runtime" package (build-path work "stripped-out") '("--strip-wasm-names")))
  (check-equal? (hash-ref r 'recoveries) 0)
  (check-equal? (stage-ids r "compile" 'compilations) '("client/runtime" "demo/lib"))
  (check-run! r "43\n")
  (define warm (consume! "stripped-warm" "runtime" package (build-path work "stripped-out") '("--strip-wasm-names")))
  (for ([field '(recoveries expansions compilations assemblies links)]) (check-equal? (hash-ref warm field) 0)))

(test-case "the standalone artifact compiler recovers the selected unit without dependency source or Wasm"
  (define index (read-build-index package))
  (define entries (hash-ref index 'modules))
  (define expansion (hash-ref (hash-ref entries 'demo/lib) 'expansion))
  (define paths (for/list ([entry (in-hash-values entries)] #:when (hash-ref entry 'expansion #f)) (hash-ref entry 'expansion)))
  (define r
    (operation! "standalone-artifact" compiler
                (append (list "--node" "--runtime" (hash-ref index 'core) "--dest" (build-path work "standalone")
                              "--interface" (hash-ref (hash-ref entries 'module-protocol) 'runtime)
                              "--recovery-cache" (build-path shared "reports"))
                        (append-map (lambda (path) (list "--expansion-interface" path)) paths)
                        (list "compile-artifact" expansion)) denied))
  (check-equal? (hash-ref r 'expansions) 0)
  (check-equal? (hash-ref r 'compilations) 1)
  (check-equal? (hash-ref (read-module-interface (hash-ref r 'interface)) 'id) 'demo/lib))

(define rich-source (build-path work "rich-source"))
(define rich-out (build-path work "rich-out"))
(define rich-seed (build-path rich-source "seed.rkt"))
(define rich-lib (build-path rich-source "lib.rkt"))
(define rich-text
  "#lang racket/base\n(require (for-syntax racket/base) \"dep.rkt\")\n(provide answer m)\n(displayln 'lib)\n(define state (box 0))\n(define (answer) (+ n 32))\n(define-syntax-rule (m) (+ (answer) 1))\n(module* child #f (provide bump)\n (define (bump) (set-box! state (add1 (unbox state))) (unbox state)))\n(module branch racket/base\n (module leaf racket/base\n  (require (for-syntax racket/base) (for-meta 2 racket/base))\n  (provide leaf (for-meta 2 high))\n  (define leaf 9)\n  (begin-for-syntax (begin-for-syntax (define high 88)))))\n(module+ test (displayln 'test-one) (displayln (answer)))\n(module+ test (displayln 'test-two))\n")
(put! rich-lib rich-text)
(put! (build-path rich-source "dep.rkt") "#lang racket/base\n(provide n)\n(displayln 'dep)\n(define n 10)\n")
(put! rich-seed "#lang racket/base\n(require (for-label \"lib.rkt\"))\n(displayln 'seed)\n")
(define rich-package #f)
(define rich-denied '())
(define rich-result #f)
(define rich-body
  "#lang racket/base\n(require (submod demo/lib child) (rename-in (submod demo/lib child) [bump again])\n (submod demo/lib branch leaf) (for-meta -2 (submod demo/lib branch leaf)))\n(displayln (bump)) (displayln (again)) (displayln leaf) (displayln high)\n")

(test-case "new runtime demand recursively generates dependencies, private parent cells, and nested phase-two code"
  (define r (build! "rich-producer" rich-seed rich-out))
  (set! rich-package (package! r (build-path work "rich-package")))
  (put! (build-path work "consumer/rich.rkt") rich-body)
  (rename-file-or-directory rich-source (path-add-extension rich-source #".unavailable"))
  (rename-file-or-directory rich-out (path-add-extension rich-out #".unavailable"))
  (set! rich-denied (list rich-source rich-out (path-add-extension rich-source #".unavailable") (path-add-extension rich-out #".unavailable")))
  (set! denied (append denied rich-denied))
  (set! rich-result (consume! "rich-runtime" "rich" rich-package (build-path work "rich-consumer")))
  (check-equal? (stage-ids rich-result "recover" 'recoveries)
                (sort (map symbol->string (list 'demo/dep 'demo/lib (module-id 'demo/lib '(child))
                                                (module-id 'demo/lib '(branch leaf)) (module-phase-id (module-id 'demo/lib '(branch leaf)) 2))) string<?))
  (check-run! rich-result "dep\nlib\n1\n2\n9\n88\n"))

(test-case "previously unused module+ fragments run in source order with parent initialization once"
  (put! (build-path work "consumer/plus.rkt") "#lang racket/base\n(require (submod demo/lib test))\n")
  (define r (consume! "module-plus" "plus" rich-package (build-path work "plus-out")))
  (check-equal? (stage-ids r "recover" 'recoveries) (list (symbol->string (module-id 'demo/lib '(test)))))
  (check-run! r "dep\nlib\ntest-one\n42\ntest-two\n"))

(test-case "macro changes in published directories invalidate expansion and preserve stable runtime units"
  (put! (build-path work "consumer/macro.rkt") "#lang racket/base\n(require demo/lib)\n(displayln (m))\n")
  (define before (consume! "macro-cold" "macro" rich-package (build-path work "macro-out")))
  (check-run! before "dep\nlib\n43\n")
  (rename-file-or-directory (path-add-extension rich-source #".unavailable") rich-source)
  (rename-file-or-directory (path-add-extension rich-out #".unavailable") rich-out)
  (put! rich-lib (string-replace rich-text "(+ (answer) 1)" "(+ (answer) 2)"))
  (define published (build! "publish-macro-edit" rich-seed rich-out))
  (set! rich-package (package! published (build-path work "rich-macro-package")))
  (rename-file-or-directory rich-source (path-add-extension rich-source #".unavailable"))
  (rename-file-or-directory rich-out (path-add-extension rich-out #".unavailable"))
  (define after (consume! "macro-edit" "macro" rich-package (build-path work "macro-out")))
  (check-equal? (hash-ref after 'expansions) 1)
  (check-equal? (stage-ids after "compile" 'compilations) '("client/macro"))
  (check-equal? (changed (snapshot before) (snapshot after)) '("client/macro"))
  (check-run! after "dep\nlib\n44\n"))

(test-case "browser artifacts recover all three missing unit kinds and preserve shared cells"
  (rename-file-or-directory (path-add-extension rich-source #".unavailable") rich-source)
  (define published (build! "browser-producer" rich-seed (build-path work "browser-producer") '() #t))
  (define index (package! published (build-path work "browser-package")))
  (rename-file-or-directory rich-source (path-add-extension rich-source #".unavailable"))
  (define before (package-digests (path-only index)))
  (define r
    (operation! "browser-source-free" driver
                (list "--browser" "--dest" (build-path work "browser-out") "--prefix" "client"
                      "--artifact-index" index "--artifact-cache" shared (build-path work "consumer/rich.rkt")) denied))
  (check-equal? (hash-ref r 'compilations) 6)
  (check-equal? (length (hash-ref r 'interfaces)) 7)
  (check-equal? before (package-digests (path-only index)))
  (set! browsers (list (hasheq 'result r 'expected '("dep\nlib\n1\n2\n9\n88\n#<void>")))))

(call-with-output-file (build-path work "results.json")
  (lambda (out) (write-json (hasheq 'operations operations 'browsers browsers) out) (newline out)))
(printf "MISSING-ARTIFACT-RESULTS ~a\n" (build-path work "results.json"))

