#lang racket

(require json rackunit racket/runtime-path
         "../pkgs/webracket-lib/compiler/module-artifact.rkt"
         "../pkgs/webracket-lib/compiler/expansion-artifact.rkt"
         "../pkgs/webracket-lib/compiler/build-modules.rkt")

(define-runtime-path repo "..")
(define driver (build-path repo "pkgs/webracket-lib/compiler/build-modules.rkt"))
(define linker (build-path repo "pkgs/webracket-lib/compiler/link-modules.rkt"))
(define worker (build-path repo "test/module-artifact-worker.rkt"))
(define work (simplify-path (make-temporary-file "build-modules-~a" 'directory (build-path repo "local"))))
(define source (build-path work "source"))
(define collection (build-path work "webracket"))
(define output (build-path work "output"))
(define operations '())
(define latest #f)
(define browser-result #f)
(define original-output "simple-runtime\nmacro-runtime\n6\n7\n40\n9\n10\n#<void>\n")
(define expected original-output)

;; put! : path? string? -> void?
;;   Write controlled fixture inputs, preserving the surrounding project.
(define (put! path text)
  (make-directory* (path-only path))
  (display-to-file text path #:exists 'replace))

;; invoke : path-string? list? -> (values integer? string? string?)
;;   Capture fresh-process output instead of treating success status as evidence.
(define (invoke executable args)
  (define out (open-output-string))
  (define err (open-output-string))
  (define status
    (parameterize ([current-directory repo] [current-output-port out] [current-error-port err])
      (apply system*/exit-code executable (map (lambda (x) (if (path? x) (path->string x) x)) args))))
  (values status (get-output-string out) (get-output-string err)))

;; operation! : string? path? list? [list?] -> hash?
;;   Guard dependency trees and retain stage timings for every successful command.
(define (operation! label tool args [denied '()]) ; Default: no additional denied paths.
  (define guard-file (build-path work (string-append label ".denied.rktd")))
  (put! guard-file (format "~s" (map path->string denied)))
  (define start (current-inexact-milliseconds))
  (define-values (status out err)
    (invoke (find-system-path 'exec-file) (append (list "-y" worker tool guard-file) args)))
  (put! (build-path work (string-append label ".log")) (string-append out err))
  (unless (zero? status) (error 'operation! "~a: ~a~a" label out err))
  (check-equal? err "")
  (define result (hash-set* (string->jsexpr out) 'case label 'wallMilliseconds (- (current-inexact-milliseconds) start)))
  (set! operations (append operations (list result)))
  (printf "~a: ~a ms; expand ~a, compile ~a, assemble ~a, link ~a\n"
          label (hash-ref result 'milliseconds) (hash-ref result 'expansions 0)
          (hash-ref result 'compilations 0) (hash-ref result 'assemblies 0) (hash-ref result 'links 1))
  result)

;; args : path? path? [boolean?] -> list?
;;   Give the driver an owned source root and collection without listing edges.
(define (args root dest [browser? #f]) ; Default: Node target.
  (list (if browser? "--browser" "--node") "--dest" dest "--project-root" (path-only root)
        "--prefix" "demo" "--collection" "webracket" collection
        "--alias" "racket/function" "webracket/function" root))

;; build! : string? -> hash?
;;   Rebuild the root in a fresh process, retaining the same private build state.
(define (build! label)
  (set! latest (operation! label driver (args (build-path source "main.rkt") output)))
  latest)

;; check-run! : hash? string? -> void?
;;   Compare every initialization and program result with the expected output.
(define (check-run! result expected)
  (define-values (status out err) (invoke (find-executable-path "node") (list (hash-ref result 'host))))
  (check-equal? status 0 err)
  (check-equal? err "")
  (check-equal? out expected))

;; stage-ids : hash? string? [symbol?] -> list?
;;   Name modules that actually performed a stage, optionally requiring a count.
(define (stage-ids result stage [field #f]) ; Default: include every event in the stage.
  (sort (for/list ([e (in-list (hash-ref result 'events))]
                  #:when (and (equal? (hash-ref e 'stage) stage) (or (not field) (positive? (hash-ref e field 0)))))
          (hash-ref e 'module)) string<?))

;; runtime-snapshot : hash? -> hash?
;;   Record Wasm bytes and timestamps, not generated names or paths.
(define (runtime-snapshot result)
  (for/hasheq ([path (in-list (cons (hash-ref result 'core) (hash-ref result 'interfaces)))])
    (define d (read-module-interface path))
    (define binary (artifact-binary-path path d))
    (values (hash-ref d 'id) (list (artifact-file-digest binary) (file-or-directory-modify-seconds binary)))))

;; changed : hash? hash? -> list?
;;   List changed artifacts and verify every other artifact stayed untouched.
(define (changed before after)
  (sort (for/list ([(id v) (in-hash after)] #:unless (equal? v (hash-ref before id #f))) (symbol->string id)) string<?))

(define seed-text "#lang racket/base\n(provide base)\n(define base 6)\n")
(define helper-text "#lang racket/base\n(require \"seed.rkt\")\n(provide literal)\n(displayln \"helper-phase\")\n(define literal (+ base 1))\n")
(define simple-text "#lang webracket/base\n(provide twice answer)\n(js-log \"simple-runtime\")\n(define answer 40)\n(define (private-double x) (+ x x))\n(define-syntax-rule (twice x) (private-double x))\n")
(define macro-text "#lang webracket/base\n(require (for-syntax racket/base \"helper.rkt\"))\n(provide seven)\n(js-log \"macro-runtime\")\n(begin-for-syntax (displayln \"macro-phase\") (define constant literal))\n(define-syntax (seven stx) (datum->syntax stx constant))\n")
(define reexport-text "#lang webracket/base\n(require (for-syntax racket/base) (rename-in \"simple.rkt\" [twice again]))\n(provide again alias-answer)\n(define-syntax alias-answer (make-rename-transformer #'answer))\n")
(define main-text "#lang webracket/base\n(require \"reexport.rkt\" \"macro.rkt\" (only-in racket/function thunk thunk* identity))\n(js-log (let ([private-double (lambda (x) 999)]) (again 3)))\n(js-log (seven))\n(js-log alias-answer)\n(js-log ((thunk (identity 9))))\n(js-log ((thunk* 10) 1 2))\n")
(for ([name '("seed" "helper" "simple" "macro" "reexport" "main")]
      [text (list seed-text helper-text simple-text macro-text reexport-text main-text)])
  (put! (build-path source (string-append name ".rkt")) text))
(put! (build-path collection "function.rkt") (file->string (build-path repo "pkgs/webracket/function.rkt")))

(test-case "root discovers runtime providers, macro exports, and transitive phase dependencies"
  (define r (build! "cold"))
  (check-equal? (hash-ref r 'expansions) 7)
  (check-equal? (stage-ids r "compile" 'compilations)
                '("demo/macro" "demo/main" "demo/reexport" "demo/simple" "webracket/function"))
  (check-equal? (hash-ref r 'links) 1)
  (define index (read-build-index (hash-ref r 'artifactIndex)))
  (for ([id '(demo/seed demo/helper)])
    (check-false (hash-has-key? (hash-ref (hash-ref index 'modules) id) 'runtime)))
  (check-run! r expected))

(test-case "no-op and unreachable edits do no expansion, compilation, assembly, or linking"
  (define before (runtime-snapshot latest))
  (define index-time (file-or-directory-modify-seconds (hash-ref latest 'artifactIndex)))
  (define host (hash-ref latest 'host))
  (define host-time (file-or-directory-modify-seconds host))
  (put! (build-path source "unused.rkt") "#lang racket/base\n(error 'unreachable)\n")
  (define r (build! "warm"))
  (for ([field '(expansions compilerInvocations compilations assemblies links)]) (check-equal? (hash-ref r field) 0))
  (check-equal? (runtime-snapshot r) before)
  (check-equal? (hash-ref r 'host) host)
  (check-equal? (file-or-directory-modify-seconds host) host-time)
  (check-equal? (file-or-directory-modify-seconds (hash-ref r 'artifactIndex)) index-time)
  (check-run! r expected))

(test-case "runtime edit rebuilds just its module and relinks without consumer expansion"
  (define before (runtime-snapshot latest))
  (set! simple-text (string-replace simple-text "(+ x x)" "(* x x)"))
  (put! (build-path source "simple.rkt") simple-text)
  (define r (build! "runtime-edit"))
  (check-equal? (stage-ids r "expand") '("demo/simple"))
  (check-equal? (stage-ids r "compile" 'compilations) '("demo/simple"))
  (check-equal? (changed before (runtime-snapshot r)) '("demo/simple"))
  (check-equal? (hash-ref r 'links) 1)
  (set! expected (string-replace expected "\n6\n" "\n9\n"))
  (check-run! r expected))

(test-case "macro edits re-expand dependent modules and retain unchanged runtime Wasm"
  (define before (runtime-snapshot latest))
  (set! simple-text (string-replace simple-text "(twice x) (private-double x)" "(twice x) (+ (private-double x) 1)"))
  (put! (build-path source "simple.rkt") simple-text)
  (define r (build! "macro-edit"))
  (check-equal? (stage-ids r "expand") '("demo/main" "demo/reexport" "demo/simple"))
  (check-equal? (stage-ids r "compile" 'compilations) '("demo/main"))
  (check-equal? (changed before (runtime-snapshot r)) '("demo/main"))
  (set! expected (string-replace expected "\n9\n7\n" "\n10\n7\n"))
  (check-run! r expected))

(test-case "transitive for-syntax implementation changes invalidate expanded code"
  (define before (runtime-snapshot latest))
  (put! (build-path source "seed.rkt") (string-replace seed-text "base 6" "base 7"))
  (define r (build! "phase-edit"))
  (check-equal? (stage-ids r "expand") '("demo/macro" "demo/main" "demo/seed"))
  (check-not-false (member "demo/helper" (stage-ids r "refresh")))
  (check-equal? (stage-ids r "compile" 'compilations) '("demo/main"))
  (check-equal? (changed before (runtime-snapshot r)) '("demo/main"))
  (set! expected (string-replace expected "\n7\n" "\n8\n"))
  (check-run! r expected))

(test-case "source locations can invalidate expansion without changing generated Wasm"
  (set! simple-text (string-replace simple-text "(* x x)" "(+ (* x x) 0)"))
  (put! (build-path source "simple.rkt") simple-text)
  (define r (build! "locations"))
  (check-equal? (stage-ids r "expand") '("demo/main" "demo/reexport" "demo/simple"))
  (check-equal? (stage-ids r "compile" 'compilations) '("demo/simple"))
  (check-run! r expected))

;; sdk-index! : path-string? path? -> path?
;;   Reuse just the SDK, without granting source ownership or unrelated modules.
(define (sdk-index! package destination)
  (make-directory* destination)
  (define d (call-with-input-file package read))
  (copy-directory/files (build-path (path-only package) "artifacts") (build-path destination "artifacts"))
  (define index (build-path destination "artifact-index.rktd"))
  (put! index (format "~s" (hash-set d 'modules (hasheq 'module-protocol (hash-ref (hash-ref d 'modules) 'module-protocol)))))
  index)
(define sdk #f)
(test-case "both discovery repros, including an import introduced by a running transformer"
  (set! sdk (sdk-index! (hash-ref latest 'artifactIndex) (build-path work "sdk")))
  (define dir (build-path work "repro"))
  (put! (build-path dir "helper.rkt") "#lang racket/base\n(provide n)\n(define n 7)\n")
  (put! (build-path dir "macro.rkt") "#lang racket/base\n(require (for-syntax racket/base \"helper.rkt\"))\n(provide value)\n(define-syntax (value stx) (datum->syntax stx n))\n")
  (put! (build-path dir "extra.rkt") "#lang racket/base\n(provide extra)\n(define extra 9)\n")
  (put! (build-path dir "introducer.rkt") "#lang racket/base\n(provide import-extra)\n(define-syntax-rule (import-extra name) (require (only-in \"extra.rkt\" [extra name])))\n")
  (put! (build-path dir "main.rkt") "#lang webracket/base\n(require (for-syntax racket/base) \"macro.rkt\" \"introducer.rkt\")\n(begin-for-syntax (displayln \"before-import\"))\n(import-extra extra)\n(js-log (value))\n(js-log extra)\n")
  ;; Confirm that the old closed-catalog API cannot discover the missing helper.
  (check-exn #rx"local dependency has no published interface.*helper.rkt"
             (lambda () (compile-expansion-artifact (build-path dir "macro.rkt") 'repro/macro
                                                    (build-path work "closed") '() (hasheq) (hasheq))))
  (define r (operation! "discovery" driver
                       (list "--dest" (build-path work "repro-out") "--prefix" "repro" "--artifact-index" sdk (build-path dir "main.rkt"))))
  (check-equal? (hash-ref r 'expansions) 5)
  (check-false (member "repro/helper" (stage-ids r "compile")))
  (define root-event (findf (lambda (e) (and (equal? (hash-ref e 'stage) "expand") (equal? (hash-ref e 'module) "repro/main"))) (hash-ref r 'events)))
  (check-equal? (hash-ref root-event 'expansionOutput) "before-import\n")
  (check-run! r "7\n9\n#<void>\n")
  (define entries (hash-ref (read-build-index (hash-ref r 'artifactIndex)) 'modules))
  (define closed-inputs (for/list ([(id e) (in-hash entries)] #:when (memq id '(repro/helper repro/macro repro/introducer))) (hash-ref e 'expansion)))
  ;; The second repro has its ordinary imports; only the macro-introduced import is absent.
  (check-exn #rx"local dependency has no published interface.*extra.rkt"
             (lambda () (compile-expansion-artifact (build-path dir "main.rkt") 'repro/main
                                                    (build-path work "closed-main") closed-inputs (hasheq) (hasheq)))))

(test-case "diamond dependencies initialize once; runtime-only imports preserve effects"
  (define dir (build-path work "diamond"))
  (put! (build-path dir "shared.rkt") "#lang webracket/base\n(provide value)\n(js-log \"shared-init\")\n(define value 12)\n")
  (put! (build-path dir "left.rkt") "#lang webracket/base\n(require \"shared.rkt\")\n(provide left)\n(define left value)\n")
  (put! (build-path dir "right.rkt") "#lang webracket/base\n(require \"shared.rkt\")\n(provide right)\n(define right value)\n")
  (put! (build-path dir "effect.rkt") "#lang webracket/base\n(js-log \"effect-init\")\n")
  (put! (build-path dir "main.rkt") "#lang webracket/base\n(require \"left.rkt\" \"right.rkt\" \"effect.rkt\")\n(js-log (+ left right))\n")
  (define r (operation! "diamond" driver (list "--dest" (build-path work "diamond-out") "--prefix" "diamond" "--artifact-index" sdk (build-path dir "main.rkt"))))
  (check-equal? (hash-ref r 'expansions) 5)
  (check-equal? (length (filter (lambda (id) (equal? id "diamond/shared")) (stage-ids r "compile"))) 1)
  (check-run! r "shared-init\neffect-init\n24\n#<void>\n"))

(test-case "added and removed imports update initialization without building removed modules"
  (define dir (build-path work "diamond"))
  (define dest (build-path work "diamond-out"))
  (define (run label)
    (operation! label driver (list "--dest" dest "--prefix" "diamond" "--artifact-index" sdk (build-path dir "main.rkt"))))
  (put! (build-path dir "effect.rkt") "#lang racket/base\n(error 'unreachable-effect)\n")
  (put! (build-path dir "main.rkt") "#lang webracket/base\n(require \"left.rkt\" \"right.rkt\")\n(js-log (+ left right))\n")
  (define removed (run "removed-import"))
  (check-equal? (stage-ids removed "expand") '("diamond/main"))
  (check-equal? (stage-ids removed "compile" 'compilations) '("diamond/main"))
  (check-run! removed "shared-init\n24\n#<void>\n")
  (put! (build-path dir "new-effect.rkt") "#lang webracket/base\n(js-log \"added-init\")\n")
  (put! (build-path dir "main.rkt") "#lang webracket/base\n(require \"left.rkt\" \"right.rkt\" \"new-effect.rkt\")\n(js-log (+ left right))\n")
  (define added (run "added-import"))
  (check-equal? (stage-ids added "expand") '("diamond/main" "diamond/new-effect"))
  (check-equal? (stage-ids added "compile" 'compilations) '("diamond/main" "diamond/new-effect"))
  (check-run! added "shared-init\nadded-init\n24\n#<void>\n"))

(test-case "alias remapping invalidates resolution and ignores the removed dependency"
  (define dir (build-path work "aliases"))
  (define dest (build-path work "alias-out"))
  (define (run label target)
    (operation! label driver (list "--dest" dest "--prefix" "alias" "--artifact-index" sdk
                                   "--alias" "choice/value" target (build-path dir "main.rkt"))))
  (put! (build-path dir "left.rkt") "#lang racket/base\n(provide n)\n(define n 1)\n")
  (put! (build-path dir "right.rkt") "#lang racket/base\n(provide n)\n(define n 2)\n")
  (put! (build-path dir "main.rkt") "#lang webracket/base\n(require choice/value)\n(js-log n)\n")
  (check-run! (run "alias-left" "alias/left") "1\n#<void>\n")
  (put! (build-path dir "left.rkt") "#lang racket/base\n(unknown-binding)\n")
  (define remapped (run "alias-right" "alias/right"))
  (check-equal? (stage-ids remapped "expand") '("alias/main" "alias/right"))
  (check-run! remapped "2\n#<void>\n")
  (define warm (run "alias-warm" "alias/right"))
  (check-equal? (hash-ref warm 'expansions) 0)
  (check-equal? (hash-ref warm 'links) 0))

(test-case "a failed build preserves the published index, host, and last successful state"
  (define index (hash-ref latest 'artifactIndex))
  (define state (build-path output ".build-cache/state.rktd"))
  (define before (map artifact-file-digest (list index state (hash-ref latest 'host) (build-path output "build.json"))))
  (put! (build-path source "main.rkt") (string-append main-text "(unknown-binding)\n"))
  (check-exn #rx"unknown-binding" (lambda () (build! "failed")))
  (check-equal? (map artifact-file-digest (list index state (hash-ref latest 'host) (build-path output "build.json"))) before)
  (check-run! latest expected)
  (put! (build-path source "main.rkt") main-text)
  (define r (build! "recovered"))
  (for ([field '(expansions compilerInvocations compilations assemblies links)]) (check-equal? (hash-ref r field) 0)))

;; package! : path-string? path? -> path?
;;   Relocate published files only, omitting the producer's root and all caches.
(define (package! from to)
  (make-directory* to)
  (copy-directory/files (build-path (path-only from) "artifacts") (build-path to "artifacts"))
  (define d (call-with-input-file from read))
  (define path (build-path to "artifact-index.rktd"))
  (put! path (format "~s" (hash-set d 'modules (hash-remove (hash-ref d 'modules) 'demo/main))))
  path)

(define consumer #f)
(define package #f)
(define source-free #f)
(define source-free-link #f)
(test-case "compile from a relocated index with producer sources, caches, and dependency Wasm unavailable"
  (set! package (package! (hash-ref latest 'artifactIndex) (build-path work "relocated")))
  (set! consumer (build-path work "consumer/main.rkt"))
  (put! consumer main-text)
  (define wasm (for/list ([path (in-directory (path-only package))] #:when (equal? (path-get-extension path) #".wasm")) path))
  (for ([path (in-list wasm)]) (rename-file-or-directory path (path-add-extension path #".unavailable")))
  (rename-file-or-directory source (build-path work "source-unavailable"))
  (rename-file-or-directory collection (build-path work "collection-unavailable"))
  (set! source-free
        (operation! "source-free" driver
                    (list "--compile-only" "--dest" (build-path work "consumer-out") "--prefix" "demo" "--artifact-index" package consumer)
                    (append (list source collection output (build-path work "source-unavailable") (build-path work "collection-unavailable")) wasm)))
  (check-equal? (hash-ref source-free 'expansions) 1)
  (check-equal? (hash-ref source-free 'compilations) 1)
  (check-equal? (hash-ref source-free 'links) 0)
  (for ([path (in-list wasm)]) (rename-file-or-directory (path-add-extension path #".unavailable") path)))

(test-case "linking uses only runtime interfaces and binaries, with all expansion artifacts denied"
  (define destination (build-path work "link-inputs"))
  (define paths
    (for/list ([path (in-list (cons (hash-ref source-free 'core) (hash-ref source-free 'interfaces)))] [n (in-naturals)])
      (define directory (build-path destination (number->string n)))
      (make-directory* directory)
      (define d (read-module-interface path))
      (define target (build-path directory (file-name-from-path path)))
      (copy-file path target)
      (copy-file (artifact-binary-path path d) (build-path directory (hash-ref d 'wasm)))
      target))
  (set! source-free-link
        (operation! "source-free-link" linker
                    (append (list "--runtime" (car paths) "--root" "demo/main" "--dest" (build-path work "source-free-link")) (cdr paths))
                    (list output source collection (path-only consumer) (build-path work "consumer-out") (path-only package)
                          (build-path work "source-unavailable") (build-path work "collection-unavailable"))))
  (for ([field '(sourceExtractions compilations assemblies)]) (check-equal? (hash-ref source-free-link field) 0))
  (check-run! source-free-link expected))

(test-case "browser driver composes the same graph and supports a no-op rebuild"
  (rename-file-or-directory (build-path work "source-unavailable") source)
  (rename-file-or-directory (build-path work "collection-unavailable") collection)
  (set! browser-result (operation! "browser" driver (args (build-path source "main.rkt") (build-path work "browser") #t)))
  (define r (operation! "browser-warm" driver (args (build-path source "main.rkt") (build-path work "browser") #t)))
  (for ([field '(expansions compilerInvocations compilations assemblies links)]) (check-equal? (hash-ref r field) 0))
  (check-equal? (hash-ref r 'host) (hash-ref browser-result 'host)))

(test-case "published runtime updates reuse consumers; macro updates invalidate expansion"
  (define old-snapshot (runtime-snapshot source-free))
  (set! simple-text (string-replace simple-text "answer 40" "answer 41"))
  (put! (build-path source "simple.rkt") simple-text)
  (build! "publisher-runtime-update")
  (define runtime-package (package! (hash-ref latest 'artifactIndex) (build-path work "runtime-package")))
  (define (consume label index)
    (operation! label driver
                (list "--dest" (build-path work "consumer-out") "--prefix" "demo" "--artifact-index" index consumer)
                (list source collection output (path-only package))))
  (define r (consume "published-runtime-update" runtime-package))
  (check-equal? (hash-ref r 'expansions) 0)
  (check-equal? (hash-ref r 'compilerInvocations) 0)
  (check-equal? (hash-ref r 'links) 1)
  (check-equal? (hash-ref (runtime-snapshot r) 'demo/main) (hash-ref old-snapshot 'demo/main))
  (define runtime-output (string-replace expected "\n40\n" "\n41\n"))
  (check-run! r runtime-output)
  (set! simple-text (string-replace simple-text "(private-double x) 1" "(private-double x) 2"))
  (put! (build-path source "simple.rkt") simple-text)
  (build! "publisher-macro-update")
  (define macro-package (package! (hash-ref latest 'artifactIndex) (build-path work "macro-package")))
  (define m (consume "published-macro-update" macro-package))
  (check-equal? (stage-ids m "expand") '("demo/main"))
  (check-equal? (stage-ids m "compile" 'compilations) '("demo/main"))
  (define macro-output (string-replace runtime-output "macro-runtime\n10\n" "macro-runtime\n11\n"))
  (check-run! m macro-output)
  (define unrelated
    (operation! "unrelated-catalog" driver
                (list "--dest" (build-path work "consumer-out") "--prefix" "demo"
                      "--artifact-index" macro-package "--artifact-index" (build-path work "repro-out/artifact-index.rktd") consumer)
                (list source collection output (build-path work "repro"))))
  (for ([field '(expansions compilerInvocations compilations assemblies links)]) (check-equal? (hash-ref unrelated field) 0))
  (check-run! unrelated macro-output))

(test-case "stale published expansion graphs fail without falling back to producer sources"
  (define old-index (call-with-input-file (hash-ref latest 'artifactIndex) read))
  (put! (build-path source "seed.rkt") (string-replace seed-text "base 6" "base 9"))
  (build! "publisher-phase-update")
  (define mixed (package! (hash-ref latest 'artifactIndex) (build-path work "mixed-package")))
  (define index (call-with-input-file mixed read))
  (put! mixed
        (format "~s" (hash-set index 'modules
                              (hash-set (hash-ref index 'modules) 'demo/macro
                                        (hash-ref (hash-ref old-index 'modules) 'demo/macro)))))
  (check-exn #rx"stale published expansion; rebuild package containing demo/macro"
             (lambda ()
               (operation! "stale-package" driver
                           (list "--compile-only" "--dest" (build-path work "stale-consumer") "--prefix" "demo" "--artifact-index" mixed consumer)
                           (list source collection output)))))

(test-case "dependency cycles report a module and phase task chain"
  (define dir (build-path work "cycle"))
  (put! (build-path dir "a.rkt") "#lang racket/base\n(require \"b.rkt\")\n")
  (put! (build-path dir "b.rkt") "#lang racket/base\n(require \"a.rkt\")\n")
  (check-exn #rx"dependency cycle:.*expansion cycle/a.*expansion cycle/b.*expansion cycle/a"
             (lambda ()
               (operation! "cycle" driver (list "--dest" (build-path work "cycle-out") "--prefix" "cycle" "--artifact-index" sdk (build-path dir "a.rkt"))))))

(call-with-output-file (build-path work "results.json")
  (lambda (out) (write-json (hasheq 'operations operations 'browser browser-result
                                   'expectedBrowser (string-split (string-trim expected) "\n")) out) (newline out)))
(printf "BUILD-MODULE-RESULTS ~a\n" (build-path work "results.json"))
