#lang racket

(require json rackunit racket/runtime-path
         "../pkgs/webracket-lib/compiler/module-artifact.rkt"
         "../pkgs/webracket-lib/compiler/expansion-artifact.rkt"
         "../pkgs/webracket-lib/compiler/build-modules.rkt")

(define-runtime-path repo "..")
(define driver (build-path repo "pkgs/webracket-lib/compiler/build-modules.rkt"))
(define linker (build-path repo "pkgs/webracket-lib/compiler/link-modules.rkt"))
(define worker (build-path repo "test/module-artifact-worker.rkt"))
(define work (simplify-path (make-temporary-file "submodule-artifacts-~a" 'directory (build-path repo "local"))))
(define operations '())
(define browsers '())
(define sdk #f)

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
  (unless (zero? status) (error 'submodule-test "~a: ~a~a" label out err))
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

(test-case "complete identities distinguish files, nesting, Unicode, and punctuation"
  (for ([children '(() (child) (child grandchild) (|a/b|) (|a.b|) (|#|) (||) (λ))])
    (define id (module-id 'demo/lib children))
    (check-true (module-id-valid? id))
    (check-eq? (module-id-file id) 'demo/lib)
    (check-equal? (module-id-submodules id) children))
  (check-not-eq? (module-id 'demo/lib '(child)) 'demo/lib/child)
  (check-not-eq? (module-id 'demo/lib '(a b)) (module-id 'demo/lib '(|a.b|)))
  (for ([bad '(../bad demo#zz demo#6A demo##00 providers)]) (check-false (module-id-valid? bad))))

(define repro-dir (build-path work "repro"))
(define ordinary (build-path repro-dir "ordinary.rkt"))
(define star (build-path repro-dir "star.rkt"))
(define plus (build-path repro-dir "plus.rkt"))
(put! ordinary "#lang racket/base\n(module helpers racket/base\n  (provide answer) (define answer 42) (displayln \"helper\"))\n(displayln \"parent\")\n")
(put! star "#lang racket/base\n(define state (box 10))\n(displayln \"parent\")\n(module* child #f\n  (provide bump) (displayln \"child\")\n  (define (bump) (set-box! state (add1 (unbox state))) (unbox state)))\n")
(put! plus "#lang racket/base\n(define answer 42)\n(displayln \"parent\")\n(module+ main (displayln answer))\n(module+ main (displayln \"second-main-fragment\"))\n(module+ test (displayln \"test-only\"))\n")

(test-case "ordinary submodule repro initializes only the selected child"
  (define r (build! "ordinary" ordinary (build-path work "ordinary-out") '(helpers)))
  (check-equal? (hash-ref r 'expansions) 1)
  (check-equal? (stage-ids r "compile") (list (symbol->string (module-id 'demo/ordinary '(helpers)))))
  (check-run! r "helper\n")
  (define d (call-with-input-file (hash-ref r 'artifactIndex) read))
  (define dest (build-path work "sdk"))
  (make-directory* dest)
  (copy-directory/files (build-path (path-only (hash-ref r 'artifactIndex)) "artifacts") (build-path dest "artifacts"))
  (set! sdk (build-path dest "artifact-index.rktd"))
  (put! sdk (format "~s" (hash-set d 'modules (hasheq 'module-protocol (hash-ref (hash-ref d 'modules) 'module-protocol))))))

(test-case "module* repro shares the parent's private cell and instantiates once"
  (define main (build-path repro-dir "star-main.rkt"))
  (put! main "#lang racket/base\n(require (submod \"star.rkt\" child) (rename-in (submod \"star.rkt\" child) [bump again]))\n(displayln (bump))\n(displayln (again))\n")
  (define r (build! "star" main (build-path work "star-out")))
  (check-run! r "parent\nchild\n11\n12\n")
  (define entries (hash-ref (read-build-index (hash-ref r 'artifactIndex)) 'modules))
  (define parent (read-module-interface (hash-ref (hash-ref entries 'demo/star) 'runtime)))
  (check-equal? (length (hash-ref parent 'hidden-exports)) 1))

(test-case "module+ repro merges fragments and keeps unselected entry bodies dormant"
  (check-run! (build! "plus-root" plus (build-path work "plus-out")) "parent\n")
  (check-run! (build! "plus-main" plus (build-path work "plus-out") '(main)) "parent\n42\nsecond-main-fragment\n")
  (check-run! (build! "plus-test" plus (build-path work "plus-out") '(test)) "parent\ntest-only\n"))

(test-case "same-file ordinary and explicit-language module* imports do not create containment cycles"
  (define source (build-path work "relative/lib.rkt"))
  (put! source "#lang racket/base\n(module values racket/base (provide n) (define n 20) (displayln \"values\"))\n(require (submod \".\" values))\n(provide n) (displayln n)\n(module* later racket/base (require (submod \"..\")) (displayln (+ n 1)))\n")
  (check-run! (build! "relative" source (build-path work "relative-out") '(later)) "values\n20\n21\n"))

(define source (build-path work "source"))
(define output (build-path work "output"))
(define lib (build-path source "lib.rkt"))
(define main (build-path source "main.rkt"))
(define lib-text
  "#lang racket/base\n(provide read-state)\n(define state (box 10))\n(define (read-state) (unbox state))\n(define (private-double x) (+ x x))\n(displayln \"parent\")\n(module numbers racket/base\n (provide n) (define n 30)\n (module leaf racket/base (provide leaf) (define leaf 40)))\n(module phase racket/base (provide n) (define n 7))\n(module* child #f\n (require (for-syntax racket/base (submod \"..\" phase)))\n (provide bump twice seven) (displayln \"child\")\n (define (bump) (set-box! state (add1 (unbox state))) (unbox state))\n (define-syntax-rule (twice x) (private-double x))\n (define-syntax (seven stx) (datum->syntax stx n)))\n(module+ test (displayln \"unused-test\"))\n")
(define main-text
  "#lang racket/base\n(require \"lib.rkt\" (submod \"lib.rkt\" child) (submod \"lib.rkt\" numbers) (submod \"lib.rkt\" numbers leaf))\n(displayln n) (displayln leaf)\n(displayln (let ([private-double (lambda (x) 999)]) (twice 3)))\n(displayln (seven))\n(displayln (bump)) (displayln (read-state))\n")
(put! lib lib-text)
(put! main main-text)
(define latest #f)
(define expected "parent\nchild\n30\n40\n6\n7\n11\n11\n")

;; rebuild! : string? -> hash?
;;   Update the same graph and check its actual runtime result.
(define (rebuild! label)
  (set! latest (build! label main output))
  (check-run! latest expected)
  latest)

(test-case "nested module identities, inherited hygienic macros, and phase helpers compose"
  (define r (rebuild! "cold"))
  (check-equal? (hash-ref r 'expansions) 2)
  (define entries (hash-ref (read-build-index (hash-ref r 'artifactIndex)) 'modules))
  (for ([child '(phase test)])
    (check-false (hash-has-key? (hash-ref entries (module-id 'demo/lib (list child))) 'runtime))))

(test-case "no-op does no expansion, backend work, or linking and preserves bytes and mtimes"
  (define before (snapshot latest))
  (define r (rebuild! "warm"))
  (for ([field '(expansions compilerInvocations compilations assemblies links)]) (check-equal? (hash-ref r field) 0))
  (check-equal? (snapshot r) before))

(test-case "child implementation edit expands its file once and emits only the child Wasm"
  (define before (snapshot latest))
  ;; Keep later macro source positions unchanged in this runtime-only edit.
  (set! lib-text (string-replace lib-text "(add1 (unbox state))" "(sub1 (unbox state))"))
  (put! lib lib-text)
  (set! expected (string-replace expected "11\n11\n" "9\n9\n"))
  (define r (rebuild! "child-runtime-edit"))
  (check-equal? (stage-ids r "expand") '("demo/lib"))
  (define child (symbol->string (module-id 'demo/lib '(child))))
  (check-equal? (stage-ids r "compile" 'compilations) (list child))
  (check-equal? (changed before (snapshot r)) (list child)))

(test-case "parent private implementation changes rebuild only the parent"
  (define before (snapshot latest))
  (set! lib-text (string-replace lib-text "(+ x x)" "(* x x)"))
  (put! lib lib-text)
  (set! expected (string-replace expected "40\n6\n" "40\n9\n"))
  (define r (rebuild! "parent-runtime-edit"))
  (check-equal? (stage-ids r "expand") '("demo/lib"))
  (check-equal? (stage-ids r "compile" 'compilations) '("demo/lib"))
  (check-equal? (changed before (snapshot r)) '("demo/lib")))

(test-case "submodule macro edits re-expand consumers but retain unchanged library Wasm"
  (define before (snapshot latest))
  (set! lib-text (string-replace lib-text "(twice x) (private-double x)" "(twice x) (+ (private-double x) 1)"))
  (put! lib lib-text)
  (set! expected (string-replace expected "40\n9\n" "40\n10\n"))
  (define r (rebuild! "macro-edit"))
  (check-equal? (stage-ids r "expand") '("demo/lib" "demo/main"))
  (check-equal? (stage-ids r "compile" 'compilations) '("demo/main"))
  (check-equal? (changed before (snapshot r)) '("demo/main")))

(test-case "for-syntax submodule implementation changes invalidate generated consumer code"
  (define before (snapshot latest))
  (set! lib-text (string-replace lib-text "(define n 7)" "(define n 8)"))
  (put! lib lib-text)
  (set! expected (string-replace expected "10\n7\n" "10\n8\n"))
  (define r (rebuild! "phase-edit"))
  (check-equal? (stage-ids r "expand") '("demo/lib" "demo/main"))
  (check-equal? (changed before (snapshot r)) '("demo/main")))

(test-case "unused module+ test edits do not emit or relink application Wasm"
  (define before (snapshot latest))
  (set! lib-text (string-replace lib-text "unused-test" "changed-test"))
  (put! lib lib-text)
  (define r (rebuild! "unused-test-edit"))
  (check-equal? (stage-ids r "expand") '("demo/lib"))
  (for ([field '(compilations assemblies links)]) (check-equal? (hash-ref r field) 0))
  (check-equal? (snapshot r) before))

(test-case "adding and removing an unused child updates the family without application emission"
  (define before (snapshot latest))
  (put! lib (string-append lib-text "(module extra racket/base (provide v) (define v 1))\n"))
  (define added (rebuild! "add-child"))
  (check-true (hash-has-key? (hash-ref (read-build-index (hash-ref added 'artifactIndex)) 'modules) (module-id 'demo/lib '(extra))))
  (check-equal? (changed before (snapshot added)) '())
  (put! lib lib-text)
  (define removed (rebuild! "remove-child"))
  (check-false (hash-has-key? (hash-ref (read-build-index (hash-ref removed 'artifactIndex)) 'modules) (module-id 'demo/lib '(extra))))
  (check-equal? (changed before (snapshot removed)) '()))

(test-case "renaming an imported child reports the missing identity and preserves the last good build"
  (define files (list (hash-ref latest 'artifactIndex) (hash-ref latest 'host) (build-path output "build.json") (build-path output ".build-cache/state.rktd")))
  (define before (map artifact-file-digest files))
  (put! lib (string-replace lib-text "module* child" "module* renamed"))
  (check-exn #rx"no requested submodule|unknown module" (lambda () (build! "missing-child" main output)))
  (check-equal? (map artifact-file-digest files) before)
  (check-run! latest expected)
  (put! lib lib-text)
  (define r (rebuild! "recovered"))
  (for ([field '(expansions compilerInvocations compilations assemblies links)]) (check-equal? (hash-ref r field) 0)))

(test-case "collection submodule aliases and renamed value and macro re-exports retain canonical cells"
  (define bridge (build-path source "bridge.rkt"))
  (define client (build-path source "alias-main.rkt"))
  (put! bridge "#lang racket/base\n(require (rename-in (submod fixture/lib numbers) [n renamed]) (submod fixture/lib child))\n(provide renamed twice seven bump)\n")
  (put! client "#lang racket/base\n(require \"bridge.rkt\" (rename-in (submod \"lib.rkt\" child) [bump again]))\n(displayln renamed) (displayln (twice 3)) (displayln (seven))\n(displayln (bump)) (displayln (again))\n")
  (define r (operation! "aliases" driver
                        (list "--dest" (build-path work "aliases-out") "--prefix" "demo" "--artifact-index" sdk
                              "--alias" "fixture/lib" "demo/lib" client)))
  (check-run! r "parent\nchild\n30\n10\n8\n9\n8\n")
  (define entries (hash-ref (read-build-index (hash-ref r 'artifactIndex)) 'modules))
  (define d (read-module-interface (hash-ref (hash-ref entries 'demo/bridge) 'runtime)))
  (check-equal? (assoc 'renamed (hash-ref d 'exports)) (list 'renamed (module-id 'demo/lib '(numbers)) 'n)))

(test-case "nested entry selection and the manual compiler and linker use the same identity"
  (define nested (build! "nested-entry" lib (build-path work "nested-out") '(numbers leaf)))
  (check-run! nested "")
  (check-equal? (stage-ids nested "compile") (list (symbol->string (module-id 'demo/lib '(numbers leaf)))))
  (define index (read-build-index sdk))
  (define protocol (hash-ref (hash-ref (hash-ref index 'modules) 'module-protocol) 'runtime))
  (define compiled
    (operation! "manual-nested" (build-path repo "pkgs/webracket-lib/compiler/compile-module.rkt")
                (list "--expansion" "--runtime" (hash-ref index 'core) "--interface" protocol
                      "--module-id" "demo/lib" "--submodule" "numbers" "--submodule" "leaf"
                      "--dest" (build-path work "manual-out") "compile" lib)))
  (define linked (operation! "manual-link" linker
                             (list "--runtime" (hash-ref index 'core) "--root" "demo/lib"
                                   "--submodule" "numbers" "--submodule" "leaf"
                                   "--dest" (build-path work "manual-link") protocol (hash-ref compiled 'interface))))
  (check-run! linked ""))

(define source-free #f)
(define relocated (build-path work "relocated"))
(define consumer (build-path work "consumer/main.rkt"))
(test-case "relocated expansion families compile without dependency sources, caches, or Wasm"
  (define index-file (hash-ref latest 'artifactIndex))
  (make-directory* relocated)
  (copy-directory/files (build-path (path-only index-file) "artifacts") (build-path relocated "artifacts"))
  (define index (call-with-input-file index-file read))
  (define package (build-path relocated "artifact-index.rktd"))
  (put! package (format "~s" (hash-set index 'modules (hash-remove (hash-ref index 'modules) 'demo/main))))
  (put! consumer main-text)
  (define wasm (for/list ([p (in-directory relocated)] #:when (equal? (path-get-extension p) #".wasm")) p))
  (for ([p (in-list wasm)]) (rename-file-or-directory p (path-add-extension p #".unavailable")))
  (rename-file-or-directory source (build-path work "source-unavailable"))
  (set! source-free (operation! "source-free" driver
                               (list "--compile-only" "--dest" (build-path work "consumer-out") "--prefix" "demo" "--artifact-index" package consumer)
                               (append (list source output (build-path work "source-unavailable")) wasm)))
  (check-equal? (hash-ref source-free 'expansions) 1)
  (check-equal? (hash-ref source-free 'compilations) 1)
  (check-equal? (hash-ref source-free 'links) 0)
  (for ([p (in-list wasm)]) (rename-file-or-directory (path-add-extension p #".unavailable") p)))

(test-case "standalone linker needs only runtime interfaces and Wasm, with all source and expansion trees denied"
  (define paths
    (for/list ([p (in-list (cons (hash-ref source-free 'core) (hash-ref source-free 'interfaces)))] [n (in-naturals)])
      (define dir (build-path work "link-inputs" (number->string n)))
      (make-directory* dir)
      (define d (read-module-interface p))
      (define target (build-path dir (file-name-from-path p)))
      (copy-file p target)
      (copy-file (artifact-binary-path p d) (build-path dir (hash-ref d 'wasm)))
      target))
  (define r (operation! "source-free-link" linker
                        (append (list "--runtime" (car paths) "--root" "demo/main" "--dest" (build-path work "source-free-link")) (cdr paths))
                        (list source output relocated (path-only consumer) (build-path work "consumer-out") (build-path work "source-unavailable"))))
  (for ([field '(sourceExtractions compilations assemblies)]) (check-equal? (hash-ref r field) 0))
  (check-run! r expected))

(test-case "browser graph supports macros and repeated module+ main fragments"
  (rename-file-or-directory (build-path work "source-unavailable") source)
  (define graph (build! "browser" main (build-path work "browser-out") '() #t))
  (define entry (build! "browser-plus" plus (build-path work "browser-plus-out") '(main) #t))
  ;; Browser display output arrives as one buffered message, unlike js-log.
  (set! browsers (list (hasheq 'result graph 'expected (list (string-append expected "#<void>")))
                       (hasheq 'result entry 'expected '("parent\n42\nsecond-main-fragment\n#<void>"))))
  (define r (build! "browser-warm" main (build-path work "browser-out") '() #t))
  (for ([field '(expansions compilerInvocations compilations assemblies links)]) (check-equal? (hash-ref r field) 0)))

(call-with-output-file (build-path work "results.json")
  (lambda (out) (write-json (hasheq 'operations operations 'browsers browsers) out) (newline out)))
(printf "SUBMODULE-RESULTS ~a\n" (build-path work "results.json"))
