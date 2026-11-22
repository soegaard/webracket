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
(define work (simplify-path (make-temporary-file "phase-artifacts-~a" 'directory (build-path repo "local"))))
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
  (unless (zero? status) (error 'phase-test "~a: ~a~a" label out err))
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

(test-case "phase identities preserve phase zero and distinguish all code phases"
  (for* ([base (list 'demo/lib (module-id 'demo/lib '(child |a@1|)))] [phase '(-3 -1 0 1 4)])
    (define id (module-phase-id base phase))
    (check-true (module-id-valid? id))
    (check-eq? (module-id-base id) base)
    (check-equal? (module-id-phase id) phase)
    (check-equal? (module-id-submodules id) (module-id-submodules base)))
  (check-eq? (module-phase-id 'demo/lib 0) 'demo/lib)
  (for ([bad '(demo/lib@0 demo/lib@01 demo/lib@+1 demo/lib@1@2 demo/lib@x)])
    (check-false (module-id-valid? bad))))

(test-case "phase fingerprints compose positive, negative, and absorbing label shifts"
  ;; descriptor : symbol? list? -> hash?
  ;;   Supply distinct code hashes at phases zero, one, and two.
  (define (descriptor id requires)
    (hasheq 'id id 'binding-hash "bindings" 'phase-metadata-hash "metadata"
            'phase-code-hashes '((0 "body") (1 "transformer") (2 "higher")) 'requires requires))
  (define catalog (hasheq 'a (descriptor 'a '((1 b))) 'b (descriptor 'b '((-1 c))) 'c (descriptor 'c '())))
  (define edited (hash-set catalog 'c (hash-set (hash-ref catalog 'c) 'phase-code-hashes '((0 "changed") (1 "transformer") (2 "higher")))))
  (check-equal? (phase-use-fingerprint 'a 1 catalog) (phase-use-fingerprint 'a 1 edited))
  (define higher (hash-set catalog 'a (descriptor 'a '((2 b)))))
  (check-not-equal? (phase-use-fingerprint 'a 1 higher) (phase-use-fingerprint 'a 1 (hash-set higher 'c (hash-ref edited 'c))))
  (check-equal? (phase-dependency-key '((#f a)) catalog) (phase-dependency-key '((#f a)) edited))
  (check-not-equal? (phase-dependency-key '((#f c)) catalog)
                    (phase-dependency-key '((#f c)) (hash-set catalog 'c (hash-set (hash-ref catalog 'c) 'binding-hash "new-binding")))))

(define template-source (build-path work "template"))
(define template-main (build-path template-source "main.rkt"))
(define template-value (build-path template-source "value.rkt"))
(define template-helper (build-path template-source "helper.rkt"))
(define template-output (build-path work "template-out"))
(define template-text "#lang racket/base\n(require (for-syntax racket/base \"helper.rkt\"))\n(define-syntax use make-use)\n(displayln (use))\n")
(put! template-value "#lang racket/base\n(provide answer)\n(displayln \"runtime-value\")\n(define (answer) 42)\n")
(put! template-helper "#lang racket/base\n(require (for-template racket/base \"value.rkt\"))\n(provide make-use)\n(define (make-use stx) #'(answer))\n")
(put! template-main template-text)
(define template-result #f)

(test-case "for-template repro preserves hygienic runtime bindings through a transformer helper"
  (define-values (expansion runtime) (native-output template-main))
  (check-equal? expansion "")
  (check-equal? runtime "runtime-value\n42\n")
  (set! template-result (build! "template-cold" template-main template-output))
  (check-run! template-result runtime)
  (check-equal? (stage-ids template-result "compile") '("demo/main" "demo/value"))
  (keep-sdk! template-result))

(test-case "no-op preserves every artifact byte, timestamp, and work counter"
  (define before (snapshot template-result))
  (set! template-result (build! "template-warm" template-main template-output))
  (for ([field '(expansions compilerInvocations compilations assemblies links)]) (check-equal? (hash-ref template-result field) 0))
  (check-equal? (snapshot template-result) before)
  (check-run! template-result "runtime-value\n42\n"))

(test-case "composed plus-one/minus-one import keeps runtime edits out of expansion keys"
  (define before (snapshot template-result))
  (put! template-value (string-replace (file->string template-value) "42" "43"))
  (set! template-result (build! "template-runtime-edit" template-main template-output))
  (check-run! template-result "runtime-value\n43\n")
  (check-equal? (stage-ids template-result "expand") '("demo/value"))
  (check-equal? (stage-ids template-result "compile" 'compilations) '("demo/value"))
  (check-equal? (changed before (snapshot template-result)) '("demo/value")))

(test-case "transformer helper edits re-expand the consumer without emitting helper Wasm"
  (define before (snapshot template-result))
  (put! template-helper (string-replace (file->string template-helper) "#'(answer)" "#'(+ (answer) 1)"))
  (set! template-result (build! "template-transformer-edit" template-main template-output))
  (check-run! template-result "runtime-value\n44\n")
  (check-equal? (stage-ids template-result "expand") '("demo/helper" "demo/main"))
  (check-equal? (changed before (snapshot template-result)) '("demo/main")))

(test-case "unused phase helper still retains its transitive runtime initialization"
  (define main (build-path template-source "unused.rkt"))
  (put! main "#lang racket/base\n(require (for-syntax \"helper.rkt\"))\n(displayln \"unused-helper\")\n")
  (define-values (_expansion runtime) (native-output main))
  (check-equal? runtime "runtime-value\nunused-helper\n")
  (define r (build! "template-unused" main (build-path work "unused-out")))
  (check-run! r runtime)
  (check-equal? (stage-ids r "compile") '("demo/unused" "demo/value")))

(test-case "for-meta plus-two composes with for-template and tracks code executed by expansion"
  (define directory (build-path work "higher"))
  (define value (build-path directory "value.rkt"))
  (define main (build-path directory "main.rkt"))
  (put! value "#lang racket/base\n(provide answer)\n(define (answer) 7)\n")
  (put! (build-path directory "helper.rkt")
        "#lang racket/base\n(require (for-template racket/base \"value.rkt\"))\n(provide make-use)\n(define (make-use stx) #'(answer))\n")
  (put! main "#lang racket/base\n(require (for-syntax racket/base) (for-meta 2 racket/base \"helper.rkt\"))\n(begin-for-syntax (define-syntax use make-use) (define n (use)))\n(define-syntax (m stx) (datum->syntax stx n))\n(displayln (m))\n")
  (define-values (_expansion runtime) (native-output main))
  (check-equal? runtime "7\n")
  (define output (build-path work "higher-out"))
  (define first (build! "higher-cold" main output))
  (check-run! first runtime)
  (check-equal? (stage-ids first "compile") '("demo/main"))
  (put! value (string-replace (file->string value) "7" "8"))
  (define second (build! "higher-edit" main output))
  (check-run! second "8\n")
  (check-equal? (stage-ids second "expand") '("demo/main" "demo/value"))
  (check-equal? (stage-ids second "compile" 'compilations) '("demo/main")))

(define label-source (build-path work "label"))
(define label-main (build-path label-source "main.rkt"))
(define label-value (build-path label-source "labels.rkt"))
(define label-output (build-path work "label-out"))
(put! label-value "#lang racket/base\n(provide tag)\n(define tag 11)\n(displayln \"must-not-run\")\n")
(put! label-main "#lang racket/base\n(require (for-label \"labels.rkt\"))\n(displayln \"label-ok\")\n")
(define label-result #f)

(test-case "for-label repro declares names without runtime code or initialization"
  (define-values (expansion runtime) (native-output label-main))
  (check-equal? expansion "")
  (check-equal? runtime "label-ok\n")
  (set! label-result (build! "label-cold" label-main label-output))
  (check-run! label-result runtime)
  (check-equal? (stage-ids label-result "compile") '("demo/main"))
  (define entry (hash-ref (hash-ref (read-build-index (hash-ref label-result 'artifactIndex)) 'modules) 'demo/labels))
  (check-false (hash-has-key? entry 'runtime)))

(test-case "label-only body edits emit and relink nothing"
  (define before (snapshot label-result))
  (put! label-value (string-replace (file->string label-value) "11" "22"))
  (set! label-result (build! "label-body-edit" label-main label-output))
  (check-run! label-result "label-ok\n")
  (check-equal? (stage-ids label-result "expand") '("demo/labels"))
  (for ([field '(compilerInvocations compilations assemblies links)]) (check-equal? (hash-ref label-result field) 0))
  (check-equal? (snapshot label-result) before))

(test-case "label interface edits invalidate expansion without forcing identical Wasm emission"
  (define before (snapshot label-result))
  (put! label-value (string-replace (file->string label-value) "tag" "renamed"))
  (set! label-result (build! "label-binding-edit" label-main label-output))
  (check-run! label-result "label-ok\n")
  (check-equal? (stage-ids label-result "expand") '("demo/labels" "demo/main"))
  (for ([field '(compilations assemblies links)]) (check-equal? (hash-ref label-result field) 0))
  (check-equal? (snapshot label-result) before))

(define shifted-source (build-path work "shifted"))
(define shifted-main (build-path shifted-source "main.rkt"))
(define shifted-value (build-path shifted-source "value.rkt"))
(define shifted-output (build-path work "shifted-out"))
(put! shifted-value "#lang racket/base\n(require (for-syntax racket/base))\n(provide (for-syntax answer))\n(begin-for-syntax (displayln \"shifted-initialization\") (define answer 42))\n")
(put! shifted-main "#lang racket/base\n(require (for-template \"value.rkt\"))\n(displayln answer)\n")
(define shifted-result #f)

(test-case "shifted export repro compiles the phase-one linklet as runtime code"
  (define-values (expansion runtime) (native-output shifted-main))
  (check-equal? expansion "shifted-initialization\n")
  (check-equal? runtime "shifted-initialization\n42\n")
  (set! shifted-result (build! "shifted-cold" shifted-main shifted-output))
  (check-run! shifted-result runtime)
  (check-equal? (stage-ids shifted-result "compile") '("demo/main" "demo/value@1"))
  (define entry (hash-ref (hash-ref (read-build-index (hash-ref shifted-result 'artifactIndex)) 'modules) 'demo/value@1))
  (define d (read-module-interface (hash-ref entry 'runtime)))
  (check-equal? (hash-ref d 'version) 4)
  (check-equal? (hash-ref d 'code-phase) 1))

(test-case "phase manifests reject mismatched identities before executing or linking code"
  (define entry (hash-ref (hash-ref (read-build-index (hash-ref shifted-result 'artifactIndex)) 'modules) 'demo/value@1))
  (define d (read-expansion-interface (hash-ref entry 'expansion)))
  (define invalid (build-path work "invalid.wre"))
  (for ([bad (list (hash-set d 'code-phase 0) (hash-set d 'module-id 'demo/other)
                   (hash-set d 'code-phases '(0 1 2)))])
    (define body (hash-remove bad 'manifest-hash))
    (put! invalid (format "~s" (hash-set body 'manifest-hash (artifact-digest body))))
    (check-exn #rx"inconsistent phase identity" (lambda () (read-expansion-interface invalid))))
  (define runtime (read-module-interface (hash-ref entry 'runtime)))
  (define wrong (build-path work "invalid.wri"))
  (put! wrong (format "~s" (hash-set runtime 'code-phase 0)))
  (check-exn #rx"inconsistent phase identity" (lambda () (read-module-interface wrong))))

(test-case "shifted runtime-body edit rebuilds only the selected phase artifact"
  (define before (snapshot shifted-result))
  (put! shifted-value (string-replace (file->string shifted-value) "42" "43"))
  (set! shifted-result (build! "shifted-body-edit" shifted-main shifted-output))
  (check-run! shifted-result "shifted-initialization\n43\n")
  (check-equal? (stage-ids shifted-result "expand") '("demo/value"))
  (check-equal? (changed before (snapshot shifted-result)) '("demo/value@1")))

(define multi-source (build-path work "multi"))
(define multi-main (build-path multi-source "main.rkt"))
(define multi-lib (build-path multi-source "lib.rkt"))
(define multi-output (build-path work "multi-out"))
(define multi-text "#lang racket/base\n(require (for-syntax racket/base))\n(provide bump (for-syntax bump))\n(displayln \"phase-zero\")\n(define state (box 10))\n(define (bump) (set-box! state (add1 (unbox state))) (unbox state))\n(begin-for-syntax (displayln \"phase-one\") (define state (box 100))\n (define (bump) (set-box! state (add1 (unbox state))) (unbox state)))\n")
(put! multi-lib multi-text)
(put! (build-path multi-source "bridge.rkt") "#lang racket/base\n(require (for-template \"lib.rkt\"))\n(provide (rename-out [bump higher]))\n")
(define multi-main-text "#lang racket/base\n(require \"lib.rkt\" \"bridge.rkt\" (rename-in \"bridge.rkt\" [higher again]))\n(displayln (bump)) (displayln (higher)) (displayln (again)) (displayln (bump))\n")
(put! multi-main multi-main-text)
(define multi-result #f)

(test-case "phase-zero and phase-one cells are distinct while shifted re-exports share state"
  (define-values (_expansion runtime) (native-output multi-main))
  (check-equal? runtime "phase-zero\nphase-one\n11\n101\n102\n12\n")
  (set! multi-result (build! "multiple-phases" multi-main multi-output))
  (check-run! multi-result runtime)
  (define entries (hash-ref (read-build-index (hash-ref multi-result 'artifactIndex)) 'modules))
  (define bridge (read-module-interface (hash-ref (hash-ref entries 'demo/bridge) 'runtime)))
  (check-equal? (assoc 'higher (hash-ref bridge 'exports)) '(higher demo/lib@1 bump)))

(test-case "changing one code phase retains the other phase's Wasm and public ABI"
  (define before (snapshot multi-result))
  (set! multi-text (string-replace multi-text "(box 100)" "(box 200)"))
  (put! multi-lib multi-text)
  (set! multi-result (build! "multiple-phase-edit" multi-main multi-output))
  (check-run! multi-result "phase-zero\nphase-one\n11\n201\n202\n12\n")
  (check-equal? (changed before (snapshot multi-result)) '("demo/lib@1")))

(test-case "a nested submodule's phase-two export shifts to runtime with for-meta minus-two"
  (define directory (build-path work "nested-phase"))
  (define main (build-path directory "main.rkt"))
  (put! (build-path directory "lib.rkt")
        "#lang racket/base\n(module child racket/base\n (require (for-syntax racket/base) (for-meta 2 racket/base))\n (provide (for-meta 2 answer))\n (begin-for-syntax (begin-for-syntax (displayln \"phase-two\") (define answer 42))))\n")
  (put! main "#lang racket/base\n(require (for-meta -2 (submod \"lib.rkt\" child)))\n(displayln answer)\n")
  (define-values (_expansion runtime) (native-output main))
  (check-equal? runtime "phase-two\n42\n")
  (define r (build! "nested-phase" main (build-path work "nested-phase-out")))
  (check-run! r runtime)
  (check-equal? (stage-ids r "compile")
                (sort (list "demo/main" (symbol->string (module-phase-id (module-id 'demo/lib '(child)) 2))) string<?)))

(define source-free-results '())
(test-case "all three repros compile and link with relocated dependencies and denied producer trees"
  (for ([original (list template-result label-result shifted-result)]
        [source (list template-source label-source shifted-source)]
        [output (list template-output label-output shifted-output)]
        [main-text (list template-text (file->string label-main) (file->string shifted-main))]
        [name '(template label shifted)]
        [expected '("runtime-value\n44\n" "label-ok\n" "shifted-initialization\n43\n")])
    (define relocated (build-path work (format "~a-relocated" name)))
    (make-directory* relocated)
    (define index-file (hash-ref original 'artifactIndex))
    (copy-directory/files (build-path (path-only index-file) "artifacts") (build-path relocated "artifacts"))
    (define index (call-with-input-file index-file read))
    (define package (build-path relocated "artifact-index.rktd"))
    (define modules
      (for/hasheq ([(id entry) (in-hash (hash-ref index 'modules))] #:unless (eq? (module-id-file id) 'demo/main)) (values id entry)))
    (put! package (format "~s" (hash-set index 'modules modules)))
    (define consumer (build-path work (format "~a-consumer/main.rkt" name)))
    (define consumer-out (build-path work (format "~a-consumer-out" name)))
    (put! consumer main-text)
    (define wasm (for/list ([p (in-directory relocated)] #:when (equal? (path-get-extension p) #".wasm")) p))
    (for ([p (in-list wasm)]) (rename-file-or-directory p (path-add-extension p #".unavailable")))
    (define unavailable (path-add-extension source #".unavailable"))
    (rename-file-or-directory source unavailable)
    (define r (operation! (format "~a-source-free-compile" name) driver
                          (list "--compile-only" "--dest" consumer-out "--prefix" "demo" "--artifact-index" package consumer)
                          (append (list source unavailable output) wasm)))
    (check-equal? (hash-ref r 'expansions) 1)
    (check-equal? (hash-ref r 'compilations) 1)
    (check-equal? (hash-ref r 'links) 0)
    (for ([p (in-list wasm)]) (rename-file-or-directory (path-add-extension p #".unavailable") p))
    (define paths
      (for/list ([p (in-list (cons (hash-ref r 'core) (hash-ref r 'interfaces)))] [i (in-naturals)])
        (define dir (build-path work (format "~a-link-inputs" name) (number->string i)))
        (make-directory* dir)
        (define d (read-module-interface p))
        (define target (build-path dir (file-name-from-path p)))
        (copy-file p target)
        (copy-file (artifact-binary-path p d) (build-path dir (hash-ref d 'wasm)))
        target))
    (define linked (operation! (format "~a-source-free-link" name) linker
                               (append (list "--runtime" (car paths) "--root" "demo/main" "--dest" (build-path work (format "~a-linked" name))) (cdr paths))
                               (list source unavailable output relocated (path-only consumer) consumer-out)))
    (for ([field '(sourceExtractions compilations assemblies)]) (check-equal? (hash-ref linked field) 0))
    (check-run! linked expected)
    (set! source-free-results (cons linked source-free-results))
    (rename-file-or-directory unavailable source)))

(test-case "browser artifacts cover all three repros and distinct phase state"
  (for ([source (list template-main label-main shifted-main multi-main)]
        [name '(template label shifted multiple)]
        [expected '("runtime-value\n44\n" "label-ok\n" "shifted-initialization\n43\n" "phase-zero\nphase-one\n11\n201\n202\n12\n")])
    (define r (build! (format "~a-browser" name) source (build-path work (format "~a-browser-out" name)) '() #t))
    (set! browsers (append browsers (list (hasheq 'result r 'expected (list (string-append expected "#<void>"))))))))

(call-with-output-file (build-path work "results.json")
  (lambda (out) (write-json (hasheq 'operations operations 'browsers browsers) out) (newline out)))
(printf "PHASE-RESULTS ~a\n" (build-path work "results.json"))

