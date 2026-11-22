#lang racket

(require rackunit json compiler/cm compiler/compilation-path racket/runtime-path
         "../pkgs/webracket-lib/compiler/separate-modules.rkt"
         "../pkgs/webracket-lib/compiler/opaque-module-extraction.rkt"
         "../pkgs/webracket-lib/compiler/cli-lib.rkt"
         "../pkgs/webracket-lib/compiler/webify/module-extractor.rkt"
         (only-in "../pkgs/webracket-lib/compiler/driver.rkt" current-provider-cache-dir))

(define-runtime-path repo "..")
(define work (make-temporary-file "opaque-extraction-regression-~a" 'directory (build-path repo "local")))
(define builds '())

;; save! : path? string? -> void?
;;   Rewrite a fixture while preserving deliberate same-timestamp edits in callers.
(define (save! path text)
  (make-directory* (path-only path))
  (display-to-file text path #:exists 'truncate/replace))

;; build! : path? string? -> hash?
;;   Compile repeatedly in this process to expose stale namespace or interface reuse.
(define (build! source label)
  (define root (path-only source))
  (define cfg
    (webracket-cli-command-payload
     (parse-webracket-cli
      (vector "--node" "--dest" (path->string (build-path root "out"))
              "--provider-cache-dir" (path->string (build-path root "providers"))
              "--runtime-provider-cache-dir" (path->string (build-path work "runtime"))
              (path->string source)))))
  (define log (open-output-string))
  (define result (parameterize ([current-output-port log]) (compile-separate-modules cfg)))
  (save! (build-path root (string-append label ".log")) (get-output-string log))
  (set! builds (cons (hash-set result 'case label) builds))
  result)

;; run! : hash? string? -> void?
;;   Verify exact stdout and empty stderr, in addition to the process exit status.
(define (run! result expected)
  (define out (open-output-string))
  (define err (open-output-string))
  (define status
    (parameterize ([current-output-port out] [current-error-port err])
      (system*/exit-code (find-executable-path "node") (hash-ref result 'host))))
  (check-equal? status 0 (get-output-string err))
  (check-equal? (get-output-string err) "")
  (check-equal? (get-output-string out) expected))

;; rebuilt : hash? symbol? -> (listof string?)
;;   Read actual compile counters for extraction or Wasm generation.
(define (rebuilt report key)
  (for/list ([row (in-list (hash-ref report key))]
             #:when (and (or (eq? key 'modules) (equal? (hash-ref row 'kind) "module"))
                         (positive? (hash-ref row 'compilations))))
    (hash-ref row (if (eq? key 'modules) 'module 'name))))

;; module-row : hash? string? -> hash?
;;   Select stable source identity without hard-coding generated cell names.
(define (module-row report name)
  (findf (lambda (row) (equal? name (hash-ref row 'module))) (hash-ref report 'modules)))

;; check-reused : hash? hash? string? -> void?
;;   Check both interface and binary identities for an unaffected consumer.
(define (check-reused before after name)
  (for ([field '(key interface wasmHash bytes)])
    (check-equal? (hash-ref (module-row before name) field)
                  (hash-ref (module-row after name) field))))

(test-case "precompiled user constants and inlineable procedures remain opaque"
  (define root (build-path work "precompiled"))
  (define a (build-path root "a.rkt"))
  (define main (build-path root "main.rkt"))
  (define a-text
    "#lang webracket/base\n(provide answer step)\n(define answer 41)\n(define (step n) (+ n 1))\n(js-log \"a-init\")\n")
  (define main-text
    "#lang webracket/base\n(require \"a.rkt\")\n(js-log answer)\n(js-log (step 10))\n(js-log \"opaque-ok\")\n")
  (save! a a-text)
  (save! main main-text)
  ;; These real .zo files contain constant/inline knowledge. They must never be
  ;; loaded into the namespace that compiles another application module.
  (managed-compile-zo main)
  (check-true (file-exists? (get-compilation-bytecode-file a)))
  (check-true (file-exists? (get-compilation-bytecode-file main)))
  (define cold (build! main "cold"))
  (check-equal? (rebuilt cold 'extraction) '("a" "main"))
  (run! cold "a-init\n41\n11\nopaque-ok\n#<void>\n")
  (define warm (build! main "warm"))
  (check-equal? (rebuilt warm 'modules) '())
  (check-equal? (rebuilt warm 'extraction) '())
  (define stamp (file-or-directory-modify-seconds a))
  (save! a (string-replace (string-replace a-text "41" "42") "(+ n 1)" "(+ n 2)"))
  (file-or-directory-modify-seconds a stamp)
  (define edit (build! main "same-timestamp-body"))
  (check-equal? (rebuilt edit 'extraction) '("a"))
  (check-equal? (rebuilt edit 'modules) '("a"))
  (check-reused cold edit "main")
  (check-reused cold edit "library")
  (run! edit "a-init\n42\n12\nopaque-ok\n#<void>\n")
  ;; Force a fresh consumer extraction, with stale implementation .zo files
  ;; still present and new producer code already extracted in this process.
  (save! main (string-replace main-text "opaque-ok" "opaque-new"))
  (define consumer (build! main "consumer-edit"))
  (check-equal? (rebuilt consumer 'extraction) '("main"))
  (check-equal? (rebuilt consumer 'modules) '("main"))
  (check-reused edit consumer "a")
  (run! consumer "a-init\n42\n12\nopaque-new\n#<void>\n")
  (for* ([report (list cold warm edit consumer)]
         [event (in-list (hash-ref report 'extraction))]
         #:when (equal? (hash-ref event 'kind) "host-load"))
    (check-false (string-prefix? (hash-ref event 'path) (path->string root))))
  ;; Adding a public export invalidates extraction of dependents. Its changed
  ;; interface is checked even though an implementation-only edit did not.
  (save! a (string-append a-text "\n(provide additional) (define additional 9)\n"))
  (define added (build! main "added-export"))
  (check-equal? (rebuilt added 'extraction) '("a" "main"))
  (run! added "a-init\n41\n11\nopaque-new\n#<void>\n")
  (save! a (string-replace a-text "answer step" "answer"))
  (check-exn #rx"step" (lambda () (build! main "removed-export"))))

(test-case "renamed and re-exported bindings retain identity and mutation"
  (define root (build-path work "aliases"))
  (define a (build-path root "a.rkt"))
  (define b (build-path root "b.rkt"))
  (define main (build-path root "main.rkt"))
  (define source
    "#lang webracket/base\n(provide (rename-out [hidden value] [hidden alias]) inc!)\n(define hidden 31)\n(define (inc!) (set! hidden (+ hidden 1)))\n(js-log \"a-init\")\n")
  (save! a source)
  (save! b "#lang webracket/base\n(require \"a.rkt\")\n(provide (rename-out [value forwarded]) inc!)\n(js-log \"b-init\")\n")
  ;; Different lexical import paths, including only-in/prefix/rename, must still
  ;; denote the same original binding. Requiring inc! twice must not conflict.
  (save! main "#lang webracket/base\n(require \"a.rkt\" \"./b.rkt\" (prefix-in p: (only-in \"./a.rkt\" value)) (rename-in (only-in \"b.rkt\" forwarded) [forwarded renamed]))\n(js-log value)\n(inc!)\n(js-log (list value alias forwarded p:value renamed))\n")
  (managed-compile-zo main)
  (define first (build! main "aliases"))
  (run! first "a-init\nb-init\n31\n(32 32 32 32 32)\n#<void>\n")
  ;; Changing the private name behind a renamed public export must not change
  ;; the exported binding identity or require either consumer to recompile.
  (save! a (string-replace (string-replace source "hidden" "private-value") "31" "51"))
  (define edit (build! main "renamed-implementation"))
  (check-equal? (rebuilt edit 'extraction) '("a"))
  (check-equal? (rebuilt edit 'modules) '("a"))
  (for ([name '("b" "main" "library")]) (check-reused first edit name))
  (run! edit "a-init\nb-init\n51\n(52 52 52 52 52)\n#<void>\n"))

;; extract! : path? path? -> (values list? list?)
;;   Inspect machine-independent source reports without generating runtime code.
(define (extract! path cache)
  (parameterize ([current-provider-cache-dir cache] [current-opaque-extraction-events '()])
    (define-values (_root reports _paths) (opaque-file->module-reports path))
    (values reports (reverse (current-opaque-extraction-events)))))

(test-case "declarations preserve syntax hygiene and reject undiscovered user bodies"
  (define root (build-path work "guard"))
  (define a (build-path root "a.rkt"))
  (define main (build-path root "main.rkt"))
  (save! a "#lang webracket/base\n(provide (rename-out [v provide])) (define v 83)\n")
  (save! main "#lang webracket/base\n(require (prefix-in u: \"a.rkt\")) (js-log u:provide)\n")
  (define result (build! main "syntax-name"))
  (run! result "83\n#<void>\n")
  (save! main "#lang webracket/base\n(define-syntax-rule (use-a) (require \"a.rkt\")) (use-a)\n")
  (managed-compile-zo main)
  (parameterize ([current-provider-cache-dir (build-path root "guard-cache")]
                 [current-opaque-extraction-events '()])
    (check-exn #rx"no opaque runtime interface"
               (lambda () (opaque-file->module-reports main)))
    (for ([event (in-list (current-opaque-extraction-events))]
           #:when (equal? (hash-ref event 'kind) "host-load"))
      (check-false (string-prefix? (hash-ref event 'path) (path->string root))))))

(test-case "cache filename collisions do not merge distinct source identities"
  (define root (build-path work "cache-identity"))
  (define first (build-path root "a" "b.rkt"))
  (define second (build-path root "a_b.rkt"))
  (define text "#lang webracket/base\n(provide x) (define x 7)\n")
  (save! first text)
  (save! second text)
  (define-values (_first _events) (extract! first (build-path root "cache")))
  (define-values (reports events) (extract! second (build-path root "cache")))
  (check-true (ormap (lambda (e) (and (equal? (hash-ref e 'kind) "module") (not (hash-ref e 'cacheHit)))) events))
  (check-equal? (opaque-report-interface (car reports)) '((x a_b x))))

(test-case "source-loading performance repro reuses compiled host support"
  (define root (build-path work "loads"))
  (define source (build-path root "main.rkt"))
  (save! source "#lang webracket/base\n(provide x) (define x 7)\n")
  (define-values (old-reports old-events)
    (parameterize ([use-compiled-file-paths '()])
      (extract! source (build-path root "source-cache"))))
  (define-values (reports events) (extract! source (build-path root "compiled-cache")))
  (define old-loads (filter (lambda (e) (equal? (hash-ref e 'kind) "host-load")) old-events))
  (define loads (filter (lambda (e) (equal? (hash-ref e 'kind) "host-load")) events))
  (call-with-output-file (build-path root "load-comparison.json")
    (lambda (out) (write-json (hasheq 'source old-events 'compiled events) out)))
  ;; A few host utilities explicitly select compiled files even under a global
  ;; source-only policy; the language/expander load is the performance repro.
  (check-true (ormap (lambda (e) (string-suffix? (hash-ref e 'path) "/webracket/base.rkt")) old-loads))
  (check-true (ormap (lambda (e) (string-suffix? (hash-ref e 'path) ".zo")) loads))
  (check-true (< (count (lambda (e) (string-suffix? (hash-ref e 'path) ".rkt")) loads)
                 (length old-loads)))
  (check-equal? (webify-module-report-phase0-linklet-datum (car reports))
                (webify-module-report-phase0-linklet-datum (car old-reports))))

(test-case "transitive host macro edits invalidate reports in a fresh namespace"
  (define root (build-path work "host-edit"))
  (define collections (build-path root "collections"))
  (define macro-path (build-path collections "host-probe" "main.rkt"))
  (define helper (build-path collections "host-probe" "helper.rkt"))
  (define source (build-path root "main.rkt"))
  (save! helper "#lang racket/base\n(provide answer) (define answer 71)\n")
  (save! macro-path "#lang racket/base\n(require (for-syntax racket/base \"helper.rkt\"))\n(provide host-number)\n(define-syntax (host-number stx) (datum->syntax stx answer))\n")
  (save! source "#lang webracket/base\n(require host-probe)\n(provide x) (define x (host-number))\n")
  (parameterize ([current-library-collection-paths
                  (append (current-library-collection-paths) (list collections))])
    (managed-compile-zo macro-path)
    (define-values (before _events) (extract! source (build-path root "cache")))
    (define-values (_cached cached-events) (extract! source (build-path root "cache")))
    (check-true (andmap (lambda (e) (or (not (equal? (hash-ref e 'kind) "module")) (hash-ref e 'cacheHit))) cached-events))
    (define stamp (file-or-directory-modify-seconds helper))
    (save! helper "#lang racket/base\n(provide answer) (define answer 72)\n")
    (file-or-directory-modify-seconds helper stamp)
    (define-values (after events) (extract! source (build-path root "cache")))
    (check-true (ormap (lambda (e) (and (equal? (hash-ref e 'kind) "module") (not (hash-ref e 'cacheHit)))) events))
    (define before-text (format "~s" (webify-module-report-phase0-linklet-datum (car before))))
    (define after-text (format "~s" (webify-module-report-phase0-linklet-datum (car after))))
    (save! (build-path root "reports.txt") (string-append before-text "\n" after-text "\n"))
    (call-with-output-file (build-path root "events.json")
      (lambda (out) (write-json events out)))
    (check-not-false (member '(define-values (x) 71) (cdddr (webify-module-report-phase0-linklet-datum (car before)))))
    (check-not-false (member '(define-values (x) 72) (cdddr (webify-module-report-phase0-linklet-datum (car after)))))
    (define-values (_again warm-events) (extract! source (build-path root "cache")))
    (check-true (andmap (lambda (e) (or (not (equal? (hash-ref e 'kind) "module")) (hash-ref e 'cacheHit))) warm-events))
    (save! source "#lang webracket/base\n(require host-probe)\n(provide x) (define x (host-number)) (define more 1)\n")
    (define-values (edited _edited-events) (extract! source (build-path root "cache")))
    (check-not-false (member '(define-values (x) 72) (cdddr (webify-module-report-phase0-linklet-datum (car edited)))))
    (define-values (cold _cold-events) (extract! source (build-path root "cold-cache")))
    (check-not-false (member '(define-values (x) 72) (cdddr (webify-module-report-phase0-linklet-datum (car cold)))))))

(call-with-output-file (build-path work "results.json")
  (lambda (out) (write-json (hasheq 'builds (reverse builds)) out)))
(printf "Opaque extraction regression artifacts: ~a\n" work)
