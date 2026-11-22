#lang racket

(require json rackunit racket/runtime-path
         "../pkgs/webracket-lib/compiler/module-artifact.rkt"
         "../pkgs/webracket-lib/compiler/expansion-artifact.rkt")

(define-runtime-path repo "..")
(define compiler (build-path repo "pkgs/webracket-lib/compiler/compile-module.rkt"))
(define linker (build-path repo "pkgs/webracket-lib/compiler/link-modules.rkt"))
(define worker (build-path repo "test/module-artifact-worker.rkt"))
(define work (simplify-path (make-temporary-file "expansion-artifacts-~a" 'directory (build-path repo "local"))))
(define store (build-path work "artifacts"))
(define forbidden '())
(define operations '())
(define racket-bin (find-system-path 'exec-file))
(define node-bin (find-executable-path "node"))
(define repeat-runner (build-path work "repeat.mjs"))
(display-to-file
 #<<JS
import {pathToFileURL} from 'node:url';
const instantiate = WebAssembly.instantiate.bind(WebAssembly);
WebAssembly.instantiate = async (module, imports) => {
  const instance = await instantiate(module, imports);
  const exports = {...instance.exports};
  if (exports.initialize) {
    const initialize = exports.initialize;
    exports.initialize = () => { initialize(); initialize(); };
    if (exports.entry) {
      const entry = exports.entry;
      exports.entry = () => { initialize(); initialize(); return entry(); };
    }
  }
  return {exports};
};
await import(pathToFileURL(process.argv[2]).href);
JS
 repeat-runner)

;; invoke : path? list? -> (values integer? string? string?)
;;   Capture exact output and diagnostics from a fresh process.
(define (invoke executable args)
  (define out (open-output-string))
  (define err (open-output-string))
  (define status
    (parameterize ([current-directory repo] [current-output-port out] [current-error-port err])
      (apply system*/exit-code executable
             (map (lambda (arg) (if (path? arg) (path->string arg) arg)) args))))
  (values status (get-output-string out) (get-output-string err)))

;; operation! : string? path? list? list? -> hash?
;;   Guard every source, cache, and binary of dependencies in the child process.
(define (operation! label tool args denied)
  (define guard-file (build-path work (string-append label ".denied.rktd")))
  (display-to-file (format "~s" (map path->string denied)) guard-file #:exists 'replace)
  (define started (current-inexact-milliseconds))
  (define-values (status out err) (invoke racket-bin (append (list "-y" worker tool guard-file) args)))
  (display-to-file (string-append out err) (build-path work (string-append label ".log")) #:exists 'replace)
  (unless (zero? status) (error 'operation! "~a: ~a~a" label out err))
  (check-equal? err "")
  (define report (hash-set* (string->jsexpr out) 'case label
                            'wallMilliseconds (- (current-inexact-milliseconds) started)))
  (set! operations (append operations (list report)))
  (printf "~a: ~a ms, ~a compilations\n" label (hash-ref report 'milliseconds (lambda () (hash-ref report 'expansionMilliseconds))) (hash-ref report 'compilations 1))
  report)

;; transfer! : path? path? boolean? -> path?
;;   Move only the declared public artifact, with its binary only when linking.
(define (transfer! interface directory binary?)
  (make-directory* directory)
  (define expansion? (equal? (path-get-extension interface) #".wre"))
  (define descriptor (if expansion? (read-expansion-interface interface) (read-module-interface interface)))
  (define target (build-path directory (file-name-from-path interface)))
  (copy-file interface target #t)
  (when (and (not binary?) (or expansion? (hash-has-key? descriptor 'expansion)))
    (define exp-path (if expansion? interface (artifact-binary-path interface descriptor 'expansion)))
    (define exp-desc (read-expansion-interface exp-path))
    (unless expansion? (copy-file exp-path (build-path directory (file-name-from-path exp-path)) #t))
    (copy-file (expansion-binary-path exp-path exp-desc) (build-path directory (hash-ref exp-desc 'directory)) #t))
  (when binary?
    (copy-file (artifact-binary-path interface descriptor)
               (build-path directory (hash-ref descriptor 'wasm)) #t))
  target)

;; config-args : path? boolean? -> list?
;;   Keep each build's private host/core caches separate from its dependencies.
(define (config-args directory browser?)
  (list (if browser? "--browser" "--node") "--dest" (build-path directory "output")
        "--provider-cache-dir" (build-path directory "host-cache")
        "--runtime-provider-cache-dir" (build-path directory "core-cache")))

;; prepare! : string? boolean? -> (values path? path?)
;;   Build the core and protocol independently, retaining only portable files.
(define (prepare! label browser?)
  (define directory (build-path work label))
  (define core-result
    (operation! label compiler (append (config-args directory browser?) '("prepare-core" "-")) forbidden))
  (define core (transfer! (string->path (hash-ref core-result 'interface)) (build-path store label) #t))
  (set! forbidden (cons directory forbidden))
  (define protocol-dir (build-path work (string-append label "-protocol")))
  (define core-copy (transfer! core (build-path protocol-dir "input") #f))
  (define protocol-result
    (operation! (string-append label "-protocol") compiler
                (append (config-args protocol-dir browser?) (list "--runtime" core-copy "compile-protocol" "-"))
                (cons store forbidden)))
  (define protocol (transfer! (string->path (hash-ref protocol-result 'interface))
                              (build-path store (string-append label "-protocol")) #t))
  (set! forbidden (cons protocol-dir forbidden))
  (values core protocol))

;; compile! : string? symbol? string? path? list? [boolean?] [boolean?] -> path?
;;   Compile one source with interface-only dependencies and unavailable producers.
(define (compile! label id text core dependencies [provider? #t] [browser? #f]
                  #:aliases [aliases '()] #:expansions [expansions '()]) ; Defaults: a Node provider, no additional aliases.
  (define directory (build-path work label))
  (make-directory* directory)
  (define source (build-path directory (string-append (last (string-split (symbol->string id) "/")) ".rkt")))
  (display-to-file text source #:exists 'replace)
  (define core-copy (transfer! core (build-path directory "interfaces/core") #f))
  (define copies
    (for/list ([dependency (in-list dependencies)] [index (in-naturals)])
      (transfer! dependency (build-path directory "interfaces" (number->string index)) #f)))
  (define expansion-copies
    (for/list ([dependency (in-list expansions)] [index (in-naturals)])
      (transfer! dependency (build-path directory "expansions" (number->string index)) #f)))
  ;; These are the virtual paths the compiler uses for declaration identities.
  ;; Even an attempt to read absent source/.zo files must fail under the guard.
  (define virtual-root (build-path work "virtual"))
  (define logical-source (build-path virtual-root (string-append (symbol->string id) ".rkt")))
  (define denied-virtual
    (append-map
     (lambda (dependency)
       (define name (hash-ref (if (equal? (path-get-extension dependency) #".wre")
                                  (read-expansion-interface dependency) (read-module-interface dependency)) 'id))
       (define path (simplify-path (build-path directory
                                   (find-relative-path (path-only logical-source)
                                                       (build-path virtual-root (format "~a.rkt" name))))))
       (list path (build-path (path-only path) "compiled"
                              (string-append (path->string (path-replace-extension (file-name-from-path path) #"_rkt")) ".zo"))))
     (append dependencies expansions)))
  (define report
    (operation! label compiler
                (append (config-args directory browser?)
                        (list "--expansion" "--runtime" core-copy "--module-id" (symbol->string id))
                        (append-map (lambda (path) (list "--interface" path)) copies)
                        (append-map (lambda (path) (list "--expansion-interface" path)) expansion-copies)
                        (append-map (lambda (name) (list "--module-path" (symbol->string name))) aliases)
                        (list (if provider? "compile-provider" "compile") source))
                (append denied-virtual (list store)
                        (remove directory forbidden))))
  (check-equal? (hash-ref report 'dependencyCompilations) 0)
  (define interface (transfer! (string->path (hash-ref report 'interface)) (build-path store label) #t))
  (transfer! (string->path (hash-ref report 'interface)) (path-only interface) #f)
  (delete-file source)
  (set! forbidden (cons directory (remove directory forbidden)))
  interface)

;; link! : string? symbol? path? list? -> hash?
;;   Relocate all binary/interface pairs and link with every producer tree denied.
(define (link! label root core dependencies)
  (define directory (build-path work label))
  (define core-copy (transfer! core (build-path directory "inputs/core") #t))
  (define copies
    (for/list ([dependency (in-list dependencies)] [index (in-naturals)])
      (transfer! dependency (build-path directory "inputs" (number->string index)) #t)))
  (define report
    (operation! label linker
                (append (list "--runtime" core-copy "--root" (symbol->string root)
                              "--dest" (build-path directory "linked")) copies)
                (cons store forbidden)))
  (for ([field '(sourceExtractions compilations assemblies)]) (check-equal? (hash-ref report field) 0))
  report)

;; check-run! : hash? string? -> void?
;;   Check every result and initialization line, including repeated initialize calls.
(define (check-run! report expected)
  (define-values (status out err) (invoke node-bin (list repeat-runner (hash-ref report 'host))))
  (check-equal? status 0 err)
  (check-equal? err "")
  (check-equal? out expected)
  (display-to-file out (build-path (path-only (hash-ref report 'host)) "actual.txt") #:exists 'replace))

;; expansion! : string? symbol? string? list? -> path?
;;   Publish host-only dependencies without producing or reading any Wasm.
(define (expansion! label id text dependencies)
  (define directory (build-path work label))
  (make-directory* directory)
  (define source (build-path directory (string-append (last (string-split (symbol->string id) "/")) ".rkt")))
  (display-to-file text source #:exists 'replace)
  (define copies
    (for/list ([dependency (in-list dependencies)] [index (in-naturals)])
      (transfer! dependency (build-path directory "inputs" (number->string index)) #f)))
  (define report
    (operation! label compiler
                (append (config-args directory #f) (list "--module-id" (symbol->string id))
                        (append-map (lambda (path) (list "--expansion-interface" path)) copies)
                        (list "compile-expansion" source))
                (cons store (remove directory forbidden))))
  (define interface (transfer! (string->path (hash-ref report 'expansionInterface)) (build-path store label) #f))
  (check-false (for/or ([file (in-directory directory)]) (equal? (path-get-extension file) #".wasm")))
  (delete-file source)
  (set! forbidden (cons directory (remove directory forbidden)))
  interface)

(define seed-text "#lang racket/base\n(provide base)\n(define base 6)\n")
(define helper-text "#lang racket/base\n(require \"seed.rkt\")\n(provide literal)\n(displayln \"helper-phase\")\n(define literal (+ base 1))\n")
;; Repro 1: a published syntax binding expands to a private runtime function.
(define simple-text "#lang webracket/base\n(provide twice answer)\n(js-log \"simple-runtime\")\n(define answer 40)\n(define (private-double x) (+ x x))\n(define-syntax-rule (twice x) (private-double x))\n")
;; Repro 2: the transformer executes a compiled for-syntax dependency.
(define macro-text "#lang webracket/base\n(require (for-syntax racket/base \"helper.rkt\"))\n(provide seven)\n(js-log \"macro-runtime\")\n(begin-for-syntax (displayln \"macro-phase\") (define constant literal))\n(define-syntax (seven stx) (datum->syntax stx constant))\n")
(define reexport-text "#lang webracket/base\n(require (for-syntax racket/base) (rename-in \"simple.rkt\" [twice again]))\n(provide again alias-answer)\n(define-syntax alias-answer (make-rename-transformer #'answer))\n")
(define function-text (file->string (build-path repo "pkgs/webracket/function.rkt")))
(define main-text "#lang webracket/base\n(require \"reexport.rkt\" \"macro.rkt\" (only-in racket/function thunk thunk* identity))\n(js-log (let ([private-double (lambda (x) 999)]) (again 3)))\n(js-log (seven))\n(js-log alias-answer)\n(js-log ((thunk (identity 9))))\n(js-log ((thunk* 10) 1 2))\n")
(define original-output "simple-runtime\nmacro-runtime\n6\n7\n40\n9\n10\n#<void>\n")
(define seed #f)
(define helper #f)
(define simple #f)
(define macro #f)
(define reexport #f)
(define function-provider #f)
(define main #f)
(define-values (core protocol) (prepare! "core-node" #f))

(test-case "compiled expansion directories work without dependency sources or Wasm"
  (set! seed (expansion! "seed" 'demo/seed seed-text '()))
  (set! helper (expansion! "helper" 'demo/helper helper-text (list seed)))
  (check-equal? (hash-ref (last operations) 'expansionOutput) "")
  (set! simple (compile! "simple" 'demo/simple simple-text core (list protocol)))
  (check-equal? (hash-ref (last operations) 'expansionOutput) "")
  (define d (read-module-interface simple))
  (define private-cell (cdr (assoc 'private-double (hash-ref d 'binding-map))))
  (check-not-false (assoc private-cell (hash-ref d 'hidden-exports)))
  (check-false (assoc 'private-double (hash-ref d 'public-exports)))
  (set! macro (compile! "macro" 'demo/macro macro-text core (list protocol) #:expansions (list helper seed)))
  (check-equal? (hash-ref (last operations) 'expansionOutput) "helper-phase\nmacro-phase\n")
  (check-equal? (hash-ref (read-module-interface macro) 'initializations) '(module-protocol))
  (set! reexport (compile! "reexport" 'demo/reexport reexport-text core (list protocol simple)))
  (set! function-provider (compile! "function" 'webracket/function function-text core (list protocol) #:aliases '(racket/function)))
  (set! main (compile! "main" 'demo/main main-text core (list protocol simple macro reexport function-provider) #f
                      #:expansions (list helper seed)))
  (check-equal? (hash-ref (last operations) 'expansionOutput) "helper-phase\nmacro-phase\n")
  (define d-main (read-module-interface main))
  (check-not-false (member (list 'demo/simple private-cell) (hash-ref d-main 'imports)))
  (check-run! (link! "original" 'demo/main core (list protocol simple macro reexport function-provider main)) original-output))

(test-case "identical sources reuse expansion, code generation, and assembly"
  (set! main (compile! "main" 'demo/main main-text core (list protocol simple macro reexport function-provider) #f
                      #:expansions (list helper seed)))
  (check-equal? (hash-ref (last operations) 'expansions) 0)
  (check-equal? (hash-ref (last operations) 'compilations) 0)
  (check-equal? (hash-ref (last operations) 'assemblies) 0))

(test-case "runtime helper implementation changes rebuild only its Wasm artifact"
  (define before (read-module-interface simple))
  (define before-exp (read-expansion-interface (artifact-binary-path simple before 'expansion)))
  (set! simple-text (string-replace simple-text "(+ x x)" "(* x x)"))
  (set! simple (compile! "simple" 'demo/simple simple-text core (list protocol)))
  (define after (read-module-interface simple))
  (define after-exp (read-expansion-interface (artifact-binary-path simple after 'expansion)))
  (check-equal? (hash-ref before 'interface-hash) (hash-ref after 'interface-hash))
  (check-not-equal? (hash-ref before 'wasm-hash) (hash-ref after 'wasm-hash))
  (check-not-equal? (hash-ref before-exp 'directory-hash) (hash-ref after-exp 'directory-hash))
  (check-equal? (hash-ref before-exp 'expansion-hash) (hash-ref after-exp 'expansion-hash))
  (check-equal? (hash-ref (last operations) 'compilations) 1)
  (set! reexport (compile! "reexport" 'demo/reexport reexport-text core (list protocol simple)))
  (check-equal? (hash-ref (last operations) 'expansions) 0)
  (check-equal? (hash-ref (last operations) 'compilations) 0)
  (set! main (compile! "main" 'demo/main main-text core (list protocol simple macro reexport function-provider) #f
                      #:expansions (list helper seed)))
  (check-equal? (hash-ref (last operations) 'expansions) 0)
  (check-equal? (hash-ref (last operations) 'compilations) 0)
  (check-run! (link! "runtime-edit" 'demo/main core (list protocol simple macro reexport function-provider main))
              (string-replace original-output "\n6\n" "\n9\n")))

(test-case "macro changes re-expand consumers but preserve unchanged provider Wasm"
  (set! simple-text (string-replace simple-text "(twice x) (private-double x)" "(twice x) (+ (private-double x) 1)"))
  (set! simple (compile! "simple" 'demo/simple simple-text core (list protocol)))
  (check-equal? (hash-ref (last operations) 'compilations) 0)
  (set! reexport (compile! "reexport" 'demo/reexport reexport-text core (list protocol simple)))
  (check-equal? (hash-ref (last operations) 'expansions) 1)
  (check-equal? (hash-ref (last operations) 'compilations) 0)
  (set! main (compile! "main" 'demo/main main-text core (list protocol simple macro reexport function-provider) #f
                      #:expansions (list helper seed)))
  (check-equal? (hash-ref (last operations) 'expansions) 1)
  (check-equal? (hash-ref (last operations) 'compilations) 1)
  (check-run! (link! "macro-edit" 'demo/main core (list protocol simple macro reexport function-provider main))
              (string-replace original-output "\n6\n" "\n10\n")))

(test-case "transitive for-syntax implementation changes invalidate expanded code"
  (set! seed (expansion! "seed" 'demo/seed (string-replace seed-text "base 6" "base 7") '()))
  (set! helper (expansion! "helper" 'demo/helper helper-text (list seed)))
  (check-equal? (hash-ref (last operations) 'expansions) 0)
  (check-exn #rx"stale expansion dependency: rebuild demo/macro"
             (lambda ()
               (compile! "stale-consumer" 'demo/main main-text core
                         (list protocol simple macro reexport function-provider) #f
                         #:expansions (list helper seed))))
  (set! macro (compile! "macro" 'demo/macro macro-text core (list protocol) #:expansions (list helper seed)))
  (check-equal? (hash-ref (last operations) 'expansions) 1)
  (check-equal? (hash-ref (last operations) 'compilations) 0)
  (set! main (compile! "main" 'demo/main main-text core (list protocol simple macro reexport function-provider) #f
                      #:expansions (list helper seed)))
  (check-equal? (hash-ref (last operations) 'expansions) 1)
  (check-run! (link! "phase-edit" 'demo/main core (list protocol simple macro reexport function-provider main))
              (string-replace (string-replace original-output "\n6\n" "\n10\n") "\n7\n" "\n8\n")))

(define browser-result #f)
(test-case "private helpers and unrelated public aliases with the same name stay distinct"
  (define provider
    (compile! "collision" 'demo/collision
              "#lang webracket/base\n(define private 3)\n(define public 40)\n(provide get-private (rename-out [public private]))\n(define-syntax-rule (get-private) private)\n"
              core (list protocol)))
  (define consumer
    (compile! "collision-user" 'demo/collision-user
              "#lang webracket/base\n(require \"collision.rkt\")\n(js-log (get-private))\n(js-log private)\n"
              core (list protocol provider) #f))
  (check-run! (link! "collision-link" 'demo/collision-user core (list protocol provider consumer))
              "3\n40\n#<void>\n"))

(test-case "source-location changes re-expand but reuse unchanged consumer Wasm"
  (set! simple-text (string-replace simple-text "(* x x)" "(+ (* x x) 0)"))
  (set! simple (compile! "simple" 'demo/simple simple-text core (list protocol)))
  (set! reexport (compile! "reexport" 'demo/reexport reexport-text core (list protocol simple)))
  (check-equal? (hash-ref (last operations) 'expansions) 1)
  (check-equal? (hash-ref (last operations) 'compilations) 0)
  (set! main (compile! "main" 'demo/main main-text core (list protocol simple macro reexport function-provider) #f
                      #:expansions (list helper seed)))
  (check-equal? (hash-ref (last operations) 'expansions) 1)
  (check-equal? (hash-ref (last operations) 'compilations) 0))

(test-case "browser artifacts compile and link without sources or expansion files at link time"
  (define-values (browser-core browser-protocol) (prepare! "core-browser" #t))
  (define s (compile! "browser-simple" 'demo/simple simple-text browser-core (list browser-protocol) #t #t))
  (define m (compile! "browser-macro" 'demo/macro macro-text browser-core (list browser-protocol) #t #t
                       #:expansions (list helper seed)))
  (define r (compile! "browser-reexport" 'demo/reexport reexport-text browser-core (list browser-protocol s) #t #t))
  (define f (compile! "browser-function" 'webracket/function function-text browser-core (list browser-protocol) #t #t
                       #:aliases '(racket/function)))
  (define c (compile! "browser-main" 'demo/main main-text browser-core (list browser-protocol s m r f) #f #t
                       #:expansions (list helper seed)))
  (set! browser-result (link! "browser-link" 'demo/main browser-core (list browser-protocol s m r f c))))

(call-with-output-file (build-path work "results.json")
  (lambda (out) (write-json (hasheq 'operations operations 'browser browser-result
                                    'expectedBrowser '("simple-runtime" "macro-runtime" "10" "8" "40" "9" "10" "#<void>")) out)
    (newline out)))
(printf "EXPANSION-ARTIFACT-RESULTS ~a\n" (build-path work "results.json"))
