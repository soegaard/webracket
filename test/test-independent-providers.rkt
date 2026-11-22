#lang racket

(require json rackunit racket/runtime-path
         "../pkgs/webracket-lib/compiler/module-artifact.rkt")

(define-runtime-path repo "..")
(define compiler (build-path repo "pkgs/webracket-lib/compiler/compile-module.rkt"))
(define linker (build-path repo "pkgs/webracket-lib/compiler/link-modules.rkt"))
(define worker (build-path repo "test/module-artifact-worker.rkt"))
(define work (simplify-path (make-temporary-file "independent-providers-~a" 'directory (build-path repo "local"))))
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
  (printf "~a: ~a ms, ~a compilations\n" label (hash-ref report 'milliseconds) (hash-ref report 'compilations 1))
  report)

;; transfer! : path? path? boolean? -> path?
;;   Move only the declared public artifact, with its binary only when linking.
(define (transfer! interface directory binary?)
  (make-directory* directory)
  (define descriptor (read-module-interface interface))
  (define target (build-path directory (file-name-from-path interface)))
  (copy-file interface target #t)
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
                  #:aliases [aliases '()]) ; Defaults: a Node provider, no additional aliases.
  (define directory (build-path work label))
  (make-directory* directory)
  (define source (build-path directory (string-append (last (string-split (symbol->string id) "/")) ".rkt")))
  (display-to-file text source #:exists 'replace)
  (define core-copy (transfer! core (build-path directory "interfaces/core") #f))
  (define copies
    (for/list ([dependency (in-list dependencies)] [index (in-naturals)])
      (transfer! dependency (build-path directory "interfaces" (number->string index)) #f)))
  ;; These are the virtual paths the compiler uses for declaration identities.
  ;; Even an attempt to read absent source/.zo files must fail under the guard.
  (define virtual-root (build-path work "virtual"))
  (define logical-source (build-path virtual-root (string-append (symbol->string id) ".rkt")))
  (define denied-virtual
    (append-map
     (lambda (dependency)
       (define name (hash-ref (read-module-interface dependency) 'id))
       (define path (simplify-path (build-path directory
                                   (find-relative-path (path-only logical-source)
                                                       (build-path virtual-root (format "~a.rkt" name))))))
       (list path (build-path (path-only path) "compiled"
                              (string-append (path->string (path-replace-extension (file-name-from-path path) #"_rkt")) ".zo"))))
     dependencies))
  (define report
    (operation! label compiler
                (append (config-args directory browser?)
                        (list "--runtime" core-copy "--module-id" (symbol->string id))
                        (append-map (lambda (path) (list "--interface" path)) copies)
                        (append-map (lambda (name) (list "--module-path" (symbol->string name))) aliases)
                        (list (if provider? "compile-provider" "compile") source))
                (append denied-virtual (list store)
                        (remove directory forbidden))))
  (check-equal? (hash-ref report 'dependencyCompilations) 0)
  (define interface (transfer! (string->path (hash-ref report 'interface)) (build-path store label) #t))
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

(define q-text "#lang webracket/base\n(provide answer bump! unused)\n(js-log \"q-init\")\n(define answer 40)\n(define unused 900)\n(define (bump!) (set! answer (+ answer 1)) answer)\n")
(define p-text "#lang webracket/base\n(require (prefix-in q: artifact-fixture/q))\n(provide result (rename-out [q:answer shared] [q:bump! bump!]))\n(js-log \"p-init\")\n(define (result) (+ q:answer 2))\n")
(define r-text "#lang webracket/base\n(begin (require (lib \"q.rkt\" \"artifact-fixture\") (prefix-in b: racket/bool)))\n(js-log \"r-init\")\n(unless (b:xor #t #f) (error 'provider \"bad boolean result\"))\n")
(define main-text "#lang webracket/base\n(require public-fixture/p artifact-fixture/r)\n(js-log \"main-init\")\n(js-log (result))\n(js-log (bump!))\n(js-log shared)\n")
(define bool-text (file->string (build-path repo "pkgs/webracket/bool.rkt")))
(define original-output "q-init\np-init\nr-init\nmain-init\n42\n41\n41\n#<void>\n")
(define changed-output "q-init\np-init\nr-init\nmain-init\n42\n42\n42\n#<void>\n")
(define-values (core protocol) (prepare! "core-node" #f))
(define bool #f)
(define q #f)
(define p #f)
(define r #f)
(define main #f)

(test-case "repro: different provider requirements link against the same core without source access"
  (set! bool (compile! "bool" 'webracket/bool bool-text core (list protocol) #:aliases '(racket/bool)))
  ;; Also deny the installed copy, so collection aliases cannot fall back to it.
  (set! forbidden (append (map (lambda (path) (simplify-path (build-path repo path)))
                               '("pkgs/webracket/bool.rkt" "pkgs/webracket/compiled/bool_rkt.zo")) forbidden))
  (set! q (compile! "q" 'artifact-fixture/q q-text core (list protocol)))
  (set! p (compile! "p" 'artifact-fixture/p p-text core (list protocol q) #:aliases '(public-fixture/p)))
  (set! r (compile! "r" 'artifact-fixture/r r-text core (list protocol q bool)))
  (set! main (compile! "main" 'app/main main-text core (list protocol q p r) #f))
  (define linked (link! "mixed-providers" 'app/main core (list protocol bool q p r main)))
  (check-equal? (hash-ref linked 'modules)
                '("module-protocol" "artifact-fixture/q" "artifact-fixture/p" "webracket/bool" "artifact-fixture/r" "app/main"))
  (check-run! linked original-output)
  ;; The collection does not exist in Racket, and its full interface includes
  ;; exports that no current application happens to use.
  (check-not-false (assoc 'unused (hash-ref (read-module-interface q) 'exports))))

(test-case "repro: provider implementation edits preserve the core ABI and rebuild only that provider"
  (define previous (map (lambda (path) (read-module-interface path)) (list core q p r main)))
  (define consumers (map (lambda (path) (file->bytes (artifact-binary-path path (read-module-interface path))))
                         (list p r main)))
  (set! q (compile! "q" 'artifact-fixture/q (string-replace q-text "(+ answer 1)" "(+ answer 2)") core (list protocol)))
  (check-equal? (hash-ref (read-module-interface q) 'interface-hash) (hash-ref (cadr previous) 'interface-hash))
  (check-not-equal? (hash-ref (read-module-interface q) 'wasm-hash) (hash-ref (cadr previous) 'wasm-hash))
  (check-equal? (hash-ref (last operations) 'compilations) 1)
  (set! p (compile! "p" 'artifact-fixture/p p-text core (list protocol q) #:aliases '(public-fixture/p)))
  (check-equal? (hash-ref (last operations) 'compilations) 0)
  (set! r (compile! "r" 'artifact-fixture/r r-text core (list protocol q bool)))
  (check-equal? (hash-ref (last operations) 'compilations) 0)
  (set! main (compile! "main" 'app/main main-text core (list protocol q p r) #f))
  (check-equal? (hash-ref (last operations) 'compilations) 0)
  (check-equal? (map (lambda (path) (file->bytes (artifact-binary-path path (read-module-interface path))))
                     (list p r main)) consumers)
  (check-equal? (read-module-interface core) (car previous))
  (define-values (regenerated-core _protocol) (prepare! "core-after-provider-edit" #f))
  (check-equal? (hash-ref (read-module-interface regenerated-core) 'runtime-abi)
                (hash-ref (car previous) 'runtime-abi))
  (check-equal? (hash-ref (read-module-interface regenerated-core) 'wasm-hash)
                (hash-ref (car previous) 'wasm-hash))
  (check-run! (link! "body-edit" 'app/main core (list protocol bool q p r main)) changed-output))

(test-case "unrelated provider catalogs do not invalidate consumers or run unreachable initializers"
  (define extra (compile! "extra" 'artifact-fixture/extra
                          "#lang webracket/base\n(provide amount)\n(js-log \"extra-init\")\n(define amount 2)\n"
                          core (list protocol)))
  (set! main (compile! "main" 'app/main main-text core (list protocol q p r extra bool) #f))
  (check-equal? (hash-ref (last operations) 'compilations) 0)
  (check-run! (link! "unreachable-provider" 'app/main core (list protocol bool q p r main extra)) changed-output)
  ;; A new private dependency changes Q's initialization graph, not its ABI.
  (define before (read-module-interface q))
  (define edited (string-replace (string-replace q-text "(provide answer" "(require artifact-fixture/extra)\n(provide answer")
                                 "(+ answer 1)" "(+ answer amount)"))
  (define q-extra (compile! "q-extra" 'artifact-fixture/q edited core (list protocol extra)))
  (check-equal? (hash-ref before 'interface-hash) (hash-ref (read-module-interface q-extra) 'interface-hash))
  (check-run! (link! "private-dependency" 'app/main core (list protocol extra bool q-extra p r main))
              (string-append "extra-init\n" changed-output)))

(test-case "missing interfaces, exports, syntax exports, and expansion-time dependencies fail explicitly"
  (check-exn #rx"collection import has no runtime interface"
             (lambda () (compile! "missing" 'app/main main-text core (list protocol q p) #f)))
  (check-exn #rx"not included|not in|missing"
             (lambda () (compile! "missing-export" 'app/bad
                                   "#lang webracket/base\n(require (only-in artifact-fixture/q missing))\n"
                                   core (list protocol q) #f)))
  (check-exn #rx"syntax exports"
             (lambda () (compile! "syntax-export" 'artifact-fixture/syntax
                                   "#lang webracket/base\n(provide example)\n(define-syntax-rule (example) 1)\n"
                                   core (list protocol))))
  (check-exn #rx"expansion-time dependencies"
             (lambda () (compile! "syntax-import" 'app/bad
                                   "#lang webracket/base\n(require (for-syntax artifact-fixture/q))\n"
                                   core (list protocol q) #f))))

(test-case "collection substitution aliases resolve to a canonical provider before filesystem lookup"
  ;; The existing source reader rewrites racket/function to webracket/function.
  ;; The artifact catalog must route both spellings to the explicitly supplied ID.
  (define function
    (compile! "function-alias" 'artifact-fixture/function
              "#lang racket/base\n(provide identity)\n(define (identity x) x)\n"
              core (list protocol) #:aliases '(racket/function)))
  (define consumer
    (compile! "function-user" 'app/function-user
              "#lang webracket/base\n(require racket/function)\n(js-log (identity 123))\n"
              core (list protocol function) #f))
  (check-run! (link! "function-alias-link" 'app/function-user core (list protocol function consumer))
              "123\n#<void>\n"))

(test-case "linker rejects missing providers, ABI changes, duplicate identities, cycles, and binary damage"
  (check-exn #rx"missing module interface" (lambda () (link! "missing-link" 'app/main core (list protocol q p r main))))
  (define changed (compile! "changed-export" 'artifact-fixture/q
                            (string-replace q-text "answer bump! unused" "answer bump!") core (list protocol)))
  (check-exn #rx"dependency interface mismatch"
             (lambda () (link! "stale-interface" 'app/main core (list protocol bool changed p r main))))
  (check-exn #rx"conflicting module identity" (lambda () (link! "duplicate-id" 'app/main core (list q changed main))))
  (define damaged (transfer! q (build-path store "damaged") #t))
  (define descriptor (read-module-interface damaged))
  (write-module-interface! damaged (hash-set descriptor 'runtime-abi "different"))
  (check-exn #rx"incompatible runtime ABI" (lambda () (link! "bad-abi" 'artifact-fixture/q core (list damaged protocol))))
  (write-module-interface! damaged (hash-set descriptor 'initializations '(artifact-fixture/q)))
  (check-exn #rx"module dependency cycle" (lambda () (link! "cycle" 'artifact-fixture/q core (list damaged protocol))))
  (write-module-interface! damaged descriptor)
  (display-to-file "damage" (artifact-binary-path damaged descriptor) #:exists 'append)
  (check-exn #rx"binary digest mismatch" (lambda () (link! "bad-binary" 'artifact-fixture/q core (list damaged protocol)))))

(test-case "browser providers compile from interfaces and link with dependency sources unavailable"
  (define-values (browser-core browser-protocol) (prepare! "core-browser" #t))
  (define b (compile! "browser-bool" 'webracket/bool bool-text browser-core (list browser-protocol) #t #t #:aliases '(racket/bool)))
  (define bq (compile! "browser-q" 'artifact-fixture/q q-text browser-core (list browser-protocol) #t #t))
  (define bp (compile! "browser-p" 'artifact-fixture/p p-text browser-core (list browser-protocol bq) #t #t #:aliases '(public-fixture/p)))
  (define br (compile! "browser-r" 'artifact-fixture/r r-text browser-core (list browser-protocol bq b) #t #t))
  (define bm (compile! "browser-main" 'app/main main-text browser-core (list browser-protocol bq bp br) #f #t))
  (define linked (link! "browser-link" 'app/main browser-core (list browser-protocol b bq bp br bm)))
  (display-to-file (hash-ref linked 'host) (build-path work "browser-path.txt")))

(call-with-output-file (build-path work "results.json")
  (lambda (out) (write-json (hasheq 'operations operations) out)))
(printf "Independent provider regression evidence: ~a\n" work)
