#lang racket

(require json rackunit racket/runtime-path
         "../pkgs/webracket-lib/compiler/module-artifact.rkt")

(define-runtime-path repo "..")
(define-runtime-path fixtures "separate-modules")
(define work (make-temporary-file "module-artifacts-~a" 'directory (build-path repo "local")))
(define racket-bin (find-system-path 'exec-file))
(define node-bin (find-executable-path "node"))
(define compiler (build-path repo "pkgs/webracket-lib/compiler/compile-module.rkt"))
(define linker (build-path repo "pkgs/webracket-lib/compiler/link-modules.rkt"))
(define worker (build-path repo "test/module-artifact-worker.rkt"))
(define measurements '())
(define forbidden '())
(define descriptors (make-hasheq))
(define artifact-store (build-path work "artifacts"))
(make-directory* artifact-store)
(define trace-runner (build-path work "repeat-initialize.mjs"))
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
 trace-runner)

;; invoke : path? list? -> (values integer? string? string?)
;;   Capture complete process output, not just a shell success status.
(define (invoke executable args)
  (define out (open-output-string))
  (define err (open-output-string))
  (define status
    (parameterize ([current-directory repo] [current-output-port out] [current-error-port err])
      (apply system*/exit-code executable (map (lambda (v) (if (path? v) (path->string v) v)) args))))
  (values status (get-output-string out) (get-output-string err)))

;; operation! : string? path? list? -> hash?
;;   Run each compilation/link in a new process and preserve its actual diagnostics.
(define (operation! label tool args)
  (define denial (build-path work (string-append label ".denied.rktd")))
  (call-with-output-file denial (lambda (out) (write (map path->string forbidden) out))
                         #:exists 'replace)
  (define started (current-inexact-milliseconds))
  (define-values (status out err) (invoke racket-bin (append (list "-y" worker tool denial) args)))
  (define elapsed (- (current-inexact-milliseconds) started))
  (display-to-file (string-append out err) (build-path work (string-append label ".log")) #:exists 'replace)
  (unless (zero? status) (error 'operation! "~a: ~a~a" label out err))
  (check-equal? err "")
  (define report (string->jsexpr out))
  (set! measurements (append measurements (list (hash-set* report 'case label 'wallMilliseconds elapsed))))
  (printf "~a: ~a ms (process ~a ms)\n" label (hash-ref report 'milliseconds) elapsed)
  report)

;; transfer! : path? path? boolean? -> path?
;;   Copy the public package alone; no source, report cache, WAT, or .zo travels.
(define (transfer! interface directory binary?)
  (make-directory* directory)
  (define descriptor (read-module-interface interface))
  (define target (build-path directory (file-name-from-path interface)))
  (copy-file interface target #t)
  (when binary?
    (for ([field (in-list (if (eq? (hash-ref descriptor 'kind) 'runtime) '(wasm core) '(wasm)))])
      (copy-file (artifact-binary-path interface descriptor field)
                 (build-path directory (hash-ref descriptor field)) #t)))
  target)

;; prepare! : string? boolean? -> path?
;;   Prepare the core/library once, and deny access to its build tree afterward.
(define (prepare! label browser? [text #f]) ; Default: exception-handler profile.
  (define directory (build-path work label))
  (make-directory* directory)
  (define profile (build-path directory "profile.rkt"))
  (if text
      (display-to-file text profile)
      (copy-file (build-path fixtures "runtime-profile.rkt") profile))
  (define result
    (operation! label compiler
                (list (if browser? "--browser" "--node")
                      "--dest" (build-path directory "output")
                      "--provider-cache-dir" (build-path directory "host-cache")
                      "--runtime-provider-cache-dir" (build-path directory "core-cache")
                      "prepare-runtime" profile)))
  (define interface
    (transfer! (string->path (hash-ref result 'interface)) (build-path artifact-store label) #t))
  (set! forbidden (cons directory forbidden))
  interface)

;; compile! : string? symbol? string? path? (listof path?) boolean? -> path?
;;   Give a fresh process one source and interface-only copies of its dependencies.
(define (compile! label id text sdk dependencies [browser? #f]
                  #:poison-dependency? [poison? #f]) ; Defaults: Node, absent dependency files.
  (define directory (build-path work label))
  (make-directory* directory)
  (define source (build-path directory (string-append (last (string-split (symbol->string id) "/")) ".rkt")))
  (display-to-file text source)
  (define interfaces (build-path directory "interfaces"))
  (define sdk-copy (transfer! sdk (build-path interfaces "runtime") #f))
  (define dependency-copies
    (for/list ([dependency (in-list dependencies)]) (transfer! dependency interfaces #f)))
  (define saved-forbidden forbidden)
  (when poison?
    (define poison-source (build-path directory "counter.rkt"))
    (define poison-compiled (build-path directory "compiled"))
    (make-directory* poison-compiled)
    (display-to-file "#lang racket/base\n(begin-for-syntax (error 'poison \"dependency source was expanded\"))\n"
                     poison-source)
    (display-to-file "invalid bytecode" (build-path poison-compiled "counter_rkt.zo"))
    (set! forbidden (append (list poison-source poison-compiled) forbidden)))
  ;; Neither the original artifact store nor any previous build can be read.
  (set! forbidden (cons artifact-store forbidden))
  (define result
    (dynamic-wind
      void
      (lambda ()
        (operation! label compiler
                    (append (list (if browser? "--browser" "--node") "--module-id" (symbol->string id)
                                  "--runtime" sdk-copy "--dest" (build-path directory "output")
                                  "--provider-cache-dir" (build-path directory "host-cache")
                                  "--runtime-provider-cache-dir" (build-path directory "core-cache"))
                            (append-map (lambda (p) (list "--interface" p)) dependency-copies)
                            (list "compile" source))))
      (lambda () (set! forbidden saved-forbidden))))
  (check-equal? (hash-ref result 'compilations) 1)
  (check-equal? (hash-ref result 'assemblies) 1)
  (check-equal? (hash-ref result 'dependencyCompilations) 0)
  (define extracted (filter (lambda (event) (equal? (hash-ref event 'kind) "module"))
                             (hash-ref result 'extraction)))
  (check-equal? (map (lambda (e) (hash-ref e 'name)) extracted) (list (symbol->string id)))
  (check-equal? (map (lambda (e) (hash-ref e 'compilations)) extracted) '(1))
  (check-false (for/or ([p (in-directory directory)])
                 (regexp-match? #rx"webracket-runtime-.*[.]wasm$" p)))
  (define interface
    (transfer! (string->path (hash-ref result 'interface)) (build-path artifact-store label) #t))
  ;; Removing the only source ensures later operations cannot succeed by finding
  ;; an old source path. The guard also denies its extraction and compiler caches.
  (delete-file source)
  (set! forbidden (cons directory forbidden))
  (hash-set! descriptors label (read-module-interface interface))
  interface)

;; link! : string? symbol? path? (listof path?) -> hash?
;;   Link a relocated public artifact set with every producer tree denied.
(define (link! label root sdk dependencies)
  (define directory (build-path work label))
  (define inputs (build-path directory "inputs"))
  (define sdk-copy (transfer! sdk (build-path inputs "sdk") #t))
  (define copies
    (for/list ([dependency (in-list dependencies)] [i (in-naturals)])
      (transfer! dependency (build-path inputs (number->string i)) #t)))
  (define saved-forbidden forbidden)
  (set! forbidden (cons artifact-store forbidden))
  (define result
    (dynamic-wind void
      (lambda ()
        (operation! label linker
                    (append (list "--root" (symbol->string root) "--runtime" sdk-copy
                                  "--dest" (build-path directory "out")) copies)))
      (lambda () (set! forbidden saved-forbidden))))
  (for ([field '(sourceExtractions compilations assemblies)]) (check-equal? (hash-ref result field) 0))
  result)

;; check-run! : hash? string? -> void?
;;   Fail on any extra line, missing marker, diagnostic, or incorrect result.
(define (check-run! report expected)
  (define-values (status out err) (invoke node-bin (list trace-runner (hash-ref report 'host))))
  (check-equal? status 0 err)
  (check-equal? err "")
  (check-equal? out expected))

(define sdk #f)
(define counter #f)
(define main #f)
(define counter-text (file->string (build-path fixtures "counter.rkt")))
(define main-text (file->string (build-path fixtures "main.rkt")))
(define original-output "counter-init\nmain-init\n1\n100\nseparate-modules-ok\n#<void>\n")

(test-case "compile with dependency sources, bytecode, caches and binaries unavailable; link without sources"
  (set! sdk (prepare! "runtime-node" #f))
  (set! counter (compile! "counter-first" 'app/counter counter-text sdk '()))
  (set! main (compile! "main-first" 'app/main main-text sdk (list counter)))
  (check-run! (link! "first-link" 'app/main sdk (list counter main)) original-output)
  ;; Exactly the same artifact can be selected as root without recompiling it.
  (check-run! (link! "counter-as-root" 'app/counter sdk (list counter)) "counter-init\n#<void>\n"))

(test-case "present dependency source and bytecode cannot be used as a fallback"
  (define consumer (compile! "poisoned-dependency" 'app/main main-text sdk (list counter)
                             #:poison-dependency? #t))
  (check-run! (link! "poisoned-dependency-link" 'app/main sdk (list counter consumer)) original-output))

(test-case "implementation and private dependency edits rebuild only the producer"
  (define old-main (file->bytes (artifact-binary-path main (read-module-interface main))))
  (define main-time (file-or-directory-modify-seconds main))
  (define body-edit
    (compile! "counter-body-only" 'app/counter
              (string-replace (string-replace counter-text "(+ n 1)" "(+ n 2)")
                              "implementation-value 100" "implementation-value 200")
              sdk '()))
  (check-equal? (hash-ref (read-module-interface counter) 'interface-hash)
                (hash-ref (read-module-interface body-edit) 'interface-hash))
  (check-run! (link! "body-only-relink" 'app/main sdk (list body-edit main))
              "counter-init\nmain-init\n2\n200\nseparate-modules-ok\n#<void>\n")
  (define extra (compile! "new-private-dependency" 'app/extra
                          "#lang webracket/base\n(provide step)\n(define step 2)\n"
                          sdk '()))
  (define edited
    (string-replace
     (string-replace
      (string-replace counter-text "(provide current" "(require \"extra.rkt\")\n(provide current")
      "(+ n 1)" "(+ n step)")
     "implementation-value 100" "implementation-value 200"))
  (define changed (compile! "counter-edited" 'app/counter edited sdk (list extra)))
  (check-equal? (hash-ref (read-module-interface counter) 'interface-hash)
                (hash-ref (read-module-interface changed) 'interface-hash))
  (check-not-equal? (hash-ref (read-module-interface counter) 'wasm-hash)
                    (hash-ref (read-module-interface changed) 'wasm-hash))
  (check-run! (link! "relink-unchanged-main" 'app/main sdk (list extra changed main))
              "counter-init\nmain-init\n2\n200\nseparate-modules-ok\n#<void>\n")
  (check-equal? (file->bytes (artifact-binary-path main (read-module-interface main))) old-main)
  (check-equal? (file-or-directory-modify-seconds main) main-time)
  ;; Compile a second consumer without exposing the producer's implementation.
  (define other (compile! "second-application" 'app/other
                          "#lang webracket/base\n(require \"counter.rkt\")\n(js-log implementation-value)\n"
                          sdk (list counter)))
  (check-run! (link! "second-app-link" 'app/other sdk (list counter other)) "counter-init\n100\n#<void>\n"))

(test-case "reexports, rename-in, side-effect-only requires, diamond initialization and shared ports"
  (define shared (compile! "diamond-shared" 'app/shared
                           "#lang webracket/base\n(provide value bump!)\n(define value 0)\n(define (bump!) (set! value (+ value 1)))\n(displayln \"shared-port\")\n"
                           sdk '()))
  (define left (compile! "diamond-left" 'app/left
                         "#lang webracket/base\n(require \"shared.rkt\")\n(provide (rename-out [value alias]) bump!)\n(displayln \"left-port\")\n"
                         sdk (list shared)))
  (define right (compile! "diamond-right" 'app/right
                          "#lang webracket/base\n(require \"shared.rkt\")\n(displayln \"right-port\")\n"
                          sdk (list shared)))
  (define diamond
    (compile! "diamond-main" 'app/diamond
              "#lang webracket/base\n(require (rename-in \"left.rkt\" [alias n]) \"right.rkt\")\n(bump!)\n(unless (= n 1) (error 'diamond \"stale alias\"))\n(displayln \"diamond-ok\")\n"
              sdk (list shared left right)))
  (define linked (link! "diamond-link" 'app/diamond sdk (list shared left right diamond)))
  (check-equal? (hash-ref linked 'modules) '("app/shared" "app/left" "app/right" "app/diamond"))
  (check-run! linked "shared-port\nleft-port\nright-port\ndiamond-ok\n#<void>\n"))

(test-case "missing interfaces/exports and unsupported phase dependencies fail before code generation"
  (check-exn #rx"no opaque runtime interface"
             (lambda () (compile! "missing-interface" 'app/main main-text sdk '())))
  (check-exn #rx"missing|not included|not in"
             (lambda () (compile! "missing-export" 'app/bad
                                   "#lang webracket/base\n(require (only-in \"counter.rkt\" missing))\n"
                                   sdk (list counter))))
  (check-exn #rx"expansion-time dependencies"
             (lambda () (compile! "phase-import" 'app/bad
                                   "#lang webracket/base\n(require (for-syntax \"counter.rkt\"))\n"
                                   sdk (list counter)))))

(test-case "separate modules with the same export spelling retain distinct bindings"
  (define one (compile! "same-name-one" 'app/one
                        "#lang webracket/base\n(provide value)\n(define value 11)\n" sdk '()))
  (define two (compile! "same-name-two" 'app/two
                        "#lang webracket/base\n(provide value)\n(define value 22)\n" sdk '()))
  (define consumer
    (compile! "same-name-consumer" 'app/names
              "#lang webracket/base\n(require (prefix-in a: \"one.rkt\") (prefix-in b: \"two.rkt\"))\n(js-log (list a:value b:value))\n"
              sdk (list one two)))
  (check-run! (link! "same-name-link" 'app/names sdk (list one two consumer)) "(11 22)\n#<void>\n"))

(test-case "linker rejects missing modules, stale interfaces, ABI conflicts and changed binaries"
  (check-exn #rx"missing module interface" (lambda () (link! "missing-link-input" 'app/main sdk (list main))))
  (define changed (compile! "changed-public-interface" 'app/counter
                            (string-replace counter-text "implementation-value unused-export" "implementation-value")
                            sdk '()))
  (check-exn #rx"dependency interface mismatch"
             (lambda () (link! "stale-interface" 'app/main sdk (list changed main))))
  (check-exn #rx"conflicting module identity"
             (lambda () (link! "duplicate-id" 'app/main sdk (list counter changed main))))
  (define bad (transfer! counter (build-path artifact-store "tampered") #t))
  (define descriptor (read-module-interface bad))
  (write-module-interface! bad (hash-set descriptor 'runtime-abi "wrong-abi"))
  (check-exn #rx"incompatible runtime ABI"
             (lambda () (link! "bad-abi" 'app/counter sdk (list bad))))
  (write-module-interface! bad descriptor)
  (display-to-file "damage" (artifact-binary-path bad descriptor) #:exists 'append)
  (check-exn #rx"binary digest mismatch"
             (lambda () (link! "damaged-binary" 'app/counter sdk (list bad)))))

(test-case "unsupported cycles and mismatched binary interface markers are rejected"
  (define cycle
    (compile! "cycle-counter" 'app/counter
              (string-replace counter-text "(provide current" "(require \"main.rkt\")\n(provide current")
              sdk (list main)))
  (check-exn #rx"module dependency cycle"
             (lambda () (link! "cycle-link" 'app/main sdk (list cycle main))))
  (define renamed (transfer! counter (build-path artifact-store "renamed") #t))
  (write-module-interface! renamed (hash-set (read-module-interface renamed) 'id 'app/renamed))
  (check-exn #rx"binary interface marker mismatch"
             (lambda () (link! "wrong-marker" 'app/renamed sdk (list renamed)))))

(test-case "browser artifacts compile independently and link with sources unavailable"
  (define browser-sdk (prepare! "runtime-browser" #t))
  (define browser-counter (compile! "browser-counter" 'app/counter counter-text browser-sdk '() #t))
  (define browser-main (compile! "browser-main" 'app/main main-text browser-sdk (list browser-counter) #t))
  (define linked (link! "browser-link" 'app/main browser-sdk (list browser-counter browser-main)))
  (display-to-file (hash-ref linked 'host) (build-path work "browser-path.txt")))

(test-case "an explicitly prepared installed provider is reused from its interface"
  (define provider-sdk
    (prepare! "runtime-string" #f
              "#lang webracket/base\n(require racket/string)\n(string-contains? \"haystack\" \"stack\")\n"))
  (define consumer
    (compile! "prepared-provider-consumer" 'app/strings
              "#lang webracket/base\n(require racket/string)\n(unless (eq? (string-contains? \"haystack\" \"stack\") #t) (error 'provider \"wrong predicate result\"))\n(js-log \"provider-artifact-ok\")\n"
              provider-sdk '()))
  (check-run! (link! "prepared-provider-link" 'app/strings provider-sdk (list consumer))
              "provider-artifact-ok\n#<void>\n"))

(call-with-output-file (build-path work "results.json")
  (lambda (out) (write-json (hasheq 'operations measurements) out)))
(printf "Module artifact regression evidence: ~a\n" work)
