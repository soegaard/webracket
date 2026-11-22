#lang racket/base

(require file/sha1 json rackunit racket/file racket/list racket/path racket/port
         racket/runtime-path racket/string racket/system)

(define-runtime-path repo "..")
(define-runtime-path fixtures "separate-modules")
(define racket-bin (find-system-path 'exec-file))
(define node-bin (find-executable-path "node"))
(define work (make-temporary-file "separate-modules-regression-~a" 'directory
                                  (build-path repo "local")))
(define dest (build-path work "out"))
(define main (build-path work "main.rkt"))
(define counter (build-path work "counter.rkt"))
(define main-text (file->string (build-path fixtures "main.rkt")))
(define counter-text (file->string (build-path fixtures "counter.rkt")))
(display-to-file main-text main)
(display-to-file counter-text counter)
(define reports '())

;; invoke : path? (listof string?) -> (values integer? string? string?)
;;   Capture actual process output so a zero exit code cannot hide wrong results.
(define (invoke executable args)
  (define out (open-output-string))
  (define err (open-output-string))
  (define status
    (parameterize ([current-directory repo]
                   [current-output-port out] [current-error-port err])
      (apply system*/exit-code executable args)))
  (values status (get-output-string out) (get-output-string err)))

;; compile! : string? [boolean?] -> hash?
;;   Save diagnostics and read the independent module build counters.
(define (compile! label [browser? #f])
  (define-values (status out err)
    (invoke racket-bin
            (list "-y" "pkgs/webracket-lib/compiler/separate-modules.rkt"
                  (if browser? "--browser" "--node")
                  "--provider-cache-dir" (path->string (build-path work "providers"))
                  "--runtime-provider-cache-dir" (path->string (build-path work "runtime"))
                  "--dest" (path->string dest) (path->string main))))
  (display-to-file (string-append out err) (build-path work (string-append label ".log")))
  (unless (zero? status) (error 'compile! "~a failed: ~a~a" label out err))
  (check-equal? err "")
  (define report (call-with-input-file (build-path dest "main.modules.json") read-json))
  (set! reports (append reports (list (hash-set report 'case label))))
  (printf "~a: ~a ms; ~a\n" label (hash-ref report 'milliseconds)
          (for/list ([row (in-list (hash-ref report 'modules))])
            (list (hash-ref row 'module) (hash-ref row 'compilations))))
  report)

;; row : hash? string? -> hash?
;;   Select a module by its source identity, independent of generated names.
(define (row report name)
  (for/first ([item (in-list (hash-ref report 'modules))]
              #:when (equal? (hash-ref item 'module) name)) item))

;; check-rebuilt : hash? (listof string?) -> void?
;;   Assert both compilation and assembly work for every module in a build.
(define (check-rebuilt report rebuilt)
  (for ([item (in-list (hash-ref report 'modules))])
    (define changed? (and (member (hash-ref item 'module) rebuilt) #t))
    (check-equal? (hash-ref item 'cacheHit) (not changed?))
    (check-equal? (hash-ref item 'compilations) (if changed? 1 0))
    (check-equal? (hash-ref item 'assemblies) (if changed? 1 0))
    (unless changed? (check-equal? (hash-ref item 'lowerings) 0))))

;; check-reused : hash? hash? string? -> void?
;;   Confirm byte identity and interface identity independently of cache status.
(define (check-reused before after name)
  (for ([field (in-list '(key wasmHash interface bytes))])
    (check-equal? (hash-ref (row before name) field) (hash-ref (row after name) field))))

(define trace-runner (build-path work "trace.mjs"))
(display-to-file
 #<<JS
import fs from 'node:fs';
import {pathToFileURL} from 'node:url';
const modules = [];
const original = WebAssembly.instantiate.bind(WebAssembly);
WebAssembly.instantiate = async (module, imports) => {
  const instance = await original(module, imports);
  modules.push({imports: WebAssembly.Module.imports(module), exports: WebAssembly.Module.exports(module)});
  const exports = {...instance.exports};
  if (exports.initialize) {
    const initialize = exports.initialize;
    exports.initialize = () => { initialize(); initialize(); };
  }
  return {exports};
};
await import(pathToFileURL(process.argv[2]).href);
fs.writeFileSync(process.argv[3], JSON.stringify(modules));
JS
 trace-runner)

;; run! : integer? integer? [string?] -> void?
;;   Check live state, immutable imports, callbacks, exceptions, and init-once.
(define (run! increment implementation [marker "separate-modules-ok"])
  (define-values (status out err)
    (invoke node-bin
            (map path->string
                 (list trace-runner (build-path dest "main.js") (build-path work "trace.json")))))
  (check-equal? status 0 err)
  (check-equal? err "")
  (check-equal? out (format "counter-init\nmain-init\n~a\n~a\n~a\n#<void>\n"
                           increment implementation marker))
  (define modules (call-with-input-file (build-path work "trace.json") read-json))
  (check-equal? (length modules) 4) ; core, shared libraries, counter, main
  (check-true (ormap (lambda (i) (equal? (hash-ref i 'module) "module/counter"))
                     (hash-ref (last modules) 'imports)))
  ;; Eight declared cells, including unused-export; ignore runtime/debug exports.
  (check-equal? (length (filter (lambda (e)
                                 (and (equal? (hash-ref e 'kind) "global")
                                      (string-prefix? (hash-ref e 'name) "wr-unit-")))
                               (hash-ref (list-ref modules 2) 'exports))) 8))

(test-case "two independent modules retain live interfaces across rebuilds"
  (define cold (compile! "cold"))
  (check-rebuilt cold '("library" "counter" "main"))
  (run! 1 100)
  (define original-main (file->bytes (build-path dest "main.wasm")))
  (define main-mtime (file-or-directory-modify-seconds (build-path dest "main.wasm")))
  (define warm (compile! "warm"))
  (check-rebuilt warm '())
  (for ([name (in-list '("library" "counter" "main"))]) (check-reused cold warm name))
  (run! 1 100)
  (define edited-counter
    (string-replace (string-replace counter-text "(+ n 1)" "(+ n 2)")
                    "implementation-value 100" "implementation-value 200"))
  (display-to-file edited-counter counter #:exists 'replace)
  (define changed (compile! "counter-body"))
  (check-rebuilt changed '("counter"))
  (check-reused cold changed "main")
  (check-reused cold changed "library")
  (check-equal? (file->bytes (build-path dest "main.wasm")) original-main)
  (check-equal? (file-or-directory-modify-seconds (build-path dest "main.wasm")) main-mtime)
  (check-equal? (hash-ref (row cold "counter") 'interface)
                (hash-ref (row changed "counter") 'interface))
  (run! 2 200)
  (display-to-file (string-replace main-text "separate-modules-ok" "main-edited-ok")
                   main #:exists 'replace)
  (define changed-main (compile! "main-body"))
  (check-rebuilt changed-main '("main"))
  (check-reused changed changed-main "counter")
  (check-reused changed changed-main "library")
  (run! 2 200 "main-edited-ok")
  (display-to-file (string-replace edited-counter "adjust" "private-step")
                   counter #:exists 'replace)
  (define renamed (compile! "private-rename"))
  (check-rebuilt renamed '("counter"))
  (check-reused changed-main renamed "main")
  (run! 2 200 "main-edited-ok")
  (display-to-file
   (string-append (string-replace edited-counter "adjust" "private-step")
                  "\n(define (another-private-helper x) (+ x 9))\n")
   counter #:exists 'replace)
  (define added (compile! "private-addition"))
  (check-rebuilt added '("counter"))
  (check-reused renamed added "main")
  (check-equal? (hash-ref (row renamed "counter") 'interface)
                (hash-ref (row added "counter") 'interface))
  (run! 2 200 "main-edited-ok")
  (define browser (compile! "browser" #t))
  (check-rebuilt browser '("library" "counter" "main"))
  ;; Keep the successful browser output available for the separate smoke runner.
  (display-to-file (path->string (build-path dest "main.html")) (build-path work "browser-path.txt"))
  ;; An obsolete binary is rejected before any module initialization takes place.
  (define invalid-host (build-path dest "invalid.js"))
  (display-to-file
   (string-replace (file->string (build-path dest "main.js"))
                   (hash-ref (row added "counter") 'interface) "wrong-interface")
   invalid-host)
  (define-values (bad-status bad-out bad-err) (invoke node-bin (list (path->string invalid-host))))
  (check-not-equal? bad-status 0)
  (check-equal? bad-out "")
  (check-true (string-contains? bad-err "Incompatible WebRacket module interface: module/counter"))
  ;; Removing a consumed export must invalidate interface validation, even with
  ;; an otherwise reusable main binary and its previous extraction cache.
  (display-to-file (string-replace edited-counter "shared get-shared apply-from-module"
                                  "shared apply-from-module") counter #:exists 'replace)
  (check-exn #rx"get-shared" (lambda () (compile! "removed-export")))
  (display-to-file counter-text counter #:exists 'replace)
  (display-to-file (string-append main-text "\n(require (for-syntax \"counter.rkt\"))\n")
                   main #:exists 'replace)
  (check-exn #rx"expansion-time dependencies" (lambda () (compile! "phase-dependency")))
  (display-to-file main-text main #:exists 'replace)
  (display-to-file (string-append counter-text "\n(require \"main.rkt\")\n")
                   counter #:exists 'replace)
  (check-exn #rx"cycle" (lambda () (compile! "dependency-cycle")))
  (display-to-file counter-text counter #:exists 'replace))

(call-with-output-file (build-path work "results.json")
  (lambda (out) (write-json (hasheq 'builds reports) out)))
(printf "Separate-module regression artifacts: ~a\n" work)
