#lang racket/base

(require file/sha1
         json
         rackunit
         racket/file
         racket/list
         racket/path
         racket/port
         racket/runtime-path
         racket/string
         racket/system)

(define-runtime-path repo-root "..")
(define-runtime-path fixture "repro-provider-module-boundary.rkt")
(define-runtime-path ffi-fixture "repro-js-array-value-results.rkt")
(define racket-bin (find-system-path 'exec-file))
(define node-bin (find-executable-path "node"))
(define local-root (build-path repo-root "local"))
(make-directory* local-root)
(define work (make-temporary-file "provider-module-regression-~a" 'directory local-root))
(define source (build-path work "source.rkt"))
(define source-text (file->string fixture))
(display-to-file source-text source #:exists 'replace)

;; invoke : path-string? (listof string?) -> (values integer? string? string?)
;;   Capture the actual output of a compiler or generated host invocation.
(define (invoke executable args)
  (define out (open-output-string))
  (define err (open-output-string))
  (define status
    (parameterize ([current-directory repo-root]
                   [current-output-port out]
                   [current-error-port err])
      (apply system*/exit-code executable args)))
  (values status (get-output-string out) (get-output-string err)))

;; compile! : string? (listof string?) -> (values path? string?)
;;   Compile with stage timings, preventing a whole-output cache from hiding work.
(define (compile! label flags)
  (define dest (build-path work label))
  (define-values (status out err)
    (invoke racket-bin
            (append (list "-y" (path->string (build-path repo-root "webracket.rkt"))
                          "--timings" "--no-frontend-cache"
                          "--provider-cache-dir" (path->string (build-path work "providers"))
                          "--runtime-provider-cache-dir" (path->string (build-path work "runtime"))
                          "--dest" (path->string dest))
                    flags (list (path->string source)))))
  (display-to-file (string-append out err) (build-path work (string-append label ".log")))
  (check-equal? status 0 (string-append label "\n" out err))
  (check-equal? err "")
  (values dest out))

;; sidecars : path? string? -> (listof path?)
;;   Find the emitted Wasm artifacts for one content-addressed module kind.
(define (sidecars dest prefix)
  (filter (lambda (p)
            (define name (path->string (file-name-from-path p)))
            (and (string-prefix? name prefix) (string-suffix? name ".wasm")))
          (directory-list dest #:build? #t)))

;; artifact : path? string? -> pair?
;;   Record a sidecar's identity and byte hash for reuse assertions.
(define (artifact dest prefix)
  (define files (sidecars dest prefix))
  (check-equal? (length files) 1)
  (define path (car files))
  (cons (file-name-from-path path) (call-with-input-file path sha1)))

(define trace-runner (build-path work "trace.mjs"))
(display-to-file
 #<<JS
import fs from 'node:fs';
import {pathToFileURL} from 'node:url';
const events = [];
const modules = [];
const original = WebAssembly.instantiate.bind(WebAssembly);
WebAssembly.instantiate = async (module, imports) => {
  const instance = await original(module, imports);
  modules.push(WebAssembly.Module.imports(module));
  const exports = {...instance.exports};
  for (const name of Object.keys(exports)) {
    if (name === 'entry' || name === 'initialize' ||
        name.startsWith('$initialize-split-runtime-') ||
        name === '$initialize-unsafe-ffi-primitive-table') {
      const f = exports[name];
      exports[name] = (...args) => { events.push(name); return f(...args); };
    }
  }
  return {exports};
};
await import(pathToFileURL(process.argv[2]).href);
fs.writeFileSync(process.argv[3], JSON.stringify({events, modules}));
JS
 trace-runner)

;; run! : path? string? boolean? -> void?
;;   Verify exact output, imports, and initialization order in actual Wasm execution.
(define (run! dest expected separate?)
  (define trace (build-path dest "trace.json"))
  (define-values (status out err)
    (invoke node-bin (map path->string (list trace-runner (build-path dest "source.js") trace))))
  (check-equal? status 0 (string-append out err))
  (check-equal? out (string-append expected "\n#<void>\n"))
  (check-equal? err "")
  (when separate?
    (define data (call-with-input-file trace read-json))
    (check-equal? (hash-ref data 'events)
                  '("$initialize-split-runtime-before-constants!"
                    "$initialize-split-runtime-constants!"
                    "$initialize-split-runtime-after-constants!"
                    "$initialize-unsafe-ffi-primitive-table"
                    "$initialize-split-runtime-after-ffi!"
                    "initialize" "entry"))
    (define imports (hash-ref data 'modules))
    (check-equal? (length imports) 3)
    (check-true (ormap (lambda (i) (equal? (hash-ref i 'module) "core")) (cadr imports)))
    (check-true (ormap (lambda (i) (equal? (hash-ref i 'module) "provider")) (caddr imports))))
  (printf "verified ~a: ~s\n" (file-name-from-path dest) out))

(test-case "provider binary survives unchanged and application-only rebuilds"
  (define flags '("--split-runtime-provider-module"))
  (define-values (cold cold-log) (compile! "cold" flags))
  (run! cold "provider-module-ok" #t)
  (check-true (string-contains? cold-log "split-runtime-provider:assemble-wasm"))
  (define provider (artifact cold "webracket-providers-"))
  (define core (artifact cold "webracket-runtime-"))
  (for ([label (in-list '("warm" "edited"))])
    (when (equal? label "edited")
      (display-to-file (string-replace source-text "provider-module-ok" "provider-module-edited-ok")
                       source #:exists 'replace))
    (define-values (dest log) (compile! label flags))
    (run! dest (if (equal? label "edited") "provider-module-edited-ok" "provider-module-ok") #t)
    (check-equal? (artifact dest "webracket-providers-") provider)
    (check-equal? (artifact dest "webracket-runtime-") core)
    (check-true (string-contains? log "split-runtime-provider:materialize-wasm-hit"))
    (check-false (string-contains? log "split-runtime-provider:assemble-wasm"))
    (check-false (string-contains? log "provider-fragment-read-wat")))
  (check-not-equal? (call-with-input-file (build-path cold "source.wasm") sha1)
                    (call-with-input-file (build-path work "edited" "source.wasm") sha1)))

(for ([flags (in-list '(("--split-runtime")
                        ("--no-split-runtime")
                        ("--split-runtime-provider-runtime")))]
      [label (in-list '("default" "monolithic" "merged"))])
  (test-case label
    (display-to-file source-text source #:exists 'replace)
    (define-values (dest log) (compile! label flags))
    (run! dest "provider-module-ok" #f)
    (check-equal? (sidecars dest "webracket-providers-") '())))

(for ([ffi-flags (in-list '(() ("--no-split-runtime-ffi-module")))]
      [label (in-list '("ffi-sidecar" "ffi-core"))])
  (test-case label
    (display-to-file (file->string ffi-fixture) source #:exists 'replace)
    (define-values (dest log)
      (compile! label (cons "--split-runtime-provider-module" ffi-flags)))
    (run! dest "array-value-results-ok" #f)
    (check-equal? (length (sidecars dest "webracket-providers-")) 1)
    (check-equal? (length (sidecars dest "webracket-ffi-"))
                  (if (null? ffi-flags) 1 0))))

(test-case "whole-output cache restores the provider artifact too"
  (display-to-file source-text source #:exists 'replace)
  (define dest (build-path work "output-cache"))
  (define args
    (list "-y" (path->string (build-path repo-root "webracket.rkt"))
          "-v" "--split-runtime-provider-module"
          "--provider-cache-dir" (path->string (build-path work "providers"))
          "--runtime-provider-cache-dir" (path->string (build-path work "runtime"))
          "--dest" (path->string dest) (path->string source)))
  (define-values (status out err) (invoke racket-bin args))
  (check-equal? status 0 (string-append out err))
  (define provider (artifact dest "webracket-providers-"))
  (delete-directory/files dest)
  (define-values (status* out* err*) (invoke racket-bin args))
  (check-equal? status* 0 (string-append out* err*))
  (check-true (string-contains? err* "compiled output cache hit:"))
  (check-equal? (artifact dest "webracket-providers-") provider)
  (run! dest "provider-module-ok" #t))

(test-case "incompatible provider-module options fail explicitly"
  (for ([flag (in-list '("--no-split-runtime" "--split-runtime-core-only"
                         "--split-runtime-provider-runtime"))])
    (define-values (status out err)
      (invoke racket-bin
              (list "-y" (path->string (build-path repo-root "webracket.rkt"))
                    "--split-runtime-provider-module" flag
                    "--provider-cache-dir" (path->string (build-path work "providers"))
                    "--runtime-provider-cache-dir" (path->string (build-path work "runtime"))
                    "--dest" (path->string (build-path work "invalid"))
                    (path->string source))))
    (check-not-equal? status 0)
    (check-true (regexp-match? #rx"provider-module.*(requires|cannot be combined)" err))))

(printf "Provider module regression artifacts: ~a\n" work)
