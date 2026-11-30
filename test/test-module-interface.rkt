#lang racket
(require json rackunit racket/runtime-path)
(define-runtime-path repo "..")
(define-runtime-path fixtures "repro-safari-loader")
(define-runtime-path checker "check-module-interface.mjs")
(define work (make-temporary-file "module-interface-~a" 'directory (build-path repo "local")))

;; invoke : path-string? list? -> (values integer? string? string?)
;;   Capture the exact native/JavaScript assertion results.
(define (invoke executable arguments)
  (define out (open-output-string))
  (define err (open-output-string))
  (define status
    (parameterize ([current-output-port out] [current-error-port err])
      (apply system*/exit-code executable (map ~a arguments))))
  (values status (get-output-string out) (get-output-string err)))

(test-case "interface byte reader and native Wasm start/GC regressions"
  (for ([name '(numeric gc)])
    (define-values (status out err)
      (invoke (find-executable-path "wasm-tools")
              (list "parse" (build-path fixtures (format "~a.wat" name))
                    "-o" (build-path work (format "~a.wasm" name)))))
    (check-equal? status 0 (string-append out err)))
  (define-values (status out err) (invoke (find-executable-path "node") (list "--test-reporter=tap" checker work)))
  (display-to-file (string-append out err) (build-path work "node-tests.log"))
  (check-equal? status 0 (string-append out err))
  (check-regexp-match #rx"# fail 0" out)
  (display out))

(define helper (file->string (build-path repo "pkgs/webracket-lib/compiler/runtime-js/module-interface.js")))
(display-to-file
 (string-append
  "<!doctype html><html><head><meta charset='utf-8'></head><body><script type='module'>\n"
  helper
  "\nconsole.info('WebRacket browser runtime starting');\n"
  "for (const name of ['numeric', 'gc']) {\n"
  " const bytes = await (await fetch(name+'.wasm')).arrayBuffer();\n"
  " const module = await WebAssembly.compile(bytes);\n"
  " try { WebAssembly.Module.exports(module); } catch (error) {\n"
  "  if (name !== 'gc' || !error.message.includes('unable to produce export descriptors')) throw error;\n"
  " }\n"
  " const reflect = WebAssembly.Module.exports;\n"
  " WebAssembly.Module.exports = () => { throw new Error('forced reflection failure'); };\n"
  " try { checkModuleInterface(bytes, 'test', name); } finally { WebAssembly.Module.exports = reflect; }\n"
  " await WebAssembly.instantiate(module);\n"
  " console.log(name + ' interface and initialization passed');\n"
  "}\nconsole.log('module-interface-ok');\n</script></body></html>\n")
 (build-path work "index.html"))
(call-with-output-file (build-path work "results.json")
  (lambda (out)
    (write-json (hasheq 'browsers
      (list (hasheq 'case "numeric-and-gc-interface" 'host (path->string (build-path work "index.html"))
                    'expected '("numeric interface and initialization passed" "gc interface and initialization passed" "module-interface-ok")
                    'wasmRequests 2))) out)))
(printf "RESULTS ~a\n" (build-path work "results.json"))
