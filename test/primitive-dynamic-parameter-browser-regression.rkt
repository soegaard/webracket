#lang racket

(require json rackunit racket/runtime-path
         "support/primitive-dynamic-parameter-cases.rkt")

(define-runtime-path repo "..")
(define work
  (simplify-path (make-temporary-file "primitive-dynamic-parameter-browser-~a" 'directory (build-path repo "local"))))
(define source (build-path work "main.rkt"))
(define browsers '())

(call-with-output-file source
  (lambda (out)
    (displayln "#lang webracket/base" out)
    (writeln dynamic-parameter-library-definition out)
    (writeln `(displayln (list 'scoped-printer ,dynamic-parameter-consumer-check)) out)))

;; build-browser! : symbol? (listof path-string?) -> void?
;;   Build through the CLI and record the actual console and Wasm expectations.
(define (build-browser! mode flags)
  (define dest (build-path work (symbol->string mode)))
  (define out (open-output-string))
  (define err (open-output-string))
  (define status
    (parameterize ([current-directory repo] [current-output-port out] [current-error-port err])
      (apply system*/exit-code (find-system-path 'exec-file)
             (append (list "-y" (build-path repo "webracket.rkt") "--browser" "--enable-simplify"
                           "--strip-wasm-names" "--dest" dest)
                     flags (list source)))))
  (define stdout (get-output-string out))
  (define stderr (get-output-string err))
  (display-to-file (string-append stdout stderr) (build-path work (format "~a.log" mode)))
  (check-equal? status 0 (string-append stdout stderr))
  (define host (build-path dest "main.html"))
  (check-true (file-exists? host))
  (define wasm-count (count (lambda (path) (equal? (path-get-extension path) #".wasm")) (directory-list dest)))
  (check-true (positive? wasm-count))
  (define expected (format "~s\n#<void>" (list 'scoped-printer dynamic-parameter-consumer-expected)))
  (set! browsers
        (cons (hasheq 'case (format "scoped-printer-~a" mode) 'host (path->string host)
                      'expected (list expected) 'wasmRequests wasm-count)
              browsers)))

(define cache-flags
  (list "--provider-cache-dir" (build-path work "providers")
        "--runtime-provider-cache-dir" (build-path work "runtime")))
(for ([flag '("--no-split-runtime" "--split-runtime")] [mode '(combined split)])
  (test-case (format "~a browser printer uses its scoped parameterization" mode)
    (build-browser! mode (cons flag cache-flags))))

(test-case "separate browser printer uses its scoped parameterization"
  (build-browser! 'separate
                  (list "--separate-modules" "--project-root" work "--prefix" "dynamic-parameters"
                        "--artifact-cache" (build-path work "artifacts") "--jobs" "1")))

(call-with-output-file (build-path work "results.json")
  (lambda (out) (write-json (hasheq 'browsers (reverse browsers)) out)))
(printf "RESULTS ~a\n" (build-path work "results.json"))
