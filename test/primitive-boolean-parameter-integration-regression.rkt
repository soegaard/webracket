#lang racket

(require json rackunit racket/runtime-path
         "support/primitive-boolean-parameter-cases.rkt")

(define-runtime-path repo "..")
(define work
  (simplify-path (make-temporary-file "boolean-parameter-integration-~a" 'directory (build-path repo "local"))))
(define project (build-path work "print"))
(define print-source (build-path project "main.rkt"))
(make-directory project)
(call-with-output-file print-source
  (lambda (out)
    (displayln "#lang webracket/base" out)
    (writeln boolean-parameter-library-definition out)
    (writeln `(displayln (list 'print-policy ,boolean-parameter-consumer-check)) out)))

(define read-source (build-path work "read-policy.rkt"))
(call-with-output-file read-source
  (lambda (out)
    (writeln
     '(displayln
       (let ([old (read-accept-dot)])
         (dynamic-wind
          void
          (lambda ()
            (read-accept-dot #f)
            (let ([disabled?
                   (with-handlers ([exn:fail:read? (lambda (_) #t)])
                     (read (open-input-string "(a . b)"))
                     #f)])
              (read-accept-dot #t)
              (list 'reader-policy disabled?
                    (equal? (read (open-input-string "(a . b)")) '(a . b)))))
          (lambda () (read-accept-dot old)))))
     out)))

(define ordinary-cache-flags
  (list "--provider-cache-dir" (build-path work "providers")
        "--runtime-provider-cache-dir" (build-path work "runtime")))
(define browsers '())

;; invoke! : symbol? path? list? -> string?
;;   Capture the selected tool's output and check the status before inspecting results.
(define (invoke! label executable args)
  (define out (open-output-string))
  (define err (open-output-string))
  (define status
    (parameterize ([current-directory repo] [current-output-port out] [current-error-port err]
                   [current-environment-variables (environment-variables-copy (current-environment-variables))])
      (putenv "WEBRACKET_COMPILE_SERVER" "0")
      (apply system*/exit-code executable args)))
  (define stdout (get-output-string out))
  (define stderr (get-output-string err))
  (display-to-file (string-append stdout stderr) (build-path work (format "~a.log" label)))
  (check-equal? status 0 (string-append stdout stderr))
  (check-equal? stderr "" (~a label))
  stdout)

;; compile! : symbol? path? string? list? -> path?
;;   Compile a fresh fixture through the normal CLI and return its destination.
(define (compile! label source target flags)
  (define dest (build-path work (symbol->string label)))
  (invoke! label (find-system-path 'exec-file)
           (append (list "-y" (build-path repo "webracket.rkt") target "--enable-simplify"
                         "--strip-wasm-names" "--dest" dest)
                   flags (list source)))
  dest)

;; build-browser! : symbol? list? -> void?
;;   Retain the expected console datum and count every published Wasm artifact.
(define (build-browser! mode flags)
  (define dest (compile! mode print-source "--browser" flags))
  (define host (build-path dest "main.html"))
  (check-true (file-exists? host))
  (define wasm-count (count (lambda (file) (equal? (path-get-extension file) #".wasm")) (directory-list dest)))
  (define expected (format "~s\n#<void>" (list 'print-policy boolean-parameter-consumer-expected)))
  (set! browsers
        (cons (hasheq 'case (format "print-policy-~a" mode) 'host (path->string host)
                      'expected (list expected) 'wasmRequests wasm-count)
              browsers)))

(for ([flag '("--no-split-runtime" "--split-runtime")] [mode '(combined split)])
  (test-case (format "~a browser printer policy" mode)
    (build-browser! mode (cons flag ordinary-cache-flags))))

(test-case "separate browser printer policy"
  (build-browser! 'separate
                  (list "--separate-modules" "--project-root" project "--prefix" "print-policy"
                        "--artifact-cache" (build-path work "artifacts") "--jobs" "1")))

(for ([flag '("--no-split-runtime" "--split-runtime")] [mode '(reader-combined reader-split)])
  (test-case (format "~a keeps the reader provider's flag linked to its reader" mode)
    (define dest
      (compile! mode read-source "--node"
                (append (list flag "--no-stdlib" "--no-io-format-provider" "--expander-read-provider") ordinary-cache-flags)))
    (define output
      (invoke! (string->symbol (format "~a-output" mode)) (find-executable-path "node")
               (list (build-path dest "read-policy.js"))))
    (printf "~a ~a" mode output)
    (check-equal? output "(reader-policy #t #t)\n#<void>\n")))

(call-with-output-file (build-path work "results.json")
  (lambda (out) (write-json (hasheq 'browsers (reverse browsers)) out)))
(printf "RESULTS ~a\n" (build-path work "results.json"))
