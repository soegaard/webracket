#lang racket

(require json rackunit racket/runtime-path)

(define-runtime-path repo "..")
(define-runtime-path fixture "test-element-prefix.rkt")
(define work (simplify-path (make-temporary-file "element-prefix-artifacts-~a" 'directory
                                                (build-path repo "local"))))
(define source (build-path work "source"))
(define browsers '())
(define operations '())
(make-directory* source)
(copy-file fixture (build-path source "main.rkt"))

;; build! : symbol? -> void?
;;   Compile the same regression through both CLI modes and retain browser receipts.
(define (build! mode)
  (define destination (build-path work (symbol->string mode)))
  (define arguments
    (append
     (list "-y" (path->string (build-path repo "webracket.rkt"))
           "--browser" "--strip-wasm-names" "--dest" (path->string destination))
     (case mode
       [(ordinary)
        (list "--provider-cache-dir" (path->string (build-path work "provider-cache"))
              "--runtime-provider-cache-dir" (path->string (build-path work "runtime-cache")))]
       [(separate)
        (list "--separate-modules" "--project-root" (path->string source)
              "--prefix" "app" "--artifact-cache" (path->string (build-path work "artifacts"))
              "--jobs" (or (getenv "WEBRACKET_TEST_JOBS") "1"))])
     (list (path->string (build-path source "main.rkt")))))
  (define out (open-output-string))
  (define err (open-output-string))
  (define start (current-inexact-milliseconds))
  (define status
    (parameterize ([current-directory repo]
                   [current-output-port out] [current-error-port err]
                   [current-environment-variables
                    (environment-variables-copy (current-environment-variables))])
      (putenv "WEBRACKET_COMPILE_SERVER" "0")
      (putenv "PLTCOLLECTS" (format "~a:~a:" source (build-path repo "pkgs")))
      (apply system*/exit-code (find-system-path 'exec-file) arguments)))
  (define elapsed (- (current-inexact-milliseconds) start))
  (define transcript (string-append (get-output-string out) (get-output-string err)))
  (display-to-file transcript (build-path work (format "~a.log" mode)) #:exists 'replace)
  (check-equal? status 0 transcript)
  (unless (zero? status) (error 'element-prefix-artifacts "~a compilation failed" mode))
  (define host (build-path destination "main.html"))
  (check-true (file-exists? host))
  (define binaries
    (filter (lambda (path) (equal? (path-get-extension path) #".wasm"))
            (directory-list destination #:build? #t)))
  (set! operations
        (append operations
                (list (hasheq 'case (symbol->string mode) 'arguments arguments
                              'wallMilliseconds elapsed
                              'wasmBytes (apply + (map file-size binaries))))))
  (set! browsers
        (append browsers
                (list (hasheq 'case (format "element-prefix-~a" mode)
                              'host (path->string host)
                              'expected '("(element-prefix-ok 12)\n#<void>")
                              'wasmRequests (length binaries))))))

(test-case "element-prefix fixture compiles in ordinary browser mode"
  (build! 'ordinary))

(test-case "element-prefix fixture compiles in separate browser mode"
  (build! 'separate))

(call-with-output-file (build-path work "results.json")
  (lambda (out)
    (write-json (hasheq 'operations operations 'browsers browsers) out)
    (newline out))
  #:exists 'replace)
(printf "RESULTS ~a\n" (build-path work "results.json"))
