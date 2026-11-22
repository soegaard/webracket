#lang racket/base

(require rackunit
         racket/file
         racket/list
         racket/path
         racket/port
         racket/runtime-path
         racket/string
         racket/system)

(define-runtime-path repo-root "..")
(define-runtime-path fixtures ".")
(define local-root (build-path repo-root "local"))
(make-directory* local-root)
(define work (make-temporary-file "queue-provider-regression-~a" 'directory local-root))
(define racket-bin (find-system-path 'exec-file))
(define node-bin (find-executable-path "node"))

;; invoke : path-string? (listof string?) -> (values integer? string? string?)
;;   Capture compiler and runtime output for assertions and saved diagnostics.
(define (invoke executable args)
  (define out (open-output-string))
  (define err (open-output-string))
  (define status
    (parameterize ([current-directory repo-root]
                   [current-output-port out]
                   [current-error-port err])
      (apply system*/exit-code executable args)))
  (values status (get-output-string out) (get-output-string err)))

;; compile-and-run! : string? (listof string?) integer? string? string? string? -> void?
;;   Verify queue results and emitted module counts with isolated per-mode caches.
(define (compile-and-run! mode flags module-count source-name marker label)
  (define mode-root (build-path work mode))
  (define dest (build-path mode-root label))
  (define-values (status out err)
    (invoke racket-bin
            (append (list "-y" (path->string (build-path repo-root "webracket.rkt"))
                          "--timings" "--no-frontend-cache"
                          "--provider-cache-dir" (path->string (build-path mode-root "providers"))
                          "--runtime-provider-cache-dir" (path->string (build-path mode-root "runtime"))
                          "--dest" (path->string dest))
                    flags
                    (list (path->string (build-path fixtures (string-append source-name ".rkt")))))))
  (display-to-file (string-append out err)
                   (build-path mode-root (string-append label ".compile.log")))
  (check-equal? status 0 (string-append mode "/" label "\n" out err))
  (check-equal? err "")
  (define wasm-files
    (filter (lambda (path) (equal? (path-get-extension path) #".wasm"))
            (directory-list dest)))
  (check-equal? (length wasm-files) module-count)
  (define-values (run-status run-out run-err)
    (invoke node-bin (list (path->string (build-path dest (string-append source-name ".js"))))))
  (display-to-file (string-append run-out run-err)
                   (build-path mode-root (string-append label ".run.log")))
  (check-equal? run-status 0 (string-append run-out run-err))
  (check-equal? run-out (string-append marker "\n#<void>\n"))
  (check-equal? run-err "")
  (when (and (equal? mode "providers") (equal? label "behavior-warm"))
    (check-true (string-contains? out "split-runtime-provider:materialize-wasm-hit"))
    (check-false (string-contains? out "split-runtime-provider:assemble-wasm")))
  (printf "verified ~a/~a: ~s\n" mode label run-out))

(for ([mode (in-list '("monolithic" "split" "providers"))]
      [flags (in-list '(("--no-split-runtime") ("--split-runtime")
                        ("--split-runtime-provider-module")))]
      [module-count (in-list '(1 2 3))])
  (for ([source (in-list '("repro-data-queue-direct"
                           "repro-data-queue-first-class"
                           "repro-data-queue-in-queue"
                           "data-queue-provider-behavior"
                           "data-queue-provider-behavior"))]
        [marker (in-list '("queue-direct-ok" "queue-first-class-ok"
                           "queue-sequence-ok"
                           "queue-behavior-ok" "queue-behavior-ok"))]
        [label (in-list '("direct" "first-class" "sequence" "behavior" "behavior-warm"))])
    (test-case (string-append "queue provider " mode "/" label)
      (compile-and-run! mode flags module-count source marker label))))

(printf "Queue provider regression artifacts: ~a\n" work)
