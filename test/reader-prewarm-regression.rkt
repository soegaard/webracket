#lang racket/base

(require rackunit racket/file racket/port racket/runtime-path racket/string racket/system
         "../pkgs/webracket-lib/compiler/cli-lib.rkt")

(define-runtime-path local "../local")
(define-runtime-path tool "../tools/prewarm-staged-providers.rkt")

(module+ test
  (make-directory* local)
  (define work (make-temporary-file "reader-prewarm-~a" 'directory local))
  (define runtime (build-path work "runtime"))
  (define caches
    (list "--provider-cache-dir" (path->string (build-path work "providers"))
          "--runtime-provider-cache-dir" (path->string runtime)))

  ;; prewarm! : string? * -> void?
  ;;   Populate the cache in a separate process to rule out in-memory reuse.
  (define (prewarm! . flags)
    (check-true
     (apply system* (find-executable-path (find-system-path 'exec-file))
            tool "--mode" "read-compiled" (append caches flags))))

  (dynamic-wind
    void
    (lambda ()
      (prewarm!)
      (define sidecars
        (for/list ([p (in-directory (build-path runtime "split-runtime-provider-v1"))]
                   #:when (regexp-match? #rx"[.](wasm|wat)$" p)
                   #:unless (regexp-match? #rx"[.]LOCK" p))
          p))
      (check-equal? (length sidecars) 2)
      (for ([p sidecars]) (file-or-directory-modify-seconds p 1000000000))
      (prewarm!)
      (define source (build-path work "different-client.rkt"))
      (write-to-file '(let ([p (open-input-string "123")]) (+ 1 (read p))) source)
      (define args
        (append caches
                (list "--timings" "--split-runtime" "--no-stdlib" "--no-io-format-provider"
                      "--expander-read-provider" "--no-expander-read-syntax-provider"
                      "--dest" (path->string work) (path->string source))))
      (define report
        (with-output-to-string
          (lambda ()
            (check-equal? (run-webracket-cli-command (parse-webracket-cli (list->vector args))) 0))))
      (check-true (string-contains? report "split-runtime-provider:materialize-wasm-hit"))
      (check-true (string-contains? report "split-runtime-provider:materialize-wat-hit"))
      (check-false (string-contains? report "reader-fragment-compile"))
      (define output
        (with-output-to-string
          (lambda ()
            (check-true (system* (find-executable-path "node") (path-replace-extension source #".js"))))))
      (check-equal? (string-trim output) "124")
      (for ([p sidecars]) (check-equal? (file-or-directory-modify-seconds p) 1000000000))
      (prewarm! "--force")
      (for ([p sidecars]) (check-true (> (file-or-directory-modify-seconds p) 1000000000))))
    (lambda () (delete-directory/files work))))
