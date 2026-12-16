#lang racket/base

(require rackunit
         racket/file
         racket/port
         racket/runtime-path
         racket/system
         "../pkgs/webracket-lib/compiler/cli-lib.rkt")

(define-runtime-path local "../local")
(define-runtime-path math-ffi "../pkgs/webracket-lib/compiler/ffi/math.ffi")

;; compile-and-run : path? symbol? string? string? -> string?
;;   Use one runtime cache for distinct programs and check their initialized values.
(define (compile-and-run work name mode extra)
  (define source (build-path work (format "~a.rkt" name)))
  (define output (open-output-string))
  (define text (symbol->string name))
  (define bytes (string->bytes/utf-8 text))
  (write-to-file
   `(list (object-name add1) (add1 41) (js-math-abs -42.0)
          (bytes->list ,bytes)
          (eq? ',name (string->symbol ,text)))
   source)
  (define args
    (vector "--node" "--timings" "--no-stdlib" mode extra
            "--ffi" (path->string math-ffi)
            "--no-io-format-provider" "--no-expander-read-provider"
            "--no-expander-read-syntax-provider"
            "--provider-cache-dir" (path->string (build-path work "providers"))
            "--runtime-provider-cache-dir" (path->string (build-path work "runtime"))
            "--dest" (path->string work) (path->string source)))
  (define status
    (parameterize ([current-output-port output] [current-error-port output])
      (run-webracket-cli-command (parse-webracket-cli args))))
  (check-equal? status 0 (get-output-string output))
  (define result
    (with-output-to-string
      (λ () (check-true (system* (find-executable-path "node")
                                  (build-path work (format "~a.js" name)))))))
  (check-equal? result (format "(add1 42 42.0 ~a #t)\n" (bytes->list bytes)))
  (get-output-string output))

(module+ test
  (make-directory* local)
  (define work (make-temporary-file "runtime-init-~a" 'directory local))
  (dynamic-wind
    void
    (λ ()
      (define cold (compile-and-run work 'cold "--split-runtime" "--no-split-runtime-cache-reference"))
      (check-regexp-match #rx"runtime:split-core-initializers" cold)
      (for ([name '(warm referenced)]
            [option '("--no-split-runtime-cache-reference" "--split-runtime-cache-reference")])
        (define warm (compile-and-run work name "--split-runtime" option))
        (check-regexp-match #rx"split-program-only-fast-path\\? *: *yes" warm)
        (check-false (regexp-match? #rx"runtime:split-core-initializers" warm)))
      (define mono (compile-and-run work 'mono "--no-split-runtime" "--no-split-runtime-cache-reference"))
      (check-regexp-match #rx"runtime:build-runtime-module" mono)
      (check-false (regexp-match? #rx"runtime:split-core-initializers" mono)))
    (λ () (delete-directory/files work))))
