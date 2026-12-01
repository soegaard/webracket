#lang racket/base

(require racket/file
         racket/runtime-path
         racket/system
         rackunit)

(define-runtime-path repo-root "..")

;; check-module-output : string? string? string? -> void?
;;   Run a migrated module fixture and check its complete output in one runtime mode.
(define (check-module-output source expected runtime)
  (define local-root (build-path repo-root "local"))
  (make-directory* local-root)
  (define dest (make-temporary-file "library-module-~a" 'directory local-root))
  (dynamic-wind
    void
    (lambda ()
      (define stdout (open-output-string))
      (define stderr (open-output-string))
      (define status
        (parameterize ([current-directory repo-root]
                       [current-output-port stdout]
                       [current-error-port stderr])
          (system*/exit-code
           (find-executable-path "racket") "-y"
           (path->string (build-path repo-root "webracket.rkt"))
           "--provider-cache-dir" (path->string (build-path dest "providers"))
           "--runtime-provider-cache-dir" (path->string (build-path dest "runtime"))
           runtime "--dest" (path->string dest) "-r" source)))
      (check-equal? status 0 (string-append (get-output-string stdout)
                                          (get-output-string stderr)))
      (check-equal? (get-output-string stderr) "")
      (check-equal? (get-output-string stdout) (string-append expected "#<void>\n"))
      (printf "module-output: ~a ~a ~s\n" runtime source (get-output-string stdout)))
    (lambda () (delete-directory/files dest))))

(for ([runtime (in-list '("--no-split-runtime" "--split-runtime"))])
  (for ([fixture (in-list
                  '(("test/repro-js-array-value-results.rkt" "array-value-results-ok\n")
                    ("test/repro-module-string-contains.rkt" "module-string-contains-ok\n")
                    ("test/repro-module-string-no-regexp-selective.rkt" "string-no-regexp-selective-ok\n")
                    ("test/repro-module-string-no-regexp-all.rkt" "native-string-initialized\nstring-no-regexp-all-ok: 11 checks\n")
                    ("test/repro-module-sort-provider.rkt" "module-sort-provider-ok\n")
                    ("test/repro-module-string-trim-order.rkt" "string-trim-order-ok\n")
                    ("test/repro-module-string-trim-options.rkt" "string-trim-options-ok\n")
                    ("test/repro-module-string-trim-value.rkt" "string-trim-value-ok\n")
                    ("test/repro-module-string-trim-provider.rkt" "string-trim-provider-ok: 70 checks\n")
                    ("test/repro-module-regexp-errors.rkt" "regexp-errors-ok: 60 checks\n")
                    ("test/repro-module-byte-regexp-error.rkt" "byte-regexp-error-ok\n")
                    ("test/repro-module-byte-regexp-trim-error.rkt" "byte-regexp-trim-error-ok\n")
                    ("test/repro-module-regexp-printing.rkt" "regexp-printing-ok\n")
                    ("test/test-simple-pretty.rkt" "((\"webracket/pretty module\" #t))\n")
                    ("lib/web-easy/test/test-define-key.rkt" "PASS define/key\n")))])
    (test-case (format "~a ~a" runtime (car fixture))
      (check-module-output (car fixture) (cadr fixture) runtime))))

(module+ main (void))
