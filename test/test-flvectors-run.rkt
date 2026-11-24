#lang racket

(require rackunit racket/runtime-path
         "no-stdlib-result-tree-support.rkt")

(define-runtime-path repo "..")
(define-runtime-path fixture "test-flvectors.rkt")
(define-runtime-path io-fixture "repro-flvectors/io.rkt")
(define work (make-temporary-file "flvectors-runtime-~a" 'directory (build-path repo "local")))
(define source (build-path work "checks.rkt"))
(define forms (call-with-input-file fixture (lambda (in) (port->list read in))))
(call-with-output-file source
  (lambda (out)
    (for ([form (in-list (drop-right forms 1))]) (writeln form out))
    (writeln `(format "~s" ,(last forms)) out)))

(test-case "flvector expectations agree with native Racket"
  (define native (build-path work "native.rkt"))
  (call-with-output-file native
    (lambda (out)
      (displayln "#lang racket\n(require racket/flonum racket/unsafe/ops)" out)
      (for ([form (in-list (drop-right forms 1))]) (writeln form out))
      (writeln `(write ,(last forms)) out)
      (writeln '(newline) out)))
  (define out (open-output-string))
  (define err (open-output-string))
  (define status
    (parameterize ([current-output-port out] [current-error-port err])
      (system*/exit-code (find-system-path 'exec-file) native)))
  (define output (get-output-string out))
  (display-to-file output (build-path work "native.stdout"))
  (check-equal? status 0 (get-output-string err))
  (check-equal? (get-output-string err) "")
  (check-result-tree-output fixture output))

(for ([mode '("--no-split-runtime" "--split-runtime")])
  (test-case (format "flvectors: ~a" mode)
    (define out (open-output-string))
    (define err (open-output-string))
    (define dest (build-path work (substring mode 2)))
    (define status
      (parameterize ([current-output-port out] [current-error-port err])
        (system*/exit-code
         (find-system-path 'exec-file) "-y" (build-path repo "webracket.rkt")
         "--no-stdlib" "--no-io-format-provider" "--no-expander-read-provider"
         "--no-expander-read-syntax-provider" mode "--dest" dest "-r" source)))
    (define output (get-output-string out))
    (display-to-file output (build-path work (string-append (substring mode 2) ".stdout")) #:exists 'replace)
    (display-to-file (get-output-string err) (build-path work (string-append (substring mode 2) ".stderr")) #:exists 'replace)
    (check-equal? status 0 (string-append output (get-output-string err)))
    (check-equal? (get-output-string err) "")
    (check-result-tree-output fixture output)
    (printf "~a actual results: ~a" mode output)
    ;; Retain the output receipts without accumulating generated binaries.
    (when (directory-exists? dest) (delete-directory/files dest))))

(for ([mode '("--no-split-runtime" "--split-runtime")])
  (test-case (format "flvector provider reader and writer: ~a" mode)
    (define dest (build-path work (string-append "io-" (substring mode 2))))
    (define out (open-output-string))
    (define err (open-output-string))
    (define status
      (parameterize ([current-output-port out] [current-error-port err])
        (system*/exit-code (find-system-path 'exec-file) "-y" (build-path repo "webracket.rkt")
                          mode "--dest" dest "-r" io-fixture)))
    (define output (get-output-string out))
    (display-to-file output (build-path work (string-append "io-" (substring mode 2) ".stdout")) #:exists 'replace)
    (display-to-file (get-output-string err) (build-path work (string-append "io-" (substring mode 2) ".stderr")) #:exists 'replace)
    (check-equal? status 0 (string-append output (get-output-string err)))
    (check-equal? (get-output-string err) "")
    (check-equal? output "(#t #t #t)\n#<void>\n")
    (printf "~a provider results: ~a" mode output)
    (when (directory-exists? dest) (delete-directory/files dest))))

(printf "FLVECTOR-RUNTIME-RESULTS ~a\n" work)
