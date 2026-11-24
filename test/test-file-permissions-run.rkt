#lang racket

(require rackunit racket/runtime-path "no-stdlib-result-tree-support.rkt")

(define-runtime-path repo "..")
(define-runtime-path fixture "test-file-permissions.rkt")
(define work (make-temporary-file "file-permissions-runtime-~a" 'directory (build-path repo "local")))
(define forms (call-with-input-file fixture (lambda (in) (port->list read in))))
(define source (build-path work "checks.rkt"))
(call-with-output-file source
  (lambda (out)
    (for ([form (in-list (drop-right forms 1))]) (writeln form out))
    (writeln `(format "~s" ,(last forms)) out)))

(test-case "positional file options agree with native Racket"
  (define native (build-path work "native.rkt"))
  (call-with-output-file native
    (lambda (out)
      (displayln "#lang racket" out)
      (writeln '(require (prefix-in wr: (only-in webracket/primitives
                                                open-output-file copy-file call-with-output-file
                                                call-with-output-file* with-output-to-file))) out)
      (for ([name '(open-output-file copy-file call-with-output-file
                                    call-with-output-file* with-output-to-file)])
        (writeln `(define ,name ,(string->symbol (string-append "wr:" (symbol->string name)))) out))
      ;; Use an isolated host directory in place of the Wasm /tmp mount.
      (for ([form (in-list (drop-right forms 1))])
        (writeln (match form
                   [`(define permissions-root ,_)
                    `(define permissions-root ,(path->string (build-path work "file-permissions-fixture")))]
                   [_ form]) out))
      (writeln `(write ,(last forms)) out)
      (writeln '(newline) out)))
  (define out (open-output-string))
  (define err (open-output-string))
  (define status
    (parameterize ([current-directory work] [current-output-port out] [current-error-port err])
      (system*/exit-code (find-system-path 'exec-file) "-y" native)))
  (define output (get-output-string out))
  (display-to-file output (build-path work "native.stdout"))
  (display-to-file (get-output-string err) (build-path work "native.stderr"))
  (check-equal? status 0 (get-output-string err))
  (check-equal? (get-output-string err) "")
  (check-result-tree-output fixture output))

(for ([mode '("--no-split-runtime" "--split-runtime")])
  (test-case (format "file permissions: ~a" mode)
    (define out (open-output-string))
    (define err (open-output-string))
    (define dest (build-path work (substring mode 2)))
    (define status
      (parameterize ([current-directory repo] [current-output-port out] [current-error-port err])
        (system*/exit-code (find-system-path 'exec-file) "-y" (build-path repo "webracket.rkt")
                          "--no-stdlib" "--no-io-format-provider" "--no-expander-read-provider"
                          "--no-expander-read-syntax-provider" mode "--dest" dest "-r" source)))
    (define output (get-output-string out))
    (display-to-file output (build-path work (string-append (substring mode 2) ".stdout")))
    (display-to-file (get-output-string err) (build-path work (string-append (substring mode 2) ".stderr")))
    (check-equal? status 0 (string-append output (get-output-string err)))
    (check-equal? (get-output-string err) "")
    (check-result-tree-output fixture output)
    (printf "~a actual results: ~a" mode output)
    (when (directory-exists? dest) (delete-directory/files dest))))

(when (directory-exists? (build-path work "file-permissions-fixture"))
  (delete-directory/files (build-path work "file-permissions-fixture")))
(printf "FILE-PERMISSIONS-RUNTIME-RESULTS ~a\n" work)
