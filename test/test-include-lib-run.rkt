#lang racket/base

(require racket/file
         racket/path
         racket/runtime-path
         racket/system
         rackunit)

(define-runtime-path repo-root "..")
(define-runtime-path fixture-dir ".")
(define-runtime-path binding-dir "../lib/web-easy/test")

;; check-bootstrap-include : path? string? string? string? -> void?
;;   Check a module-free include chain and every output byte in an isolated directory.
(define (check-bootstrap-include source-dir source-name body-name expected)
  (define local-root (build-path repo-root "local"))
  (make-directory* local-root)
  (define tmp-dir (make-temporary-file "bootstrap-include-~a" 'directory local-root))
  (dynamic-wind
    void
    (lambda ()
      (for ([name (in-list (list source-name body-name))])
        (copy-file (build-path source-dir name) (build-path tmp-dir name)))
      (for ([runtime (in-list '("--no-split-runtime" "--split-runtime"))])
        (define stdout (open-output-string))
        (define stderr (open-output-string))
        (define status
          (parameterize ([current-directory tmp-dir]
                         [current-output-port stdout]
                         [current-error-port stderr])
            (system*/exit-code
             (find-executable-path "racket") "-y"
             (path->string (build-path repo-root "webracket.rkt"))
             "--no-stdlib" "--no-io-format-provider"
             "--no-expander-read-provider" "--no-expander-read-syntax-provider"
             runtime "--dest" (path->string tmp-dir) "-r" source-name)))
        (check-equal? status 0 (get-output-string stderr))
        (check-equal? (get-output-string stderr) "")
        (check-equal? (get-output-string stdout) expected)
        (printf "bootstrap-include-output: ~a ~a ~s\n"
                runtime source-name (get-output-string stdout))))
    (lambda () (delete-directory/files tmp-dir))))

(test-case "require-lib define remains available through a bootstrap include chain"
  (check-bootstrap-include fixture-dir "bootstrap-include-chain.rkt"
                           "bootstrap-include-body.rkt" "1\n"))
(test-case "bootstrap inclusion preserves primitive error bindings"
  (check-bootstrap-include binding-dir "test-error-binding-regression.rkt"
                           "error-binding-body.rkt" "#t\n"))

(module+ main (void))
