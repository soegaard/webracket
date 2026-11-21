#lang racket/base

(require racket/file
         racket/runtime-path
         racket/string
         rackunit
         "no-stdlib-result-tree-support.rkt"
         "../webify/test-module-support.rkt")

(define-runtime-path repo-root "..")

;; check-decision : string? string? string? -> void?
;;   Check a compiler decision by its stable label, without generated identifiers.
(define (check-decision output label value)
  (check-regexp-match
   (pregexp (string-append (regexp-quote label) "[ ]+:[ ]+" (regexp-quote value)))
   output))

(module+ test
  (define local-root (build-path repo-root "local" "result-tree-tests"))
  (make-directory* local-root)
  (define dir (make-temporary-file "provider-selection-~a" 'directory local-root))
  (define source (build-path dir "selection.rkt"))
  (dynamic-wind
    (lambda ()
      (call-with-output-file source
        (lambda (out)
          (write '(format "~s"
                          (list (list "primitive formatting remains available"
                                      (equal? (format "~a/~s" 42 'ok) "42/ok"))))
                 out))))
    (lambda ()
      (for ([bootstrap? (in-list '(#f #t))])
        (test-case (if bootstrap?
                       "basics configuration composes no providers"
                       "repro: --no-stdlib alone still composes io/format")
          (define args
            (if bootstrap?
                (bootstrap-result-tree-arguments source)
                (list "--no-stdlib" "-r" (path->string source))))
          (define-values (status output)
            (run-webracket (cons "--timings" args) repo-root
                           #:timeout-seconds 240 #:memory-mb 4096))
          (check-equal? status 0 output)
          (check-decision output "input-mode" "script")
          (check-decision output "legacy-stdlib-mode" "disabled-script-input")
          (check-decision output "io-format-provider-mode"
                          (if bootstrap? "disabled-script-input" "enabled-script-input"))
          (check-decision output "regexp-provider-top-level-mode" "skipped-script-no-demand")
          (check-decision output "expander-read-provider-mode" "disabled")
          (check-decision output "expander-read-syntax-provider-mode" "disabled")
          (check-decision output "formatting-numbers-slice-mode" "skipped-script-no-demand")
          (check-result-tree-output source (car (string-split output "=== Driver Timings ==="))))))
    (lambda () (delete-directory/files dir))))
