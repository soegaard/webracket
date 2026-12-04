#lang racket

(require json rackunit racket/runtime-path
         "../pkgs/webracket-lib/compiler/private/timings.rkt"
         (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                  comp current-pass-timings? current-pass-timing-table current-pass-timing-rows
                  current-pass-dump-dir current-pass-dump-limit)
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt" current-frontend-cache-enabled?))

(define-runtime-path repo "..")

(test-case "timing tables retain millisecond precision and explicit totals"
  (check-regexp-match #rx"0[.]012" (format-timing-table '(("parse" 12.345))))
  (define table (format-timing-table/size '(("parse" 12.345 42) ("total" 24.690 #f))))
  (check-regexp-match #rx"0[.]012 +50[.]0% +42" table)
  (check-regexp-match #rx"0[.]025 +100[.]0% +-" table)
  (check-regexp-match #rx"0[.]000" (format-timing-table '(("total" 0)))))

(test-case "structured raw timings remain unrounded and diagnostics stay separate"
  (define rows (list (hasheq 'label "parse" 'milliseconds 12.345678 'nodes 42
                            'diagnostic-milliseconds 1.234567)))
  (check-equal? (string->jsexpr (jsexpr->string rows)) rows)
  (define report (format-pass-timing-report rows))
  (check-regexp-match #rx"0[.]012 +100[.]0% +42" report)
  (check-regexp-match #rx"excluded above.*1[.]235 ms" report))

(test-case "elapsed timer returns the result and propagates exceptions"
  (define-values (value ms) (with-timing (lambda () 'result)))
  (check-eq? value 'result)
  (check-true (>= ms 0))
  (check-exn #rx"probe" (lambda () (with-timing (lambda () (error 'probe "failure"))))))

(test-case "comp exposes ordered raw rows, accounts for dumps, and clears stale reports"
  (define work (make-temporary-file "compiler-timings-~a" 'directory (build-path repo "local")))
  (dynamic-wind
    void
    (lambda ()
      (parameterize ([current-pass-timings? #t]
                     [current-frontend-cache-enabled? #f]
                     [current-pass-dump-dir work]
                     [current-pass-dump-limit 2])
        (check-eq? (car (comp #'(letrec ([f (lambda (n) (if (zero? n) 42 (f (sub1 n))))]) (f 3)))) 'module)
        (define rows (current-pass-timing-rows))
        (check-equal? (hash-ref (first rows) 'label) "topexpand")
        (check-equal? (hash-ref (last rows) 'label) "generate-code")
        (for ([row rows])
          (check-true (>= (hash-ref row 'milliseconds) 0))
          (check-true (>= (hash-ref row 'diagnostic-milliseconds) 0)))
        (check-true (positive? (for/sum ([row rows]) (hash-ref row 'diagnostic-milliseconds))))
        (check-equal? (current-pass-timing-table) (format-pass-timing-report rows))
        (check-equal? (string->jsexpr (jsexpr->string rows)) rows)
        ;; The runtime primitive inventory is a separate diagnostic artifact.
        (define pass-files
          (filter (lambda (file) (regexp-match? #rx"/([0-9]+)-" (path->string file)))
                  (directory-list work #:build? #t)))
        (check-equal? (length pass-files) 2)
        (for ([file pass-files])
          (check-not-equal? (call-with-input-file file read) eof))
        (parameterize ([current-pass-timings? #f] [current-pass-dump-dir #f])
          (void (comp #'42))
          (check-false (current-pass-timing-rows))
          (check-false (current-pass-timing-table)))
        (void (comp #'42))
        (check-exn exn:fail? (lambda () (comp #'(lambda 7))))
        (check-false (current-pass-timing-rows))
        (check-false (current-pass-timing-table))))
    (lambda () (delete-directory/files work))))
