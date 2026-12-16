#lang racket/base

(require rackunit racket/file racket/port racket/runtime-path racket/system
         (only-in "../benchmarks/closures/run.rkt"
                  call-with-webracket-expansion-batch compile!))

(define-runtime-path local "../local")

(module+ test
  (test-case "a benchmark batch expands each program's macros independently"
    (make-directory* local)
    (define work (make-temporary-file "expansion-batch-~a" 'directory local))
    (dynamic-wind
      void
      (lambda ()
        (call-with-webracket-expansion-batch
         (lambda ()
           (for ([name '("first" "second" "again")]
                 [op '(+ - +)]
                 [expected '("11" "9" "11")])
             (define file (build-path work (string-append name ".rkt")))
             (display-to-file
              (format "(define-syntax-rule (adjust v) (~a v 1))\n(format \"~~s\" (adjust 10))\n" op)
              file)
             (compile! work name)
             (define js (build-path work (string-append name ".js")))
             (define output
               (with-output-to-string
                 (lambda () (check-true (system* (find-executable-path "node") js)))))
             (check-equal? (read (open-input-string output)) (string->number expected))))))
      (lambda () (delete-directory/files work)))))
