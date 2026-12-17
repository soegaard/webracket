#lang racket/base

(require rackunit racket/file racket/port racket/runtime-path racket/system
         (only-in webracket do)
         "../pkgs/webracket-lib/compiler/cli-lib.rkt")

(define-runtime-path repo "..")

(module+ test
  (test-case "the stdlib writer compiles and runs with stack-form local stores"
    (define root (build-path repo "local"))
    (make-directory* root)
    (define work (make-temporary-file "scalar-control-~a" 'directory root))
    (dynamic-wind
      void
      (lambda ()
        (define source (build-path work "writer.rkt"))
        (write-to-file '(write 1) source)
        (define args
          (vector "--split-runtime" "--stdlib" "--io-format-provider"
                  "--no-expander-read-provider" "--no-expander-read-syntax-provider"
                  "--dest" (path->string work) (path->string source)))
        (check-equal? (run-webracket-cli-command (parse-webracket-cli args)) 0)
        (define output
          (parameterize ([current-directory work])
            (with-output-to-string
              (lambda () (check-true (system* (find-executable-path "node") "writer.js"))))))
        (check-equal? output "1#<void>\n"))
      (lambda () (delete-directory/files work)))))
