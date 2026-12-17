#lang racket/base

(require rackunit racket/file racket/port racket/runtime-path racket/string racket/system
         "../pkgs/webracket-lib/compiler/cli-lib.rkt")

(define-runtime-path local "../local")

(module+ test
  (make-directory* local)
  (define work (make-temporary-file "reader-split-~a" 'directory local))

  ;; build! : string? datum? string? string? * -> (or/c #f string?)
  ;;   Compile and execute a fresh script, returning its provider filename if present.
  (define (build! name form expected . flags)
    (define source (build-path work (string-append name ".rkt")))
    (define host   (path-replace-extension source #".js"))
    (write-to-file form source #:exists 'replace)
    (define args
      (append (list "--split-runtime" "--no-stdlib" "--no-io-format-provider"
                    "--expander-read-provider" "--no-expander-read-syntax-provider"
                    "--provider-cache-dir" (path->string (build-path work "providers"))
                    "--runtime-provider-cache-dir" (path->string (build-path work "runtime"))
                    "--dest" (path->string work))
              flags (list (path->string source))))
    (check-equal? (run-webracket-cli-command (parse-webracket-cli (list->vector args))) 0)
    (define output
      (with-output-to-string
        (lambda () (check-true (system* (find-executable-path "node") host)))))
    (check-equal? (string-trim output) expected name)
    (define provider (regexp-match #rx"webracket-providers-[a-f0-9]+[.]wasm" (file->string host)))
    (and provider (car provider)))

  (dynamic-wind
    void
    (lambda ()
      (define first '(let () (read (open-input-string "42"))))
      (define provider (build! "first" first "42"))
      (check-not-false provider)
      (check-equal?
       (build! "second"
               '(let ([p (open-input-string "1 2")])
                  (define r read)
                  (list (r p) (let ([read add1]) (read 2)) (r p)))
               "(1 3 2)")
       provider)
      (check-false (build! "inline" first "42" "--no-split-runtime-provider-module")))
    (lambda () (delete-directory/files work))))
