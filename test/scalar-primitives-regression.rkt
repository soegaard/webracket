#lang racket/base

(require rackunit racket/file racket/port racket/system racket/runtime-path
         "../pkgs/webracket-lib/compiler/cli-lib.rkt")

(define-runtime-path repo "..")

(define predicates
  '(let ()
     (define (classify x) (list (number? x) (symbol? x)))
     (define calls 0)
     (list (map classify (list 0 -7 536870912 1/2 1.0 1+2i 'symbol "s" #t #f #\x '()))
           (number? (begin (set! calls (add1 calls)) 3))
           (let ([symbol? (lambda (_) 'shadow)]) (symbol? 42))
           calls)))

(module+ test
  (define root (build-path repo "local"))
  (make-directory* root)
  (define work (make-temporary-file "scalar-primitives-~a" 'directory root))
  ;; run : string? -> string?
  ;;   Check compiled results against Racket and return the generated Wasm text.
  (define (run mode)
    (define program `(list ,predicates))
    (define source (build-path work "program.rkt"))
    (write-to-file (list 'format "~s" program) source #:exists 'replace)
    (parameterize ([current-directory repo])
      (check-equal?
       (run-webracket-cli-command
        (parse-webracket-cli
         (vector mode "--no-stdlib" "--no-io-format-provider"
                 "--no-expander-read-provider" "--no-expander-read-syntax-provider"
                 "--dest" (path->string work) (path->string source))))
       0))
    (define output
      (parameterize ([current-directory work])
        (with-output-to-string
          (lambda () (check-true (system* (find-executable-path "node") "program.js"))))))
    (check-equal? (read (open-input-string output)) (eval program (make-base-namespace)))
    (file->string (build-path work "program.wat")))
  (dynamic-wind
    void
    (lambda ()
      (define wat (run "--split-runtime"))
      (check-false (regexp-match? #rx"[(]call [$](number|symbol)[?] " wat))
      (void (run "--no-split-runtime")))
    (lambda () (delete-directory/files work))))
