#lang racket/base

(require racket/file racket/list racket/port racket/runtime-path racket/system rackunit
         "../pkgs/webracket-lib/compiler/cli-lib.rkt")

(define-runtime-path repo "..")

;; check-program : path? string? datum? [boolean?] -> string?
;;   Check Wasm against Racket and return the program WAT for inspection.
(define (check-program work name program [split? #t])
  (define source (build-path work (string-append name ".rkt")))
  (write-to-file (list 'format "~s" program) source)
  (parameterize ([current-directory repo])
    (check-equal?
     (run-webracket-cli-command
      (parse-webracket-cli
       (vector (if split? "--split-runtime" "--no-split-runtime")
               "--no-stdlib" "--no-io-format-provider"
               "--no-expander-read-provider" "--no-expander-read-syntax-provider"
               "--provider-cache-dir" (path->string (build-path work "providers"))
               "--runtime-provider-cache-dir" (path->string (build-path work "runtime"))
               "--dest" (path->string work) (path->string source))))
     0))
  (define output
    (parameterize ([current-directory work])
      (with-output-to-string
        (lambda () (check-true (system* (find-executable-path "node") (string-append name ".js")))))))
  (check-equal? output (format "~s\n" (eval program (make-base-namespace))))
  (file->string (build-path work (string-append name ".wat"))))

(module+ test
  (make-directory* (build-path repo "local"))
  (define work (make-temporary-file "multiple-result-~a" 'directory (build-path repo "local")))
  (dynamic-wind
    void
    (lambda ()
      (test-case "dynamic producers and receivers handle zero, one and several values"
        (define program
          '(let ()
             (define (collect produce consume)
               (call-with-values produce consume))
             (define (three) (values 1 2 3))
             (list (collect (lambda () (values)) list)
                   (collect (lambda () 'one) list)
                   (collect three list)
                   (collect three (lambda (x y z) (list z y x)))
                   (collect (lambda () (values 'a 'b)) cons))))
        (void (check-program work "dynamic" program))
        (define wat (check-program work "combined" program #f))
        (check-regexp-match #rx"[(]global.get [$]cwv-empty-args[)]" wat))
      (test-case "the consumer can tail-call through the generic runtime"
        (void (check-program work "tail"
                '(let loop ([i 50000])
                   (if (zero? i) i
                       (call-with-values (lambda () (- i 1)) loop)))))))
    (lambda () (delete-directory/files work))))
