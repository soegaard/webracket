#lang racket/base

;; Run through tools/verify-separate.py tests with an explicit --racket.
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
  (define work (make-temporary-file "recursive-continuations-~a" 'directory (build-path repo "local")))
  (dynamic-wind
    void
    (lambda ()
      (test-case "nested callbacks only need the worker label, even after returning"
        (define wat
          (check-program work "recursive-label"
            '(let ()
               (define (start n)
                 (define (walk i k)
                   (if (zero? i) k (walk (sub1 i) (lambda (x) (walk 0 (k x))))))
                 (walk n (lambda (v) (+ v 2))))
               (define f (start 5))
               (list (f 10) (f -2)))))
        (check-false (regexp-match? #rx"struct.new [$]Closure2 " wat))
        (check-regexp-match #rx"struct.new [$]Closure1 " wat))
      (test-case "preserve captured state, escaping workers and arity errors"
        (void
         (check-program work "recursive-fallback"
           '(let ()
              (define (make offset)
                (define (walk i k)
                  (if (zero? i) (k offset)
                      (walk (sub1 i) (lambda (x) (walk 0 (lambda (y) (k (+ x y))))))))
                (walk 2 (lambda (x) x)))
              (define (self n)
                (if (zero? n) (lambda () self) (self (sub1 n))))
              (define (bad n)
                (if (zero? n) (lambda () (bad)) (bad (sub1 n))))
              (list (make 3) (make 7) (eq? self ((self 1)))
                    (with-handlers ([exn:fail:contract:arity? (lambda (_) 'arity)]) ((bad 2)))))))))
    (lambda () (delete-directory/files work))))
