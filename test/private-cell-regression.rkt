#lang racket/base

;; Run through tools/verify-separate.py tests with an explicit --racket.
(require racket/file racket/port racket/runtime-path racket/system rackunit
         "../pkgs/webracket-lib/compiler/cli-lib.rkt")

(define-runtime-path repo "..")

(define private-program
  '(list
    ;; Keep a read before a subsequent operand that writes the same local.
    (let ([x 0]) (list x (begin (set! x 1) x) x))
    (let ([x 0]) (list (begin0 x (set! x 1)) x))
    (let ([x 0]) (list (void? (set! x 2)) x))
    (let ([x 0]) (list (let ([x 1]) (set! x 2) x) (begin (set! x 4) x)))
    ;; A lowered loop can mutate a surrounding local. Its own binding must
    ;; also be initialized afresh on each iteration.
    (let ([sum 0])
      (let loop ([n 4])
        (let ([x 0])
          (set! x (+ x n))
          (set! sum (+ sum x))
          (unless (zero? n) (loop (sub1 n)))))
      sum)
    ;; Promoting the binding must leave the user-created box intact.
    (let ([x (box 1)])
      (set! x (box (add1 (unbox x))))
      (set-box! x 3)
      (unbox x))))

(define shared-program
  '(let ([make (lambda (x)
                 (let ([state x])
                   (cons (lambda () state) (lambda (v) (set! state v)))))])
     (let ([a (make 1)] [b (make 2)])
       ((cdr a) 99)
       (list ((car a)) ((car b))))))

(define private-letrec-program
  '(let ([step (lambda (n)
                 (letrec ([x (if (zero? n) x n)]
                          [y (begin (set! x (add1 x)) x)])
                   (list x y)))])
     (list (step 4) (step 8))))

;; check-program : path? string? datum? exact-nonnegative-integer? -> void?
;;   Compare the result with Racket and count internal operations in program Wasm.
(define (check-program work name program boxes)
  (define source (build-path work (string-append name ".rkt")))
  (write-to-file (list 'format "~s" program) source)
  (parameterize ([current-directory repo])
    (check-equal?
     (run-webracket-cli-command
      (parse-webracket-cli
       (vector "--split-runtime" "--no-stdlib" "--no-io-format-provider" "--letrec-basic"
               "--no-expander-read-provider" "--no-expander-read-syntax-provider"
               "--provider-cache-dir" (path->string (build-path work "providers"))
               "--runtime-provider-cache-dir" (path->string (build-path work "runtime"))
               "--dest" (path->string work) (path->string source))))
     0))
  (define wat (file->string (build-path work (string-append name ".wat"))))
  (check-equal? (length (regexp-match* #rx"call [$]boxed " wat)) boxes)
  (when (zero? boxes)
    (check-false (regexp-match? #rx"call [$](unboxed|set-boxed!|initialize-boxed!) " wat)))
  (define output
    (parameterize ([current-directory work])
      (with-output-to-string
        (lambda () (check-true (system* (find-executable-path "node") (string-append name ".js")))))))
  (check-equal? output (format "~s\n" (eval program (make-base-namespace)))))

(module+ test
  (make-directory* (build-path repo "local"))
  (define work (make-temporary-file "private-cell-~a" 'directory (build-path repo "local")))
  (dynamic-wind
    void
    (lambda ()
      (test-case "private mutable locals" (check-program work "private" private-program 0))
      (test-case "private letrec values and readiness flags use locals"
        (check-program work "private-letrec" private-letrec-program 0))
      (test-case "escaping reader and writer share one cell per activation"
        (check-program work "shared" shared-program 1)))
    (lambda () (delete-directory/files work))))
