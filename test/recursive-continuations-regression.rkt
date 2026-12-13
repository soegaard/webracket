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
      (test-case "a private recursive factory leaves only three inline task captures"
        (define kernel (file->list (build-path repo "benchmarks/closures/kernels/scheduler.sch")))
        (define wat (check-program work "scheduler" `(let () ,@kernel (scheduler 8 40))))
        (check-regexp-match #rx"struct.new [$]Closure3 " wat)
        (check-false (regexp-match? #rx"struct.new [$]ArrayClosure " wat))
        (check-false (regexp-match? #rx"array.new_fixed [$]Free " wat))
        (check-false (regexp-match? #rx"struct.set [$]Closure2 " wat)))
      (test-case "saved tasks keep their original state and independent queues"
        (define program
          '(let ()
             (define (start queue n)
               (define (make id state)
                 (lambda ()
                   (vector-set! queue id (make id (add1 state)))
                   state))
               (let ([queue 'shadow]) (make 0 n)))
             (define a (vector #f))
             (define b (vector #f))
             (define old (start a 10))
             (define other (start b 90))
             (list (old) (other) ((vector-ref a 0)) (old)
                   ((vector-ref b 0)) ((vector-ref a 0)))))
        (define wat (check-program work "saved-tasks" program))
        (check-regexp-match #rx"struct.new [$]Closure3 " wat)
        (check-false (regexp-match? #rx"struct.new [$]ArrayClosure " wat)))
      (test-case "a caller without the queue keeps the original factory"
        (define wat
          (check-program work "factory-no-queue"
            '(let ()
               (define (start queue)
                 (define (make id state)
                   (lambda ()
                     (vector-set! queue id (make id (add1 state)))
                     state))
                 (lambda (n) (make 0 n)))
               (define queue (vector #f))
               (define spawn (start queue))
               (list ((spawn 10)) ((vector-ref queue 0))))))
        (check-regexp-match #rx"struct.new [$]ArrayClosure " wat))
      (test-case "observable factories, bad calls and reassigned environments retain semantics"
        (void
         (check-program work "factory-fallback"
           '(let ()
              (define (observed x)
                (define (make n)
                  (lambda () (if (zero? n) x (make (sub1 n)))))
                (list (procedure-arity make) (((make 1)))))
              (define (bad x)
                (define (make n)
                  (lambda () (if (zero? n) x (make))))
                (with-handlers ([exn:fail:contract:arity? (lambda (_) 'arity)]) ((make 1))))
              (define (changed x)
                (define (make n)
                  (lambda () (if (zero? n) x (make (sub1 n)))))
                (define saved (make 1))
                (set! x 77)
                ((saved)))
              (list (observed 11) (bad 22) (changed 33))))))
      (test-case "closed families use typed unary records in split and standalone programs"
        (define program
          '(let ()
             (define (sum n)
               (define (walk i k)
                 (if (< i 1) (k 0)
                     (walk (- i 1) (lambda (x) (k (+ x i))))))
               (walk n (lambda (x) x)))
             (define (branch n)
               (define (walk i k)
                 (if (< i 2) (k i)
                     (walk (- i 1)
                           (lambda (a)
                             (walk (- i 2) (lambda (b) (k (+ a b))))))))
               (walk n (lambda (x) x)))
             (list (sum 50000) (branch 13))))
        (for ([split? '(#t #f)])
          (define wat (check-program work (if split? "compact" "standalone") program split?))
          ;; Both workers use <, so the module should keep one shared helper.
          (check-equal? (length (regexp-match* #rx"[(]func [$]loop-fx-lt " wat)) 1)
          (check-equal? (length (regexp-match* #rx"[(]call [$]loop-fx-lt " wat)) 2)
          (check-true (regexp-match? #rx"struct.new [$]Continuation2 " wat))
          (check-true (regexp-match? #rx"return_call_ref [$]ContinuationCode " wat))
          (when split? (check-false (regexp-match? #rx"struct.new [$]ArrayClosure " wat)))
          (check-false (regexp-match? #rx"type [$]Continuation5 " wat))))
      (test-case "five private captures stay inline, six fall back, forwarding preserves values"
        (define wat
          (check-program work "widths"
            '(let ()
               (define (five n)
                 (define (walk i a b c d k)
                   (if (< i 1) (k 0)
                       (walk (sub1 i) b c d a (lambda (x) (k (+ x a b c d))))))
                 (walk n 1 2 3 4 (lambda (x) (values x 5))))
               (define (six n)
                 (define (walk i a b c d e k)
                   (if (< i 1) (k 0)
                       (walk (sub1 i) b c d e a (lambda (x) (k (+ x a b c d e))))))
                 (walk n 1 2 3 4 5 (lambda (x) x)))
               (let-values ([(v w) (five 7)]) (list v w (six 11))))))
        (check-true (regexp-match? #rx"struct.new [$]Continuation5 " wat))
        (check-true (regexp-match? #rx"struct.new [$]ArrayClosure " wat)))
      (test-case "a nested callback may forward k unchanged to the original worker"
        (define wat
          (check-program work "forward"
            '(let ()
               (define (start n offset)
                 (define (walk i k)
                   (if (< i 1) (k 10)
                       (walk 0 (lambda (x) (walk (- i 1) k)))))
                 (walk n (lambda (v) (+ v offset))))
               (list (start 1000 2) (start 0 -7)))))
        (check-true (regexp-match? #rx"return_call_ref [$]ContinuationCode " wat)))
      (test-case "preserve ordinary closures for observations, opaque inputs and non-tail calls"
        (define wat
          (check-program work "observed"
            '(let ()
               (define (inspect n)
                 (define (walk i k)
                   (if (zero? i) (k 3)
                       (if (procedure? k) (walk (sub1 i) (lambda (x) (k (+ x 1)))) 0)))
                 (walk n (lambda (x) x)))
               (define (escape n)
                 (define (walk i k)
                   (if (zero? i) k (walk (sub1 i) (lambda (x) (k (+ x 1))))))
                 (walk n (lambda (x) x)))
               (define (open n f)
                 (define (walk i k)
                   (if (zero? i) (k 7) (walk (sub1 i) (lambda (x) (k (+ x 1))))))
                 (walk n f))
               (define (after n)
                 (define (walk i k)
                   (if (zero? i) (k 10)
                       (walk (sub1 i) (lambda (x) (add1 (k x))))))
                 (walk n (lambda (x) x)))
               (list (inspect 2) ((escape 4) 20) (open 3 sub1) (after 5)))))
        (check-false (regexp-match? #rx"struct.new [$]Continuation" wat)))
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
