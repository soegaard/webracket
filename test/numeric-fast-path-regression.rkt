#lang racket/base

;; Run through tools/verify-separate.py tests with an explicit --racket.
(require racket/file racket/port racket/runtime-path racket/system rackunit
         "../pkgs/webracket-lib/compiler/cli-lib.rkt")

(define-runtime-path repo "..")

(define arithmetic
  '(let ()
     (define (calc x y) (list (+ x y) (- x y) (* x y)))
     (define (contract? f)
       (with-handlers ([exn:fail:contract? (lambda (_) #t)]) (f) #f))
     (define (special x y)
       (list (eqv? (* x y) -0.0) (eqv? (- x 0.0) -0.0)
             (eqv? (+ x x) -0.0) (eqv? (* 0 y) 0)))
     (define (is-nan x) (not (= x x)))
     (define (nan-results a b)
       (list (is-nan (+ a b)) (is-nan (- a a)) (is-nan (* a 0.0))))
     (list (calc 1.25 -2.0) (calc 1.25 2) (calc -3 0.5)
           (calc 1/2 2.0) (calc 1+2i 2) (calc 536870911 1)
           (special -0.0 3.0) (nan-results +inf.0 -inf.0)
           (contract? (lambda () (+ 0.0 'bad)))
           (contract? (lambda () (* 'bad 0.0)))
           (contract? (lambda () (- 1.0 #f))))))

(define vectors
  '(let ()
     (define (access v i)
       (define (checked f)
         (with-handlers ([exn:fail:contract? (lambda (_) 'contract)]) (f)))
       (list (checked (lambda () (vector-ref v i)))
             (checked (lambda () (void? (vector-set! v i 'changed))))
             (checked (lambda () (vector-ref v i)))))
     (define v (vector 'first 'last))
     (list (access v 0) (access v 1) (access '#(immutable) 0)
           (access v -1) (access v 2) (access v #f) (access v #\a)
           (access v 0.0) (access v 1099511627776) (access v -1099511627776)
           (access (vector) 0) (access 'bad 0) v)))

(define numeric-loop
  '(let ()
     (define (update v limit)
       (let loop ([i 0])
         (when (< i limit)
           (define x (vector-ref v i))
           (vector-set! v i (- (* x x) (+ x 1.25)))
           (loop (add1 i))))
       v)
     (define (attempt v)
       (with-handlers ([exn:fail:contract? (lambda (_) 'contract)]) (update v 1)))
     (list (update (vector 1.5 2 3/2 0.0) 4)
           (attempt '#(2)) (attempt (vector)) (attempt (vector 'bad)))))

;; check-program : path? string? datum? -> string?
;;   Check split Wasm against Racket and return the program WAT for inspection.
(define (check-program work name program)
  (define source (build-path work (string-append name ".rkt")))
  (write-to-file (list 'format "~s" program) source)
  (parameterize ([current-directory repo])
    (check-equal?
     (run-webracket-cli-command
      (parse-webracket-cli
       (vector "--split-runtime" "--no-stdlib" "--no-io-format-provider"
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
  (define work (make-temporary-file "numeric-fast-~a" 'directory (build-path repo "local")))
  (dynamic-wind
    void
    (lambda ()
      (test-case "two flonums and generic arithmetic fallbacks"
        (void (check-program work "arithmetic" arithmetic)))
      (test-case "checked vector reads, writes and fallback indices"
        (define wat (check-program work "vectors" vectors))
        (check-false (regexp-match? #rx"[(]func [$]loop-" wat)))
      (test-case "local helpers are shared by all eligible calls"
        (define wat (check-program work "numeric-loop" numeric-loop))
        (for ([name '("fl-add" "fl-sub" "fl-mul" "vector-ref" "vector-set!")])
          (define pattern (regexp (string-append "[(]func [$]loop-" name " ")))
          (check-equal? (length (regexp-match* pattern wat)) 1 name))))
    (lambda () (delete-directory/files work))))
