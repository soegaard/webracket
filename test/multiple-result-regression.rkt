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
        (check-regexp-match #rx"[(]global.get [$]runtime-empty-args[)]" wat))
      (test-case "fixed first arms expose bindings through a local location helper"
        (define program
          '(let ([in (open-input-string "abc")])
             (define (location in adjust?)
               (if adjust?
                   (call-with-values (lambda () (port-next-location in))
                     (case-lambda
                       [(line col pos) (values line col (+ pos 1))]
                       [args (error 'wrong-arity)]))
                   (port-next-location in)))
             (define (get adjust?)
               (call-with-values (lambda () (location in adjust?))
                 (case-lambda
                   [(line col pos) (list pos col line)]
                   [args (error 'wrong-arity)])))
             (port-count-lines! in)
             (read-char in)
             (list (get #f) (get #t))))
        (define wat (check-program work "location-binding" program))
        (check-regexp-match #rx"[(]return_call [$]port-next-location[.]results " wat)
        (check-false (regexp-match? #rx"[(](return_)?call [$]call-with-values " wat)))
      (test-case "location triples use native results and preserve the boxed entry"
        (define program
          '(let ([in (open-input-string "a\nb")] [out (open-output-string)])
             (define (direct p)
               (let-values ([(line col pos) (port-next-location p)])
                 (list line col pos)))
             (define (indirect f p)
               (call-with-values (lambda () (f p)) list))
             (port-count-lines! in)
             (port-count-lines! out)
             (read-char in)
             (read-char in)
             (write-char #\x out)
             (list (direct in) (direct out) (indirect port-next-location in)
                   (indirect port-next-location out))))
        (define wat (check-program work "location" program))
        (check-regexp-match #rx"[(]call [$]port-next-location[.]results " wat)
        (check-false (regexp-match? #rx"[(]call [$]expect-n-values " wat))
        (void (check-program work "location-combined" program #f)))
      (test-case "a wrong location result count retains the arity check"
        (define wat
          (check-program work "location-count"
            '(with-handlers ([exn:fail:contract:arity? (lambda (e) 'wrong-count)])
               (let-values ([(line pos) (port-next-location (open-input-string ""))])
                 (list line pos)))))
        (check-regexp-match #rx"[(]call [$]expect-n-values " wat))
      (test-case "case receivers preserve first match, fallback and uncertain counts"
        (define program
          '(let ()
             (define (vary x) (if x (values 1 2) (values 1 2 3)))
             (define (run x)
               (call-with-values (lambda () (vary x))
                 (case-lambda [(a b) (+ a b)] [args args])))
             (list (run #t) (run #f)
                   (call-with-values (lambda () (values 1 2))
                     (case-lambda [args 'first] [(a b) 'wrong]))
                   (call-with-values (lambda () (values 3 4))
                     (case-lambda [(a b c) 'wrong] [args args]))
                   (let ([port-next-location (lambda (p) (values p p))])
                     (call-with-values (lambda () (port-next-location 9))
                       (case-lambda [(a b c) 'wrong] [args args]))))))
        (define wat (check-program work "case-fallback" program))
        (check-regexp-match #rx"[(](return_)?call [$]call-with-values " wat))
      (test-case "immediate receivers preserve scope, mutation and evaluation order"
        (define program
          '(let ([seen '()] [x 17])
             (define (record v) (set! seen (cons v seen)) v)
             (define f
               (call-with-values
                (lambda () (values (record x) (record 4)))
                (lambda (x y)
                  (set! x (record (+ x y)))
                  (lambda () (list x y)))))
             (list (f) seen x)))
        (define wat (check-program work "immediate" program))
        (check-false (regexp-match? #rx"[(](return_)?call [$]call-with-values " wat)))
      (test-case "recursive fixed producers expose the receiver's tail loop"
        (define kernel (file->list (build-path repo "benchmarks/closures/kernels/egcd.sch")))
        (define wat (check-program work "egcd" `(let () ,@kernel (egcd 4096 30030))))
        (check-false (regexp-match? #rx"[(](return_)?call [$]call-with-values " wat))
        (check-regexp-match #rx"[(]loop " wat)
        (check-regexp-match #rx"[(]func [$]label[.][^ ]+[.]results " wat)
        (check-false (regexp-match? #rx"[(]call [$]expect-n-values " wat))
        ;; Only the adapter for generic calls still packages a triple.
        (check-equal? (length (regexp-match* #rx"[(]array.new_fixed [$]Values 3 " wat)) 1))
      (test-case "two results cross scoped calls in order and generic callers still work"
        (define program
          '(let ()
             (define (parts a b)
               (if (< a b) (values a b)
                   (let-values ([(x y) (parts (- a b) b)])
                     (values x (+ y 1)))))
             (define (generic p) (call-with-values (lambda () (p 9 2)) list))
             (define (collect i)
               (let-values ([(u v) (parts (+ i 1) 3)])
                 (list u v (generic parts))))
             (list (collect 13) (collect 1))))
        (define wat (check-program work "pair" program))
        (check-regexp-match #rx"[(]func [$]label[.][^ ]+[.]results " wat)
        (void (check-program work "pair-combined" program #f)))
      (test-case "immediate results evaluate once in order before simultaneous binding"
        (define program
          '(let ([seen '()] [x 17])
             (define (record v) (set! seen (cons v seen)) v)
             (let-values ([(x y) (values (record 1) (record x))])
               (list x y seen))))
        (define wat (check-program work "immediate-pair" program))
        (check-false (regexp-match? #rx"[(]array.new_fixed [$]Values 2 " wat))
        (check-false (regexp-match? #rx"[(]call [$]expect-n-values " wat)))
      (test-case "four values cross a scoped call and keep the generic adapter"
        (define program
          '(let ()
             (define (four x) (values x (+ x 1) (+ x 2) (+ x 3)))
             (define (run x)
               (let-values ([(a b c d) (four (+ x 1))])
                 (list d b c a)))
             (list (run 6) (call-with-values (lambda () (four 10)) list))))
        (define wat (check-program work "four" program))
        (check-regexp-match #rx"[(]func [$]label[.][^ ]+[.]results " wat)
        (check-equal? (length (regexp-match* #rx"[(]array.new_fixed [$]Values 4 " wat)) 1)
        (check-false (regexp-match? #rx"[(]call [$]expect-n-values " wat)))
      (test-case "immediate result counts must match exactly"
        (void (check-program work "immediate-count"
                '(with-handlers ([exn:fail:contract:arity? (lambda (e) 'wrong-count)])
                   (let-values ([(a b) (values 1 2 3 4)]) (list a b))))))
      (test-case "mixed return widths keep generic checks"
        (define program
          '(let ()
             (define (mixed x)
               (if (zero? x) (values 1 2) (values 3 4 5)))
             (define (run i)
               (if (zero? i)
                   (let-values ([(a b) (mixed i)]) (list a b))
                   (let-values ([(a b c) (mixed i)]) (list a b c))))
             (list (run 0) (run 1))))
        (define wat (check-program work "mixed" program))
        (check-false (regexp-match? #rx"[(]func [$]label[.][^ ]+[.]results " wat))
        (check-regexp-match #rx"[(]call [$]expect-n-values " wat))
      (test-case "unknown counts, rest formals and reassigned producers retain dispatch"
        (define program
          '(let ()
             (define (vary x)
               (if x (values 1 2) (values 3 4 5)))
             (define (changing) (values 1 2))
             (define (use x)
               (call-with-values (lambda () (vary x)) (lambda (a b) (+ a b))))
             (set! changing (lambda () (values 5 6)))
             (list (use #t)
                   (call-with-values (lambda () (values 3 4)) (lambda xs xs))
                   (call-with-values (lambda () (changing)) (lambda (a b) (* a b)))
                   (let ([call-with-values (lambda (p q) (q 7 8))])
                     (call-with-values (lambda () (values 9 10)) (lambda (a b) (+ a b)))))))
        (define wat (check-program work "fallback" program))
        (check-equal? (length (regexp-match* #rx"[(](return_)?call [$]call-with-values " wat)) 3))
      (test-case "the consumer can tail-call through the generic runtime"
        (void (check-program work "tail"
                '(let loop ([i 50000])
                   (if (zero? i) i
                       (call-with-values (lambda () (- i 1)) loop)))))))
    (lambda () (delete-directory/files work))))
