#lang racket

;; Run through tools/verify-separate.py tests with an explicit --racket.
(require json rackunit racket/runtime-path)

(define-runtime-path repo "..")
(define-runtime-path fixture "test-trivial-let-values.rkt")
(define work (simplify-path (make-temporary-file "trivial-let-values-~a" 'directory (build-path repo "local"))))
(define source (build-path work "repro.rkt"))
(define native (build-path work "native.rkt"))
(define compiler (build-path repo "webracket.rkt"))
(define expected-results
  '((many arity)
    (zero arity)
    (late-many arity)
    (late-zero arity)
    (unknown-many arity)
    (unknown-zero arity)
    (unknown-one (results 7))
    (nested-many arity)
    (nested-zero arity)
    (pure-multiple-values arity)
    (wrapped-many arity)
    (wrapped-late-many arity)
    (shadowed-car arity)
    (shadowed-values arity)
    (constant (results 7))
    (variable (results 17))
    (primitive (results 8))
    (false (results #f))
    (empty-list (results ()))
    (one-value (results 42))
    (body-many (results 7 8))
    (body-zero (results))
    (discarded-many arity)
    (discarded-zero arity)
    (effects-many (arity (rhs)))
    (effects-late-zero (arity (rhs)))
    (effects-body-blocked (arity (rhs)))
    (effects-one ((results 7) (rhs body)))
    (effects-begin0 (arity (tail)))
    (many-count #t)
    (zero-count #t)))
(define expected (format "~s\n" expected-results))
(define operations '())
(copy-file fixture source)
(display-to-file (string-append "#lang racket\n" (file->string fixture)) native)

;; invoke! : string? path? list? -> string?
;;   Retain complete output so wrong results cannot hide behind an exit code.
(define (invoke! label executable args)
  (define out (open-output-string))
  (define err (open-output-string))
  (define status
    (parameterize ([current-directory repo] [current-output-port out] [current-error-port err]
                   [current-environment-variables (environment-variables-copy (current-environment-variables))])
      (putenv "WEBRACKET_COMPILE_SERVER" "0")
      (apply system*/exit-code executable (map ~a args))))
  (define stdout (get-output-string out))
  (define stderr (get-output-string err))
  (display-to-file stdout (build-path work (string-append label ".stdout.log")))
  (display-to-file stderr (build-path work (string-append label ".stderr.log")))
  (set! operations (append operations (list (hasheq 'case label 'status status 'stdout stdout 'stderr stderr))))
  (unless (zero? status) (error 'trivial-let-values "~a: ~a~a" label stdout stderr))
  (check-equal? stderr "")
  stdout)

(test-case "native Racket retains the single-value check"
  (check-equal? (invoke! "native" (find-system-path 'exec-file) (list "-y" native)) expected))

(for* ([runtime '("--split-runtime" "--no-split-runtime")]
       [simplify? '(#f #t)])
  (define label (format "~a-simplify-~a" (substring runtime 2) simplify?))
  (test-case label
    (define dest (build-path work label))
    (dynamic-wind
      void
      (lambda ()
        (invoke! (string-append label "-compile") (find-system-path 'exec-file)
                 (append (list "-y" compiler "--node" "--no-stdlib" "--no-io-format-provider" runtime
                               "--dest" dest "--dump-passes" (build-path work (string-append label "-passes"))
                               "--dump-passes-limit" "4")
                         (if simplify? '("--enable-simplify") '())
                         (list source)))
        (define actual (invoke! label (find-executable-path "node") (list (build-path dest "repro.js"))))
        (printf "~a actual output: ~s\n" label actual)
        (check-equal? actual (string-append expected "#<void>\n")))
      (lambda () (when (directory-exists? dest) (delete-directory/files dest))))))

(call-with-output-file (build-path work "results.json")
  (lambda (out) (write-json (hasheq 'operations operations 'browsers '()) out) (newline out)))
(printf "RESULTS ~a\n" (build-path work "results.json"))
