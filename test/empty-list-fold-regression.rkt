#lang racket

;; Run through tools/verify-separate.py tests with an explicit --racket.
(require json rackunit racket/runtime-path)

(define-runtime-path repo "..")
(define-runtime-path fixture "test-empty-list-folds.rkt")
(define work (simplify-path (make-temporary-file "empty-list-folds-~a" 'directory (build-path repo "local"))))
(define source (build-path work "repro.rkt"))
(define native (build-path work "native.rkt"))
(define compiler (build-path repo "webracket.rkt"))
(define expected-results
  (append
   (for/list ([label '(andmap-procedure memf-procedure andmap-empty-procedure
                      ormap-procedure ormap-empty-procedure assf-procedure findf-procedure remf-procedure filter-procedure
                      memf-empty-procedure assf-empty-procedure findf-empty-procedure remf-empty-procedure filter-empty-procedure
                      memf-predicate-arity assf-predicate-arity findf-predicate-arity remf-predicate-arity filter-predicate-arity
                      andmap-invalid-list ormap-invalid-list discarded-andmap unused-memf)])
     (list label 'contract))
   (for/list ([label '(zero-value-procedure multiple-value-procedure zero-value-list multiple-value-list)])
     (list label 'arity))
   '((empty-memf ((results #f) ()))
     (empty-assf ((results #f) ()))
     (empty-findf ((results #f) ()))
     (empty-remf ((results ()) ()))
     (empty-filter ((results ()) ()))
     (empty-andmap ((results #t) ()))
     (empty-ormap ((results #f) ()))
     (empty-andmap-lists ((results #t) ()))
     (empty-ormap-lists ((results #f) ()))
     (nonempty-memf (results (3 4)))
     (nonempty-assf (results (3 . b)))
     (nonempty-findf (results 3))
     (nonempty-remf (results (2 4 5)))
     (nonempty-filter (results (1 3)))
     (nonempty-andmap (results 3))
     (nonempty-ormap (results ok))
     (variadic-predicate (results #f))
     (case-lambda-predicate (results ()))
     (effects-invalid-procedure (contract (procedure list)))
     (effects-valid ((results #t) (procedure first-list second-list after)))
     (effects-argument-error (contract (procedure)))
     (effects-argument-values (arity (procedure)))
     (effects-wrong-arity (contract (procedure list)))
     (effects-short-circuit ((results #f) (predicate predicate)))
     (shadowed-andmap (results (shadowed () (#t))))
     (shadowed-memf (results (shadowed 17 ())))
     (safe-member-effects ((results #f) (argument)))
     (safe-remove-effects ((results ()) (argument)))
     (andmap-origin #t)
     (memf-origin #t)
     (filter-origin #t))))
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
  (unless (zero? status) (error 'empty-list-folds "~a: ~a~a" label stdout stderr))
  (check-equal? stderr "")
  stdout)

(test-case "native Racket validates procedures for empty-list operations"
  (check-equal? (invoke! "native" (find-system-path 'exec-file) (list "-y" native)) expected))

(for* ([runtime '("--split-runtime" "--no-split-runtime")]
       [simplify? '(#f #t)])
  (define label (format "~a-simplify-~a" (substring runtime 2) simplify?))
  (test-case label
    (define dest (build-path work label))
    (invoke! (string-append label "-compile") (find-system-path 'exec-file)
             (append (list "-y" compiler "--node" "--no-stdlib" "--no-io-format-provider" runtime
                           "--dest" dest "--dump-passes" (build-path work (string-append label "-passes"))
                           "--dump-passes-limit" "4")
                     (if simplify? '("--enable-simplify") '())
                     (list source)))
    (define actual (invoke! label (find-executable-path "node") (list (build-path dest "repro.js"))))
    (printf "~a actual output: ~s\n" label actual)
    (check-equal? actual (string-append expected "#<void>\n"))))

(call-with-output-file (build-path work "results.json")
  (lambda (out) (write-json (hasheq 'operations operations 'browsers '()) out) (newline out)))
(printf "RESULTS ~a\n" (build-path work "results.json"))
