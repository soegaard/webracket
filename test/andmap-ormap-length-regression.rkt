#lang racket

;; Run through tools/verify-separate.py tests with an explicit --racket.
(require json rackunit racket/runtime-path)

(define-runtime-path repo "..")
(define-runtime-path fixture "test-andmap-ormap-lengths.rkt")
(define work (simplify-path (make-temporary-file "andmap-ormap-lengths-~a" 'directory (build-path repo "local"))))
(define source (build-path work "repro.rkt"))
(define native (build-path work "native.rkt"))
(define compiler (build-path repo "webracket.rkt"))
(define expected-results
  (append
   (for/list ([label '(andmap-lengths ormap-lengths andmap-reversed ormap-reversed
                      andmap-short-first ormap-short-first andmap-short-second ormap-short-second
                      andmap-short-third ormap-short-third andmap-short-middle ormap-short-middle
                      andmap-empty-prefix ormap-empty-prefix andmap-improper ormap-improper
                      andmap-improper-later ormap-improper-later andmap-nonlist ormap-nonlist
                      andmap-nonprocedure ormap-nonprocedure andmap-long-mismatch ormap-long-mismatch)])
     (list label 'contract))
   '((andmap-zero-values arity)
     (ormap-multiple-values arity)
     (andmap-empty (results #t))
     (ormap-empty (results #f))
     (andmap-all-empty (results #t))
     (ormap-all-empty (results #f))
     (andmap-single (results 3))
     (ormap-single (results ok))
     (andmap-one-element (results 7))
     (ormap-one-element (results 7))
     (andmap-equal (results 6))
     (ormap-equal (results 4))
     (andmap-false (results #f))
     (ormap-false (results #f))
     (andmap-three (results 12))
     (ormap-three (results 9))
     (andmap-long (results 127))
     (ormap-long (results 127))
     (andmap-mismatch-no-calls (contract ()))
     (ormap-mismatch-no-calls (contract ()))
     (andmap-improper-no-calls (contract ()))
     (ormap-improper-no-calls (contract ()))
     (argument-order (contract (procedure first second)))
     (argument-error (contract (procedure first)))
     (andmap-call-order ((results 6) ((1 3) (2 4))))
     (andmap-short-circuit ((results #f) ((1 3))))
     (ormap-short-circuit ((results yes) ((1 3))))
     (ormap-call-order ((results #f) ((1 3) (2 4))))
     (empty-no-calls ((results (#t #f)) ()))
     (andmap-message #t)
     (ormap-message #t)
     (procedure-error-first #t)
     (improper-error-first #t))))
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
  (unless (zero? status) (error 'andmap-ormap-lengths "~a: ~a~a" label stdout stderr))
  (check-equal? stderr "")
  stdout)

(test-case "native Racket rejects unequal list lengths"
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
