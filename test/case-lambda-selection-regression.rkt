#lang racket

;; Run through tools/verify-separate.py tests with an explicit --racket.
(require json rackunit racket/runtime-path)

(define-runtime-path repo "..")
(define-runtime-path fixture "test-case-lambda-selection.rkt")
(define work (simplify-path (make-temporary-file "case-lambda-selection-~a" 'directory (build-path repo "local"))))
(define source (build-path work "repro.rkt"))
(define native (build-path work "native.rkt"))
(define native-repros (build-path work "native-repros.rkt"))
(define compiler (build-path repo "webracket.rkt"))
(define expected-results
  '((rest-first first)
    (dotted-first first)
    (duplicate-fixed first)
    (fixed-first (fixed 7))
    (fixed-skipped (rest 7 8))
    (zero-rest ())
    (zero-fixed fixed)
    (dotted-minimum (8 ()))
    (dotted-two-required (1 2 ()))
    (dotted-rest (1 (2 3)))
    (dotted-skipped (fixed 1))
    (overlapping-rest (first (1 2 3)))
    (overlapping-dotted (1 (2 3)))
    (empty-rest-after-dotted ())
    (multiple-values (first 1 2))
    (zero-values ())
    (lexical-binding (outer (argument)))
    (evaluation-order ((a (b c)) (a b c body-1 body-2)))
    (unmatched-effects (#t (a b)))
    (unmatched-dotted #t)
    (empty-case-lambda #t)))
(define expected (format "~s\n" expected-results))
(define operations '())
(copy-file fixture source)

;; native-runtime-dispatch : any/c -> any/c
;;   Use runtime dispatch in the native oracle, leaving the Wasm fixture unchanged.
;; Racket CS 9.3.0.2 incorrectly skips an earlier rest clause in some immediate
;; calls when the rest list is empty. `apply` follows the documented first-match
;; semantics. Keep both original repros as direct native calls as well.
(define (native-runtime-dispatch form)
  (match form
    [(list 'quote _) form]
    [`((case-lambda ,clauses ...) ,args ...)
     `(apply (case-lambda ,@(map native-runtime-dispatch clauses))
             (list ,@(map native-runtime-dispatch args)))]
    [(cons a d) (cons (native-runtime-dispatch a) (native-runtime-dispatch d))]
    [_ form]))

(define fixture-forms
  (call-with-input-file fixture
    (lambda (in) (for/list ([form (in-port read in)]) form))))
(call-with-output-file native
  (lambda (out)
    (displayln "#lang racket" out)
    (for ([form (in-list fixture-forms)])
      (writeln (native-runtime-dispatch form) out))))
(call-with-output-file native-repros
  (lambda (out)
    (displayln "#lang racket" out)
    (match (last fixture-forms)
      [`(displayln (list ,a ,b ,_ ...))
       (writeln `(displayln (list ,a ,b)) out)])))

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
  (unless (zero? status) (error 'case-lambda-selection "~a: ~a~a" label stdout stderr))
  (check-equal? stderr "")
  stdout)

(test-case "both exact repros select the first clause in native Racket"
  (check-equal? (invoke! "native-repros" (find-system-path 'exec-file) (list "-y" native-repros))
                (format "~s\n" (take expected-results 2))))

(test-case "native runtime dispatch agrees with all expected results"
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
