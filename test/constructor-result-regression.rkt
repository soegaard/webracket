#lang racket

;; Run through tools/verify-separate.py tests with an explicit --racket.
(require json rackunit racket/runtime-path)

(define-runtime-path repo "..")
(define-runtime-path fixture "test-constructor-results.rkt")
(define work (simplify-path (make-temporary-file "constructor-results-~a" 'directory (build-path repo "local"))))
(define source (build-path work "repro.rkt"))
(define native (build-path work "native.rkt"))
(define compiler (build-path repo "webracket.rkt"))
(define expected-results
  (append
   (for/list ([label '(string-type vector-size vector-length-type bytes-range bytes-type
                      bytes-size bytes-fill empty-bytes-fill bytes-length-type string-char
                      string-size string-fill empty-string-fill string-length-type
                      vector-conversion bytes-conversion string-conversion append-type symbol-type keyword-type
                      immutable-string-char immutable-string-size immutable-string-copy immutable-string-conversion
                      mutable-string-char mutable-string-size mutable-string-copy mutable-string-conversion
                      immutable-bytes-range mutable-bytes-range)])
     (list label 'contract))
   (for/list ([label '(string-copy-arity zero-value-argument multiple-value-argument)])
     (list label 'arity))
   (for/list ([label '(empty-vector small-vector empty-bytes small-bytes empty-string small-string
                      copy-valid chars-valid bytes-valid)])
     (list label '(results #f)))
   (for/list ([label '(vector-conversion-valid bytes-conversion-valid string-conversion-valid append-valid
                      symbol-valid keyword-valid mutable-string-valid immutable-string-valid mutable-bytes-valid)])
     (list label '(results #t)))
   '((immutable-bytes-valid (results #f))
     (safe-box (results #f))
     (safe-vector (results #t))
     (effects-bad-size (contract (size fill)))
     (effects-good ((results #f) (size fill after)))
     (effects-argument-error (contract (size)))
     (effects-argument-values (arity (size)))
     (effects-copy (contract (argument)))
     (shadowed-copy (results #t))
     (shadowed-vector (results #t))
     (string-origin #t)
     (vector-origin #t))))
(define expected (format "~s\n" expected-results))
(define operations '())
(copy-file fixture source)
(display-to-file
 (string-append "#lang racket\n(require racket/mutability racket/symbol racket/keyword)\n" (file->string fixture))
 native)

;; invoke! : string? path? list? [#:failure (or/c string? #f)] -> string?
;;   Retain complete output so wrong results cannot hide behind an exit code.
;; The optional failure fragment defaults to #f, requiring success and no stderr.
(define (invoke! label executable args #:failure [failure #f])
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
  (cond
    [failure
     (check-not-equal? status 0)
     (check-true (string-contains? (string-append stdout stderr) failure))]
    [else
     (unless (zero? status) (error 'constructor-results "~a: ~a~a" label stdout stderr))
     (check-equal? stderr "")])
  stdout)

(test-case "native Racket retains constructor contract and size errors"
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

;; These direct primitive calls with too few arguments are rejected during lowering.
;; Require that behavior in both simplifier modes instead of letting a result
;; fold hide the error. Catchable runtime arity errors are a separate feature.
(define rejected-constructors '(make-vector make-bytes make-string))
(test-case "native constructors reject missing arguments"
  (parameterize ([current-namespace (make-base-namespace)])
    (for ([constructor (in-list rejected-constructors)])
      (check-exn exn:fail:contract:arity? (lambda () (eval `(immutable? (,constructor))))))))

(for ([constructor (in-list rejected-constructors)])
  (define arity-source (build-path work (format "~a-arity.rkt" constructor)))
  (display-to-file (format "(immutable? (~a))\n" constructor) arity-source)
  (for* ([runtime '("--split-runtime" "--no-split-runtime")]
         [simplify? '(#f #t)])
    (define label (format "~a-arity-~a-simplify-~a" constructor (substring runtime 2) simplify?))
    (test-case label
      (invoke! label (find-system-path 'exec-file)
               (append (list "-y" compiler "--node" "--no-stdlib" "--no-io-format-provider" runtime
                             "--dest" (build-path work label))
                       (if simplify? '("--enable-simplify") '())
                       (list arity-source))
               #:failure (format "too few arguments: ~a" constructor)))))

(call-with-output-file (build-path work "results.json")
  (lambda (out) (write-json (hasheq 'operations operations 'browsers '()) out) (newline out)))
(printf "RESULTS ~a\n" (build-path work "results.json"))
