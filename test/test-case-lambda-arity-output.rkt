#lang racket

(require json rackunit racket/runtime-path)

(define-runtime-path repo "..")
(define-runtime-path fixtures "repro-case-lambda-arity")
(define work (simplify-path (make-temporary-file "case-lambda-arity-~a" 'directory (build-path repo "local"))))
(define source (build-path work "source"))
(define main (build-path source "main.rkt"))
(define repro (build-path source "repro.rkt"))
(define compiler (build-path repo "webracket.rkt"))
(define driver (build-path repo "pkgs/webracket-lib/compiler/build-modules.rkt"))
(define expected "caught\n(case-lambda-arity-ok)\n")
(define operations '())
(copy-directory/files fixtures source)

;; invoke! : string? path? list? -> string?
;;   Retain complete process output and require successful execution without errors.
(define (invoke! label executable args)
  (define out (open-output-string))
  (define err (open-output-string))
  (define started (current-inexact-milliseconds))
  (define status
    (parameterize ([current-directory repo] [current-output-port out] [current-error-port err]
                   [current-environment-variables (environment-variables-copy (current-environment-variables))])
      (putenv "WEBRACKET_COMPILE_SERVER" "0")
      (putenv "PLTCOLLECTS" (format "~a:~a:" source (build-path repo "pkgs")))
      (apply system*/exit-code executable (map ~a args))))
  (define stdout (get-output-string out))
  (define stderr (get-output-string err))
  (display-to-file stdout (build-path work (string-append label ".stdout.log")))
  (display-to-file stderr (build-path work (string-append label ".stderr.log")))
  (set! operations (append operations (list (hasheq 'case label 'status status 'stdout stdout 'stderr stderr
                                                    'milliseconds (- (current-inexact-milliseconds) started)))))
  (unless (zero? status) (error 'case-lambda-arity "~a: ~a~a" label stdout stderr))
  (check-equal? stderr "")
  stdout)

;; check-output! : string? path? string? -> void?
;;   Compare all output so an unexpected JavaScript console log cannot pass unnoticed.
(define (check-output! label host wanted)
  (define actual (invoke! label (find-executable-path "node") (list host)))
  (printf "~a actual output: ~s\n" label actual)
  (check-equal? actual (string-append wanted "#<void>\n")))

(test-case "saved repro and exception checks agree with native Racket"
  (check-equal? (invoke! "native-repro" (find-system-path 'exec-file) (list "-y" repro)) "caught\n")
  (check-equal? (invoke! "native-checks" (find-system-path 'exec-file) (list "-y" main)) expected))

(for ([mode '("--split-runtime" "--no-split-runtime")])
  (test-case (format "ordinary compilation preserves exceptions and exact output: ~a" mode)
    (define label (substring mode 2))
    (define dest (build-path work label))
    (invoke! (string-append label "-compile") (find-system-path 'exec-file)
             (list "-y" compiler "--node" "--no-stdlib" "--no-io-format-provider" mode
                   "--provider-cache-dir" (build-path work "provider-cache")
                   "--runtime-provider-cache-dir" (build-path work "runtime-cache")
                   "--dest" dest main))
    (check-output! label (build-path dest "main.js") expected)))

(test-case "separate compilation preserves exceptions and exact output across module imports"
  ;; Independent modules always link against a shared core runtime.
  (define result
    (string->jsexpr
     (invoke! "separate-compile" (find-system-path 'exec-file)
              (list "-y" driver "--node" "--prefix" "case-arity"
                    "--artifact-cache" (build-path work "artifacts")
                    "--dest" (build-path work "separate") main))))
  (check-equal? (hash-ref result 'compilations) 2)
  (check-output! "separate" (hash-ref result 'host) expected))

(call-with-output-file (build-path work "results.json")
  (lambda (out) (write-json (hasheq 'operations operations 'browsers '()) out) (newline out)))
(printf "RESULTS ~a\n" (build-path work "results.json"))
