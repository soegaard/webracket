#lang racket

;; Run through tools/verify-separate.py tests with an explicit --racket.
(require json rackunit racket/runtime-path)

(define-runtime-path repo "..")
(define-runtime-path fixture "test-prefab-literals.rkt")
(define-runtime-path auto-fixture "test-prefab-auto.rkt")
(define work (simplify-path (make-temporary-file "prefab-literals-~a" 'directory (build-path repo "local"))))
(define source (build-path work "source"))
(define bootstrap (build-path source "bootstrap.rkt"))
(define native (build-path source "native.rkt"))
(define main (build-path source "main.rkt"))
(define compiler (build-path repo "webracket.rkt"))
(define driver (build-path repo "pkgs/webracket-lib/compiler/build-modules.rkt"))
(define operations '())
(make-directory* source)
(copy-file fixture bootstrap)
(define body (file->string fixture))
(display-to-file (string-append "#lang racket\n" body) native)
(display-to-file (string-append "#lang webracket/base\n(provide prefab-literal-point)\n" body)
                 (build-path source "literals.rkt"))
(display-to-file
 "#lang webracket/base\n(require \"literals.rkt\")\n(unless (eq? (prefab-literal-point) (prefab-literal-point)) (error 'prefab-literal \"lost identity across a module import\"))\n"
 main)

;; invoke! : string? path? list? -> string?
;;   Retain complete output and require a successful process with no errors.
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
  (unless (zero? status) (error 'prefab-literals "~a: ~a~a" label stdout stderr))
  (check-equal? stderr "")
  stdout)

;; check-output! : string? path? string? -> void?
;;   Require the original repro and every labeled result to match native Racket.
(define (check-output! label host wanted)
  (define actual (invoke! label (find-executable-path "node") (list host)))
  (printf "~a actual output: ~s\n" label actual)
  (check-equal? actual (string-append wanted "#<void>\n")))

;; compile! : string? path? string? -> path?
;;   Compile a module or module-free fixture with the requested runtime layout.
(define (compile! label input mode)
  (define dest (build-path work label))
  (invoke! (string-append label "-compile") (find-system-path 'exec-file)
           (list "-y" compiler "--node" "--no-stdlib" "--no-io-format-provider" mode
                 "--provider-cache-dir" (build-path work "provider-cache")
                 "--runtime-provider-cache-dir" (build-path work "runtime-cache")
                 "--dest" dest input))
  (build-path dest (path-replace-extension (file-name-from-path input) ".js")))

(define expected (invoke! "native" (find-system-path 'exec-file) (list "-y" native)))
(test-case "native oracle includes the original repro and ten true results"
  (define in (open-input-string expected))
  (check-equal? (read in) 'point)
  (define rows (read in))
  (check-equal? (length rows) 10)
  (for ([row (in-list rows)])
    (check-true (second row) (~a (first row))))
  (check-true (eof-object? (read in)))
  (check-equal? (invoke! "native-modules" (find-system-path 'exec-file) (list "-y" main)) expected))

(for* ([mode '("--split-runtime" "--no-split-runtime")]
       [input (list bootstrap main)])
  (define label (format "~a-~a" (substring mode 2) (path->string (file-name-from-path input))))
  (test-case (format "quoted prefab values and identity: ~a" label)
    (check-output! label (compile! label input mode) expected)))

(test-case "separate compilation preserves prefab values across module imports"
  (define result
    (string->jsexpr
     (invoke! "separate-compile" (find-system-path 'exec-file)
              (list "-y" driver "--node" "--prefix" "prefab-literals"
                    "--artifact-cache" (build-path work "artifacts")
                    "--dest" (build-path work "separate") main))))
  (check-equal? (hash-ref result 'compilations) 2)
  (check-output! "separate" (hash-ref result 'host) expected))

(test-case "existing prefab automatic-field checks retain all true results"
  (define auto-source (build-path source "prefab-auto.rkt"))
  (define auto-native (build-path source "prefab-auto-native.rkt"))
  ;; display leaves string labels unquoted. Print just the boolean results so
  ;; the bootstrap reader check cannot mistake words in labels for outcomes.
  (define auto-body
    (string-append "(displayln (map (lambda (row) (car (cdr row))) (let ()\n"
                   (file->string auto-fixture) "\n)))\n"))
  (display-to-file auto-body auto-source)
  (display-to-file (string-append "#lang racket\n" auto-body) auto-native)
  (define auto-expected (invoke! "auto-native" (find-system-path 'exec-file) (list "-y" auto-native)))
  (define results (read (open-input-string auto-expected)))
  (check-true (pair? results))
  (for ([result (in-list results)] [i (in-naturals 1)])
    (check-true result (format "prefab-auto case ~a" i)))
  (for ([mode '("--split-runtime" "--no-split-runtime")])
    (define label (string-append "auto-" (substring mode 2)))
    (check-output! label (compile! label auto-source mode) auto-expected)))

(call-with-output-file (build-path work "results.json")
  (lambda (out) (write-json (hasheq 'operations operations 'browsers '()) out) (newline out)))
(printf "RESULTS ~a\n" (build-path work "results.json"))
