#lang racket/base

;;; Measure Closure-Conversion Analysis Test Basics
;;;

;; Closure analysis runs in every compilation. Measure each suite once and
;; report compile time, WAT size and execution status for the current compiler.
;; Run from the repository root with racket tools/measure-cc-analysis-test-basics.rkt.
;; Prebuilding webracket.rkt with raco make keeps driver compilation out of the timings.

;;; Imports

;; The benchmark uses subprocess capture for compiler runs, filesystem helpers
;; for temporary outputs, and formatting helpers for readable timing tables.

(require racket/file
         racket/format
         racket/path
         racket/port
         racket/runtime-path
         racket/string
         racket/system)


;;; Result Records

;; These structs carry the per-suite compile/run transcript and the static suite
;; configuration used to produce it.

;; suite-result : boolean? real? exact-nonnegative-integer? boolean? boolean? string? string? path-string? -> suite-result?
;;   Summary of compile/run results for one benchmark.
(struct suite-result (compile-ok? compile-ms wat-size run-ok? saw-#f? stdout stderr dest-dir)
  #:transparent)

;; suite-config : string? path? path? (listof string?) boolean? -> suite-config?
;;   Benchmark configuration for one source program.
(struct suite-config (name source-file cwd compile-args run-under-node?)
  #:transparent)


;;; Repository Paths

;; Runtime paths keep the configured suites and example source files stable no
;; matter where the benchmark is launched from.

;; repo-dir : path?
;;   Absolute path to the repository root.
(define-runtime-path repo-dir "..")
(define repo-root
  (simplify-path repo-dir))

;; make-suite-path : string? -> path?
;;   Construct the absolute path to a test suite in `test/`.
(define (make-suite-path name)
  (build-path repo-root "test" name))

;; make-example-path : string? string? -> path?
;;   Construct the absolute path to an example source file.
(define (make-example-path dir name)
  (build-path repo-root "examples" dir name))


;;; Subprocess Helpers

;; These helpers resolve external tools and run compiler/Node commands while
;; capturing transcripts and elapsed wall time.

;; ensure-executable : string? -> path?
;;   Resolve an executable from PATH or fail with a helpful error.
(define (ensure-executable name)
  (or (find-executable-path name)
      (error 'measure-cc-analysis-test-basics
             "required executable not found in PATH: ~a"
             name)))

;; run-command/capture : path-string? path-string? string? ... -> (values boolean? string? string? real?)
;;   Run a command under `cwd`, capturing stdout/stderr and elapsed wall time in ms.
(define (run-command/capture cwd exe . args)
  (define out (open-output-string))
  (define err (open-output-string))
  (define t0  (current-inexact-milliseconds))
  (define ok?
    (parameterize ([current-directory cwd]
                   [current-output-port out]
                   [current-error-port err])
      (apply system* exe args)))
  (define t1 (current-inexact-milliseconds))
  (values ok?
          (get-output-string out)
          (get-output-string err)
          (- t1 t0)))


;;; Compilation

;; compile-suite : suite-config? path? path? path? -> suite-result?
;;   Compile a benchmark in dest-dir and run it under Node if requested.
(define (compile-suite suite racket-exe node-exe dest-dir)
  (define source-file
    (suite-config-source-file suite))
  (define source-base
    (file-name-from-path source-file))
  (define compile-args
    (append (list (path->string (build-path repo-root "webracket.rkt")))
            (suite-config-compile-args suite)
            (list "--dest"
                  (path->string dest-dir)
                  (path->string source-file))))
  (define-values (compile-ok? compile-stdout compile-stderr compile-ms)
    (apply run-command/capture (suite-config-cwd suite) racket-exe compile-args))
  (define wat-path
    (build-path dest-dir
                (path-replace-extension source-base ".wat")))
  (define js-path
    (build-path dest-dir
                (path-replace-extension source-base ".js")))
  (define wat-size
    (if (file-exists? wat-path)
        (file-size wat-path)
        0))
  (cond
    [compile-ok?
     (define-values (run-ok? run-stdout run-stderr _run-ms)
       (if (suite-config-run-under-node? suite)
           (run-command/capture dest-dir
                                node-exe
                                (path->string js-path))
           (values #t "" "" 0.0)))
     (suite-result #t
                   compile-ms
                   wat-size
                   run-ok?
                   (regexp-match? #rx"#f" run-stdout)
                   run-stdout
                   (string-append compile-stderr run-stderr)
                   dest-dir)]
    [else
     (suite-result #f
                   compile-ms
                   wat-size
                   #f
                   #t
                   compile-stdout
                   compile-stderr
                   dest-dir)]))


;;; Reporting

;; result-status : suite-result? -> string?
;;   Short textual status for a suite result.
(define (result-status r)
  (cond
    [(not (suite-result-compile-ok? r)) "compile failed"]
    [(not (suite-result-run-ok? r))     "run failed"]
    [(suite-result-saw-#f? r)           "output contains #f"]
    [else                              "ok"]))

;; format-duration-ms : real? -> string?
;;   Format milliseconds as minutes plus seconds.
(define (format-duration-ms ms)
  (define sign (if (negative? ms) "-" ""))
  (define abs-ms (abs ms))
  (define total-seconds (/ abs-ms 1000.0))
  (define minutes
    (inexact->exact
     (floor (/ total-seconds 60.0))))
  (define seconds (- total-seconds (* minutes 60.0)))
  (if (zero? minutes)
      (format "~a~as" sign (~r seconds #:precision '(= 1)))
      (format "~a~am ~as"
              sign
              minutes
              (~r seconds #:precision '(= 1)))))

;; format-bytes->mb : exact-nonnegative-integer? -> string?
;;   Format a byte count in MB (10^6 bytes).
(define (format-bytes->mb n)
  (format "~a MB"
          (~r (/ n 1000000.0) #:precision '(= 3))))

;; report-result : suite-result? -> void?
;;   Print a compact summary for one benchmark.
(define (report-result r)
  (printf "  status:       ~a\n" (result-status r))
  (printf "  compile time: ~a\n" (format-duration-ms (suite-result-compile-ms r)))
  (printf "  wat size:     ~a\n" (format-bytes->mb (suite-result-wat-size r)))
  (printf "  dest:         ~a\n" (path->string (suite-result-dest-dir r)))
  (unless (string=? (string-trim (suite-result-stderr r)) "")
    (printf "  stderr:\n")
    (for ([line (in-list (string-split (string-trim (suite-result-stderr r)) "\n"))])
      (printf "    ~a\n" line))))

;; measure-suite : suite-config? -> boolean?
;;   Report the current compiler's result and stop on failed checks.
(define (measure-suite suite)
  (define output (build-path repo-root "local"))
  (make-directory* output)
  (define dest (make-temporary-file "measure-cc-~a" 'directory output))
  (define result
    (compile-suite suite (find-system-path 'exec-file) (ensure-executable "node") dest))
  (printf "Measured ~a\n" (suite-config-name suite))
  (report-result result)
  (and (suite-result-compile-ok? result)
       (suite-result-run-ok? result)
       (not (suite-result-saw-#f? result))))

;;; Command-Line Entry Point

;; The main body runs the narrow gate first and only proceeds to broader suites
;; when the earlier measurement passes.

;; main : -> void?
;;   Run the focused suite first, then measure `test-basics.rkt` if it passes.
(define (main)
  (define test-letrec-suite
    (suite-config "test-letrec.rkt"
                  (make-suite-path "test-letrec.rkt")
                  repo-root
                  '("--no-stdlib")
                  #t))
  (define test-basics-suite
    (suite-config "test-basics.rkt"
                  (make-suite-path "test-basics.rkt")
                  repo-root
                  '("--no-stdlib")
                  #t))
  (define pict-suite
    (suite-config "examples/pict/pict.rkt"
                  (make-example-path "pict" "pict.rkt")
                  (build-path repo-root "examples" "pict")
                  '("--browser" "--ffi" "dom" "--ffi" "standard")
                  #f))
  (for ([suite (in-list (list test-letrec-suite test-basics-suite pict-suite))])
    (unless (measure-suite suite)
      (exit 1))))

(module+ main (main))
