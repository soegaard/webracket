#lang racket

(require json rackunit racket/runtime-path
         "support/primitive-date-time-cases.rkt")

(define-runtime-path repo "..")
(define-runtime-path boundary "test-runtime-date-global-boundary.rkt")
(define work (simplify-path (make-temporary-file "primitive-date-time-browser-~a" 'directory (build-path repo "local"))))
(define source (build-path work "main.rkt"))
(define cases (take date-time-repros 3))
(define expected
  `(date-time-ok ,@(map (lambda (row) (cadr (caddr row))) cases) 2147483648 -1 #t))

(call-with-output-file source
  (lambda (out)
    (displayln "#lang webracket/base" out)
    (writeln '(require (only-in webracket/unsafe/standard js-eval)) out)
    (writeln
     `(displayln
       (list 'date-time-ok ,@(map cadr cases)
             (begin (js-eval "globalThis.dateTimeRegressionClock = 2147483648000") (current-seconds))
             (begin (js-eval "globalThis.dateTimeRegressionClock = -1") (current-seconds))
             (let* ([stamp 1719806400]
                    [local (seconds->date stamp #t)]
                    [same-day/utc (seconds->date (+ stamp (date-time-zone-offset local)) #f)])
               (= (date-year-day local) (date-year-day same-day/utc))))) out)))

(define browsers '())

;; build! : symbol? path? (listof string?) (listof string?) [boolean?] -> void?
;;   Build a browser fixture and save its exact console and request expectations.
(define (build! mode input flags expected-messages #:freeze-clock? [freeze-clock? #t])
  (define dest (build-path work (symbol->string mode)))
  (define out (open-output-string))
  (define err (open-output-string))
  (define status
    (parameterize ([current-directory repo] [current-output-port out] [current-error-port err]
                   [current-environment-variables (environment-variables-copy (current-environment-variables))])
      (putenv "WEBRACKET_COMPILE_SERVER" "0")
      (apply system*/exit-code (find-system-path 'exec-file)
             (append (list "-y" (build-path repo "webracket.rkt") "--browser" "--enable-simplify"
                           "--strip-wasm-names" "--dest" dest)
                     flags (list input)))))
  (define transcript (string-append (get-output-string out) (get-output-string err)))
  (display-to-file transcript (build-path work (format "~a.log" mode)))
  (check-equal? status 0 transcript)
  (unless (zero? status) (error 'date-time-browser "~a compilation failed" mode))
  (define host (build-path dest (path-replace-extension (file-name-from-path input) #".html")))
  (check-true (file-exists? host))
  (when freeze-clock?
    (define html (file->string host))
    (define prelude
      (format "<script>globalThis.dateTimeRegressionClock = ~a; Date.now = () => globalThis.dateTimeRegressionClock;</script>\n<script"
              date-time-clock-milliseconds))
    (define instrumented (regexp-replace #rx"<script" html prelude))
    (check-not-equal? instrumented html)
    (display-to-file instrumented host #:exists 'replace))
  (define wasm-count
    (count (lambda (file) (equal? (path-get-extension file) #".wasm")) (directory-list dest)))
  (set! browsers (cons (hasheq 'case (format "date-time-~a" mode) 'host (path->string host)
                               'expected expected-messages 'wasmRequests wasm-count) browsers)))

(define ordinary-cache-flags
  (list "--provider-cache-dir" (build-path work "providers")
        "--runtime-provider-cache-dir" (build-path work "runtime")))

(define expected-console (list (format "~s\n#<void>" expected)))
(for ([flag '("--no-split-runtime" "--split-runtime")] [mode '(combined split)])
  (test-case (format "~a browser date and clock fixture" mode)
    (build! mode source (cons flag ordinary-cache-flags) expected-console)))

(test-case "separate browser date and clock fixture"
  (build! 'separate source
          (list "--separate-modules" "--project-root" work "--prefix" "date-time"
                "--artifact-cache" (build-path work "artifacts") "--jobs" "1")
          expected-console))

(test-case "browser clock and calendar hold on to the host intrinsics"
  (build! 'intrinsics boundary ordinary-cache-flags '("runtime-date-global-boundary-ok" "#<void>")
          #:freeze-clock? #f))

(call-with-output-file (build-path work "results.json")
  (lambda (out) (write-json (hasheq 'browsers (reverse browsers)) out)))
(printf "RESULTS ~a\n" (build-path work "results.json"))
