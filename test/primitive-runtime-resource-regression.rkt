#lang racket

(require (only-in "support/primitive-reflection-reference.rkt"
                  enable-primitive-reflection-reference!))
(enable-primitive-reflection-reference!)

(require json rackunit racket/runtime-path
         (only-in webracket/primitives [random host-random] [flrandom host-flrandom])
         "support/primitive-runtime-resource-cases.rkt"
         "support/primitive-synchronization-cases.rkt")

(define-runtime-path repo "..")
(define work
  (simplify-path (make-temporary-file "primitive-runtime-resource-regression-~a" 'directory
                                     (build-path repo "local"))))
(define racket (find-system-path 'exec-file))
(define cli (path->string (build-path repo "webracket.rkt")))
(define focused (build-path work "focused.rkt"))
(define project (build-path work "project"))
(define source (build-path project "main.rkt"))
(define browsers '())
(define focused-cases
  (append runtime-resource-cases runtime-resource-target-cases
          synchronization-cases synchronization-target-cases))

(define browser-arity-calls
  '(list (procedure-arity current-thread)
         (thread? (apply current-thread '()))
         (apply string->number '("101" 2))
         (apply max '(1 7 2))))

;; invoke! : symbol? path? (listof path-string?) -> string?
;;   Check the process status and preserve its actual output for inspection.
(define (invoke! label executable args)
  (define out (open-output-string))
  (define err (open-output-string))
  (define status
    (parameterize ([current-directory repo] [current-output-port out] [current-error-port err])
      (apply system*/exit-code executable args)))
  (define stdout (get-output-string out))
  (define stderr (get-output-string err))
  (display-to-file stdout (build-path work (format "~a.stdout.log" label)))
  (display-to-file stderr (build-path work (format "~a.stderr.log" label)))
  (check-equal? status 0 (string-append stdout stderr))
  (check-equal? stderr "" (~a label))
  stdout)

(test-case "the host random wrappers use an explicit generator"
  (define explicit (make-pseudo-random-generator))
  (define scoped (make-pseudo-random-generator))
  (define explicit-before (pseudo-random-generator->vector explicit))
  (define scoped-before (pseudo-random-generator->vector scoped))
  (define n (parameterize ([current-pseudo-random-generator scoped]) (host-flrandom explicit)))
  (define changes
    (list (not (equal? explicit-before (pseudo-random-generator->vector explicit)))
          (not (equal? scoped-before (pseudo-random-generator->vector scoped)))))
  (check-true (and (flonum? n) (< 0.0 n 1.0)))
  (check-equal? changes '(#t #f))
  (check-exn exn:fail:contract? (lambda () (host-flrandom #f)))
  (check-equal? (host-random 10 11 explicit) 10)
  (printf "host flrandom changes (explicit scoped) ~s; bounded random returns 10\n" changes))

(call-with-output-file focused
  (lambda (out)
    (writeln '(define (observe thunk)
                (with-handlers ([exn:fail:contract:arity? (lambda (_) 'arity)]
                                [exn:fail:contract? (lambda (_) 'contract)])
                  (call-with-values thunk (lambda results (cons 'returned results)))))
             out)
    (writeln `(displayln
               (list ,@(for/list ([row (in-list focused-cases)])
                         `(list ',(car row) (observe (lambda () ,(cadr row)))))))
             out)))

(define expected
  (map (lambda (row) (list (car row) (caddr row))) focused-cases))

(for ([mode '(legacy compare metadata)])
  (test-case (format "~a mode produces the expected runtime resource results" mode)
    (define dest (build-path work (symbol->string mode)))
    (define launch
      `(begin
         (require webracket-lib/compiler/private/primitive-arity
                  webracket-lib/compiler/private/primitive-single-result
                  webracket-lib/compiler/private/primitive-boolean-result)
         (parameterize ([current-primitive-arity-mode ',mode]
                        [current-primitive-single-result-mode ',mode]
                        [current-primitive-boolean-result-mode ',mode])
           (dynamic-require (string->path ,cli) #f))))
    (invoke! mode racket
             (list "-y" "-e" (format "~s" launch) "--" "--node" "--no-stdlib"
                   "--no-io-format-provider" "--no-split-runtime" "--enable-simplify"
                   "--provider-cache-dir" (build-path dest "providers")
                   "--runtime-provider-cache-dir" (build-path dest "runtime")
                   "--dest" dest focused))
    (define output
      (invoke! (string->symbol (format "~a-node" mode)) (find-executable-path "node")
               (list (build-path dest "focused.js"))))
    (define in (open-input-string output))
    (define actual (read in))
    (check-equal? actual expected (symbol->string mode))
    (check-equal? (port->string in) "\n#<void>\n")
    (printf "~a results ~s\n" mode actual)))

(make-directory* project)
(call-with-output-file (build-path project "library.rkt")
  (lambda (out)
    (displayln "#lang webracket/base" out)
    (writeln '(require (only-in webracket/primitives flrandom)) out)
    (writeln '(provide runtime-resource-export synchronization-export) out)
    (writeln runtime-resource-library-definition out)
    (writeln synchronization-library-definition out)))
(call-with-output-file source
  (lambda (out)
    (displayln "#lang webracket/base" out)
    (writeln '(require "library.rkt") out)
    (writeln `(displayln (list 'runtime-resources ,runtime-resource-consumer-check
                              ,synchronization-consumer-check ,browser-arity-calls))
             out)))

;; build-browser! : symbol? (listof path-string?) -> void?
;;   Build through the CLI and describe the output and Wasm requests to verify.
(define (build-browser! mode flags)
  (define dest (build-path work (symbol->string mode)))
  (invoke! mode racket
           (append (list "-y" cli "--browser" "--enable-simplify" "--strip-wasm-names" "--dest" dest)
                   flags (list source)))
  (define host (build-path dest "main.html"))
  (check-true (file-exists? host))
  (define wasm-count (count (lambda (path) (equal? (path-get-extension path) #".wasm")) (directory-list dest)))
  (check-true (positive? wasm-count))
  (define output
    (format "~s\n#<void>" (list 'runtime-resources runtime-resource-consumer-expected
                               synchronization-consumer-expected '(0 #t 5 7))))
  (set! browsers
        (cons (hasheq 'case (format "runtime-resources-~a" mode) 'host (path->string host)
                      'expected (list output) 'wasmRequests wasm-count)
              browsers)))

(define ordinary-cache-flags
  (list "--provider-cache-dir" (build-path work "providers")
        "--runtime-provider-cache-dir" (build-path work "runtime")))
(for ([flag '("--no-split-runtime" "--split-runtime")] [mode '(combined split)])
  (test-case (format "~a browser resources" mode)
    (build-browser! mode (cons flag ordinary-cache-flags))))

(test-case "separate browser resources"
  (build-browser! 'separate
                  (list "--separate-modules" "--project-root" project "--prefix" "runtime-resources"
                        "--artifact-cache" (build-path work "artifacts") "--jobs" "1")))

(call-with-output-file (build-path work "results.json")
  (lambda (out) (write-json (hasheq 'browsers (reverse browsers)) out)))
(printf "RESULTS ~a\n" (build-path work "results.json"))
