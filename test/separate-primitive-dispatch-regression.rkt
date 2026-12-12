#lang racket

(require json rackunit racket/runtime-path
         (only-in "../pkgs/webracket-lib/compiler/build-modules.rkt" read-build-index)
         (only-in "../pkgs/webracket-lib/compiler/module-artifact.rkt"
                  artifact-binary-path read-module-interface))

(define-runtime-path repo "..")
(define-runtime-path local-root "../local")
(define entry-source "#lang webracket/base\n(require \"library.rkt\")\n(displayln (answer 7))\n")

;; library-source : exact-integer? -> string?
;;   Exercise typed, finite-rest, and variadic invokers across a module boundary.
(define (library-source offset)
  (format #<<RKT
#lang webracket/base
(require (only-in webracket/primitives module-path-index-split fx-/wraparound unsafe-fxand unsafe-fx<
                  datum->correlated correlated-property find-executable-path
                  [write-bytes emit] [port-progress-evt progress] [port-commit-peeked commit]))
(provide answer)
(define (answer n)
  (define in (open-input-bytes #"AB"))
  (define out (open-output-bytes))
  (define observed
    (parameterize ([current-input-port in] [current-output-port out])
      (define evt (apply progress '()))
      (peek-byte)
      (list (progress-evt? evt in) (commit 1 evt always-evt) (read-byte)
            (emit #"C") (apply emit (list #"XYZ" out 1 2)) (bytes->list (get-output-bytes out))
            (write-string "λ") (bytes->list (apply get-output-bytes (list out #t 2 #f)))
            (bytes-length (get-output-bytes out))
            (correlated-property (correlated-property (datum->correlated 'x) 'tag 17) 'tag)
            (find-executable-path "absent-pad-test-program"))))
  (list (call-with-values
         (lambda () (apply module-path-index-split (list (module-path-index-join 'sample #f)))) list)
        (apply fx-/wraparound (list n ~a))
        (apply unsafe-fxand '())
        (apply unsafe-fx< '(1 2 3)) observed))
RKT
          offset))

;; invoke! : path? list? -> string?
;;   Run the normal CLI or a generated Node program and log its actual result.
(define (invoke! executable args)
  (define stdout (open-output-string))
  (define stderr (open-output-string))
  (define status
    (parameterize ([current-directory repo]
                   [current-output-port stdout] [current-error-port stderr])
      (apply system*/exit-code executable (map ~a args))))
  (define out (get-output-string stdout))
  (define err (get-output-string stderr))
  (unless (zero? status)
    (error 'separate-primitive-dispatch "command failed (~a)\n~a~a" status out err))
  (check-equal? err "")
  out)

;; build! : string? path? path? path? list? -> hash?
;;   Retain work counts and require the public build manifest.
(define (build! label source dest cache extra)
  (invoke! (find-system-path 'exec-file)
           (append (list "-y" (build-path repo "webracket.rkt")
                         "--separate-modules" "--jobs" "1" "--prefix" "dispatch-regression"
                         "--project-root" (path-only source) "--artifact-cache" cache "--dest" dest)
                   extra (list source)))
  (define result (call-with-input-file (build-path dest "build.json") read-json))
  (printf "~a work ~s\n" label (work-counts result))
  result)

;; work-counts : hash? -> (listof exact-nonnegative-integer?)
;;   Return expansion, compilation, assembly, and linking counts in order.
(define (work-counts result)
  (for/list ([key '(expansions compilations assemblies links)]) (hash-ref result key)))

;; check-output! : hash? exact-integer? -> void?
;;   Check the resulting values of each first-class call.
(define (check-output! result subtraction)
  (define out (invoke! (find-executable-path "node") (list (hash-ref result 'host))))
  (printf "actual output ~s\n" out)
  (check-equal? out (string-append (expected-output subtraction) "\n")))

;; expected-output : exact-integer? -> string?
;;   Share the concrete Node and browser expectations for the built library.
(define (expected-output subtraction)
  (format "((sample #f) ~a -1 #t (#t #t 66 1 1 (67 89) 1 (206 187) 0 17 #f))\n#<void>" subtraction))

(module+ test
  (test-case "primitive dispatch across published, rebuilt, and recovered modules"
    (define work (make-temporary-file "separate-primitive-dispatch-~a" 'directory local-root))
    (define source (build-path work "source"))
    (define consumer (build-path work "consumer"))
    (make-directory source)
    (make-directory consumer)
    (define entry (build-path source "main.rkt"))
    (define library (build-path source "library.rkt"))
    (define new-entry (build-path consumer "main.rkt"))
    (define cache (build-path work "cache"))
    (define published (build-path work "published"))
    (display-to-file entry-source entry)
    (display-to-file entry-source new-entry)
    (display-to-file (library-source 3) library)
    (define first (build! "fresh" entry published cache '("--node")))
    (check-output! first 4)
    (check-equal? (work-counts (build! "fresh no-op" entry published cache '("--node"))) '(0 0 0 0))
    (display-to-file (library-source 1) library #:exists 'truncate/replace)
    (define edited (build! "library edit" entry published cache '("--node")))
    (check-equal? (work-counts edited) '(1 1 1 1))
    (check-equal? (for/list ([event (in-list (hash-ref edited 'events))]
                            #:when (equal? (hash-ref event 'stage) "compile"))
                    (hash-ref event 'module))
                  '("dispatch-regression/library"))
    (check-output! edited 6)

    (define browser (build! "browser" entry (build-path work "browser") (build-path work "browser-cache")
                            '("--browser")))
    (delete-file library)
    (check-false (file-exists? library))
    (check-false (file-exists? (build-path consumer "library.rkt")))
    (define index-path (build-path published "artifact-index.rktd"))
    (define index (call-with-input-file index-path read))
    (define dependency-index
      (hash-update index 'modules (lambda (modules) (hash-remove modules 'dispatch-regression/main))))
    (display-to-file (format "~s\n" dependency-index) index-path #:exists 'truncate/replace)
    (define options (list "--node" "--artifact-only" "--artifact-index" index-path))
    (define dest (build-path work "source-free"))
    (define fresh-cache (build-path work "source-free-cache"))
    (define recovered-source (build! "source-free" new-entry dest fresh-cache options))
    (check-equal? (work-counts recovered-source) '(1 1 1 1))
    (check-output! recovered-source 6)
    (check-equal? (work-counts (build! "source-free no-op" new-entry dest fresh-cache options)) '(0 0 0 0))

    (define published-modules (hash-ref (read-build-index index-path) 'modules))
    (define interface (hash-ref (hash-ref published-modules 'dispatch-regression/library) 'runtime))
    (delete-file (artifact-binary-path interface (read-module-interface interface)))
    (define recovered-dest (build-path work "recovered"))
    (define recovered-cache (build-path work "recovered-cache"))
    (define recovered (build! "recovered Wasm" new-entry recovered-dest recovered-cache options))
    (check-equal? (work-counts recovered) '(1 2 2 1))
    (check-output! recovered 6)
    (check-equal? (work-counts (build! "recovered no-op" new-entry recovered-dest recovered-cache options))
                  '(0 0 0 0))
    (define receipt (build-path work "results.json"))
    (call-with-output-file receipt
      (lambda (out)
        (write-json (hasheq 'browser browser 'expectedBrowser (list (expected-output 6))) out)))
    (printf "RESULTS ~a\n" receipt)))
