#lang racket/base

(require racket/file
         racket/path
         rackunit
         "test-module-support.rkt")

(define adapter-source
  (string-append
   "#lang webracket/base\n"
   "(require (only-in js/math [math-sqrt root]))\n"
   "(provide adapter-convert adapter-call-count)\n"
   "(define call-count 0)\n"
   "(define (adapter-convert value)\n"
   "  (set! call-count (add1 call-count))\n"
   "  (+ (inexact->exact (root value)) call-count))\n"
   "(define (adapter-call-count) call-count)\n"))

(define feature-source
  (string-append
   "#lang webracket/base\n"
   "(require (only-in \"js/math.rkt\" [adapter-convert convert] adapter-call-count))\n"
   "(provide feature-convert (rename-out [adapter-call-count feature-call-count]))\n"
   "(define (feature-convert) (convert 25.0))\n"))

(define direct-require
  "(only-in \"adapters/js/math.rkt\" [adapter-convert direct-convert])")
(define feature-require
  "(only-in \"adapters/feature.rkt\" feature-convert feature-call-count)")

;; entry-source : string? string? -> string?
;;   Exercise both require paths and read the adapter state through the re-export.
(define (entry-source first-require second-require)
  (string-append
   "#lang webracket/base\n"
   "(require " first-require "\n"
   "         " second-require ")\n"
   "(js-log (direct-convert 16.0))\n"
   "(js-log (feature-convert))\n"
   "(js-log (feature-call-count))\n"))

;; check-module-fixture : (listof (cons/c string? string?)) regexp? -> void?
;;   Compile and run main.rkt with a fresh project and provider cache.
(define (check-module-fixture sources expected)
  (define dir (make-temporary-file "webracket-provider-identity-~a" 'directory))
  (dynamic-wind
    void
    (lambda ()
      (for ([source (in-list sources)])
        (define path (build-path dir (car source)))
        (make-directory* (path-only path))
        (display-to-file (cdr source) path))
      (define-values (status output)
        (parameterize ([current-environment-variables
                        (environment-variables-copy (current-environment-variables))])
          ;; Match a project with a local collection root ahead of installed providers.
          (environment-variables-set!
           (current-environment-variables)
           #"PLTCOLLECTS"
           (string->bytes/utf-8
            (string-append (path->string dir)
                           (if (eq? (system-type 'os) 'windows) ";" ":")
                           (webracket-collection-env-value))))
          (run-webracket
           (list "-r" "--no-stdlib" "--no-io-format-provider"
                 "--webracket-module-bridge"
                 "--provider-cache-dir" (path->string (build-path dir "providers"))
                 "--runtime-provider-cache-dir" (path->string (build-path dir "runtime"))
                 "--dest" (path->string (build-path dir "site"))
                 (path->string (build-path dir "main.rkt")))
           webracket-repo-root
           #:timeout-seconds 240
           #:memory-mb 1024)))
      (check-equal? status 0 output)
      (check-regexp-match expected output))
    (lambda () (delete-directory/files dir))))

(for ([label (in-list '("direct first" "relative first"))]
      [first-require (in-list (list direct-require feature-require))]
      [second-require (in-list (list feature-require direct-require))])
  (test-case (string-append "local adapter and collection provider, " label)
    (check-module-fixture
     (list (cons "main.rkt" (entry-source first-require second-require))
           ;; The short file path can resemble the installed collection name.
           (cons "adapters/js/math.rkt" adapter-source)
           (cons "adapters/feature.rkt" feature-source))
     #rx"(?m:^5\n7\n2$)")))

(define installed-predicate-require
  "(only-in racket/string [non-empty-string? installed-test])")
(define local-predicate-require
  "(only-in \"racket/string.rkt\" [non-empty-string? local-test])")

;; predicate-consumer-source : string? string? string? -> string?
;;   Call both same-named exports through their renamed imports.
(define (predicate-consumer-source export-name first-require second-require)
  (string-append
   "#lang webracket/base\n"
   "(require " first-require "\n"
   "         " second-require ")\n"
   "(provide " export-name ")\n"
   "(define (" export-name ") (list (installed-test \"hello\") (local-test \"hello\")))\n"))

(test-case "renamed imports retain ownership when two providers export the same name"
  (check-module-fixture
   (list
    (cons "consumers/racket/string.rkt"
          (string-append
           "#lang webracket/base\n"
           "(provide non-empty-string?)\n"
           "(define (non-empty-string? value) #f)\n"))
    (cons "consumers/installed-first.rkt"
          (predicate-consumer-source "installed-first"
                                     installed-predicate-require local-predicate-require))
    (cons "consumers/local-first.rkt"
          (predicate-consumer-source "local-first"
                                     local-predicate-require installed-predicate-require))
    (cons "main.rkt"
          (string-append
           "#lang webracket/base\n"
           "(require \"consumers/installed-first.rkt\"\n"
           "         \"consumers/local-first.rkt\")\n"
           "(displayln (installed-first))\n"
           "(displayln (local-first))\n")))
   #rx"(?m:^\\(#t #f\\)\n\\(#t #f\\)$)"))
