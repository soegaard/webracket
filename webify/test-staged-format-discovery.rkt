#lang racket/base

(require racket/file
         racket/list
         rackunit
         "../pkgs/webracket-lib/compiler/webify/module-extractor.rkt"
         "../pkgs/webracket-lib/compiler/webify/module-input.rkt"
         "../pkgs/webracket-lib/compiler/webify/module-protocol.rkt"
         "../pkgs/webracket-lib/compiler/webify/module-registry.rkt")

;; call-outside-repository : (-> any/c) -> any/c
;;   Exercise provider lookup without relying on the repository as the working directory.
(define (call-outside-repository thunk)
  (define dir (make-temporary-file "webracket-format-discovery-~a" 'directory))
  (dynamic-wind
    void
    (lambda () (parameterize ([current-directory dir]) (thunk)))
    (lambda () (delete-directory/files dir))))

(define staged-format-exports
  '((racket-src/io/format/main-web format fprintf printf eprintf)
    (racket-src/io/format/printf-web do-printf)
    (racket-src/io/format/printf-adapter print-boolean-long-form ->core-output-port)
    (racket-src/racket/format-web ~a ~s ~v ~e ~r)))

(for* ([entry (in-list staged-format-exports)]
       [suffix (in-list '("" ".rkt"))])
  (define name (string->symbol (string-append (symbol->string (car entry)) suffix)))
  (test-case (format "staged format lookup preserves logical name: ~a" name)
    (call-outside-repository
     (lambda ()
       ;; Minimal repro: the generic fetcher used to treat this logical name as
       ;; an installed collection path and fail with "collection not found".
       (define report (webify-module-path->report name))
       (check-eq? (webify-module-report-name report) name)
       (check-true (webify-module-report-manifest-ready? report))
       (define exports (cadr (webify-module-report-dependency-exports report)))
       (for ([expected (in-list (cdr entry))])
         (check-not-false (memq expected exports) (symbol->string expected)))))))

(test-case "default provider discovery includes the staged format dependency closure"
  (call-outside-repository
   (lambda ()
     (define root
       (webify-compile-module-report
        '(module use-format racket/base
           (provide render)
           (define (render value) (format "value=~a" value)))))
     (define trace (box '()))
     (define reports
       (webify-module-reports->required-provider-closure
        (list root)
        #:trace-box trace))
     (define names (map webify-module-report-name reports))
     (define staged-names
       '(racket-src/io/format/main-web
         racket-src/io/format/printf-web
         racket-src/io/format/printf-adapter))
     (for ([name (in-list staged-names)])
       (check-equal? (count (lambda (found) (eq? found name)) names) 1)
       (check-false
        (for/or ([event (in-list (unbox trace))])
          (and (eq? (webify-module-provider-discovery-trace-event-provider event) name)
               (memq (webify-module-provider-discovery-trace-event-status event)
                     '(failed skipped))))))
     (define providers (cons webify-module-protocol-report reports))
     (define root-input
       (webify-module-report->resolved-linklet-input/providers
        root providers
        #:module-protocol-dependency webify-module-protocol-dependency))
     (check-not-false
      (member '(format racket-src/io/format/main-web format)
              (webify-module-linklet-input-imports root-input)))
     (define main-report
       (findf (lambda (report)
                (eq? (webify-module-report-name report) 'racket-src/io/format/main-web))
              reports))
     (define main-input
       (webify-module-report->resolved-linklet-input/providers
        main-report providers
        #:module-protocol-dependency webify-module-protocol-dependency))
     (check-not-false
      (member '(do-printf racket-src/io/format/printf-web do-printf)
              (webify-module-linklet-input-imports main-input))))))

(test-case "staged printf adapter does not initialize the host port library"
  (define report (webify-module-path->report 'racket-src/io/format/printf-adapter))
  (check-false (memq 'racket/port (webify-module-report-required-provider-names report))))

(test-case "staged printf error rendering does not import the host map implementation"
  (define report (webify-module-path->report 'racket-src/io/format/printf-web))
  (check-false (memq 'racket/private/map (webify-module-report-required-provider-names report))))

(test-case "host-provider cycle repro plans require-only racket/set without substitutions"
  ;; The host keyword runtime imports the staged formatter. An unnecessary
  ;; racket/port require in its adapter brought contracts back into that chain.
  (define root
    (webify-compile-module-report
     '(module use-set-require-only racket/base
        (require racket/set)
        (provide y)
        (define y 42))))
  (define stages
    (webify-module-provider-discovery-run-stages
     (list root)
     #:extra-reports (list webify-module-protocol-report)
     #:fetch-provider webify-module-path->report
     #:module-protocol-dependency webify-module-protocol-dependency
     #:demand-slice? #t))
  (define inputs   (webify-module-provider-discovery-stages-inputs stages))
  (define registry (webify-module-linklet-inputs->registry inputs))
  (define root-entry (webify-module-registry-ref registry 'use-set-require-only))
  ;; Requiring a module still initializes it even though no set binding is used.
  (check-not-false
   (memq 'racket/set (webify-module-registry-entry-initializations root-entry)))
  (define order (webify-module-registry-plan registry '(use-set-require-only)))
  (check-eq? (last order) 'use-set-require-only)
  (check-not-false (memq 'racket/set order))
  (check-not-false (memq 'racket/contract/base order))
  (check-false (check-duplicates order)))

(module+ main
  (void))
