#lang racket/base

(require rackunit
         racket/file
         racket/list
         racket/runtime-path
         (only-in "../pkgs/webracket-lib/compiler/driver.rkt"
                  webracket/base-file->local-module-graph
                  webracket/base-reports->module-graph
                  webracket/base-local-module-graph-registry
                  current-provider-cache-dir)
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-runtime-cache-dir)
         "test-module-support.rkt")

(define-runtime-path local-root "../local")
(define-runtime-path order-repro "../test/repro-module-string-trim-order.rkt")

;; call-with-trim-cache : (-> any) -> any
;;   Keep discovery regressions independent of previously cached provider graphs.
(define (call-with-trim-cache thunk)
  (make-directory* local-root)
  (define cache (make-temporary-file "string-trim-discovery-~a" 'directory local-root))
  (dynamic-wind
    void
    (lambda ()
      (parameterize ([current-provider-cache-dir (build-path cache "providers")]
                     [current-runtime-cache-dir (build-path cache "runtime")])
        (call-with-webracket-collection-path thunk)))
    (lambda () (delete-directory/files cache))))

(test-case "included string-trim resolves distinct public and internal bindings and regexp demand"
  (call-with-trim-cache
   (lambda ()
     (define graph (webracket/base-file->local-module-graph order-repro))
     (define registry (webracket/base-local-module-graph-registry graph))
     (define imports
       (webify-module-registry-entry-imports
        (webify-module-registry-ref registry 'string-trim-provider-included)))
     ;; Only stable adapter exports appear in the assertions. Local generated
     ;; helper names are deliberately obtained from the compiled fixture.
     (check-equal?
      (length (filter (lambda (row)
                        (equal? (cdr row) '(webracket/private/string-trim-public string-trim/raw)))
                      imports))
      1)
     (check-equal?
      (length (filter (lambda (row) (equal? (cdr row) '(racket/string string-trim))) imports))
      1)
     (check-not-false (memq 'regexp (webify-module-registry-names registry))))))

(test-case "unused string-trim support does not load the regexp provider"
  (call-with-trim-cache
   (lambda ()
     (define report
       (webify-compile-module-report
        '(module list-only racket/base
           (require (only-in webracket/list first))
           (provide answer)
           (define answer (first '(42))))))
     (define graph (webracket/base-reports->module-graph 'list-only (list report)))
     (check-false
      (memq 'regexp
            (webify-module-registry-names (webracket/base-local-module-graph-registry graph)))))))
