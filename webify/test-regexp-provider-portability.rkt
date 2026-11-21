#lang racket/base

(require racket/file
         racket/list
         racket/path
         racket/runtime-path
         rackunit
         "../pkgs/webracket-lib/compiler/webify/regexp-provider.rkt")

(define-runtime-path repo-root "..")

(test-case "cold regexp extraction works without a sibling checkout or bootstrap tools"
  (define local-root (build-path repo-root "local"))
  (make-directory* local-root)
  (define isolated (make-temporary-file "regexp-isolation-~a" 'directory local-root))
  (define workspace (build-path isolated "webracket"))
  (define webify-relative "pkgs/webracket-lib/compiler/webify")
  (define webify-directory (build-path workspace webify-relative))
  (dynamic-wind
    void
    (lambda ()
      ;; Copy only the provider, its adapter, and staged regexp sources. There
      ;; is deliberately no sibling repository, executable, or warmed cache.
      (make-directory* webify-directory)
      (for ([name (in-list '("regexp-provider.rkt" "regexp-demod.rkt"
                             "faslable-linklet.rkt" "provider-cache.rkt"))])
        (copy-file (build-path repo-root webify-relative name)
                   (build-path webify-directory name)))
      (make-directory* (build-path workspace "racket-src" "common"))
      (copy-directory/files webify-regexp-source-root
                            (build-path workspace "racket-src" "regexp"))
      (copy-file (build-path repo-root "racket-src" "common" "check.rkt")
                 (build-path workspace "racket-src" "common" "check.rkt"))
      (check-false (directory-exists? (build-path isolated "racket")))
      (define provider (build-path webify-directory "regexp-provider.rkt"))
      (define demod! (dynamic-require provider 'webify-regexp-demod!))
      (define fingerprint (dynamic-require provider 'webify-regexp-source-fingerprint))
      (define cache-paths (dynamic-require provider 'webify-regexp-cache-paths))
      (define cache-root (build-path isolated "cache"))
      (define-values (linklet-path dependency-path work-directory) (cache-paths cache-root))
      (check-false (directory-exists? cache-root))
      (define-values (cold-status cold-output cold-path) (demod! #:cache-root cache-root))
      (check-equal? cold-status 0 cold-output)
      (check-equal? cold-path linklet-path)
      (define linklet (call-with-input-file linklet-path read))
      (check-equal? (take linklet 2) '(linklet ()))
      (check-equal? (sort (map cadr (caddr linklet)) symbol<?)
                    (sort webify-regexp-export-symbols symbol<?))
      (check-true (positive? (length (cdddr linklet))))
      (check-true (directory-exists? work-directory))
      (check-true (pair? (call-with-input-file dependency-path read)))
      (define initial-fingerprint (fingerprint))
      (check-not-false (member `(host-racket ,(version) ,(system-type 'vm))
                               initial-fingerprint))
      (define-values (warm-status warm-output warm-path) (demod! #:cache-root cache-root))
      (check-equal? warm-status 0 warm-output)
      (check-equal? warm-path cold-path)
      (check-regexp-match #rx"using cached regexp demod linklet" warm-output)
      ;; Changes to adapter code must invalidate extraction and lowered forms,
      ;; even when every staged regexp implementation file is unchanged.
      (call-with-output-file (build-path webify-directory "regexp-demod.rkt")
        (lambda (out) (displayln "\n;; Cache invalidation regression." out))
        #:exists 'append)
      (check-not-equal? (fingerprint) initial-fingerprint)
      (define-values (changed-status changed-output changed-path) (demod! #:cache-root cache-root))
      (check-equal? changed-status 0 changed-output)
      (check-equal? changed-path cold-path)
      (check-false (regexp-match? #rx"using cached regexp demod linklet" changed-output)))
    (lambda () (delete-directory/files isolated))))

(module+ main
  (void))
