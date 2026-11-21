#lang racket/base

(require racket/file
         racket/list
         racket/path
         racket/runtime-path
         rackunit
         "../pkgs/webracket-lib/compiler/webify/read-syntax-provider.rkt")

(define-runtime-path repo-root "..")
(define-runtime-path staged-source-root "../racket-src/expander")

(test-case "cold syntax-reader extraction works without a sibling checkout or bootstrap tools"
  (define local-root (build-path repo-root "local"))
  (make-directory* local-root)
  (define isolated (make-temporary-file "read-syntax-isolation-~a" 'directory local-root))
  (define workspace (build-path isolated "webracket"))
  (define webify-relative "pkgs/webracket-lib/compiler/webify")
  (define webify-directory (build-path workspace webify-relative))
  (define staged-directory (build-path workspace "racket-src" "expander"))
  (dynamic-wind
    void
    (lambda ()
      ;; Reproduce the original cold-cache failure with only repository sources
      ;; and the running Racket installation available.
      (make-directory* webify-directory)
      (for ([name (in-list '("read-syntax-provider.rkt" "read-syntax-demod.rkt"
                             "faslable-linklet.rkt" "provider-cache.rkt"))])
        (copy-file (build-path repo-root webify-relative name)
                   (build-path webify-directory name)))
      (make-directory* staged-directory)
      (for ([name (in-list '("read" "syntax" "common" "compile" "eval" "namespace" "host"))])
        (copy-directory/files (build-path staged-source-root name)
                              (build-path staged-directory name)))
      (define staged-root (build-path staged-directory "read-syntax-provider-root.rkt"))
      (copy-file webify-read-syntax-provider-source staged-root)
      (check-false (directory-exists? (build-path isolated "racket")))
      (define provider    (build-path webify-directory "read-syntax-provider.rkt"))
      (define demod!      (dynamic-require provider 'webify-read-syntax-demod!))
      (define fingerprint (dynamic-require provider 'webify-read-syntax-source-fingerprint))
      (define cache-paths (dynamic-require provider 'webify-read-syntax-cache-paths))
      (define cache-root  (build-path isolated "cache"))
      (define-values (linklet-path dependency-path work-directory) (cache-paths cache-root))
      (check-false (directory-exists? cache-root))
      (define-values (cold-status cold-output cold-path) (demod! #:cache-root cache-root))
      (check-equal? cold-status 0 cold-output)
      (check-equal? cold-path linklet-path)
      (define linklet (call-with-input-file linklet-path read))
      (check-equal? (take linklet 2) '(linklet ()))
      (check-equal? (sort (map cadr (caddr linklet)) symbol<?)
                    (sort webify-read-syntax-export-symbols symbol<?))
      (check-true (positive? (length (cdddr linklet))))
      (check-true (directory-exists? work-directory))
      (check-true (pair? (call-with-input-file dependency-path read)))
      (define initial-fingerprint (fingerprint))
      (check-not-false (member `(host-racket ,(version) ,(system-type 'vm))
                               initial-fingerprint))
      (define-values (warm-status warm-output warm-path) (demod! #:cache-root cache-root))
      (check-equal? warm-status 0 warm-output)
      (check-equal? warm-path cold-path)
      (check-regexp-match #rx"using cached expander/read-syntax demod linklet" warm-output)
      (define-values (force-status force-output force-path)
        (demod! #:cache-root cache-root #:force? #t))
      (check-equal? force-status 0 force-output)
      (check-equal? force-path cold-path)
      (check-false (regexp-match? #rx"using cached expander/read-syntax" force-output))
      ;; Both the adapter and staged sources must invalidate the cache, even
      ;; when filesystem timestamp resolution hides a same-second edit.
      (for ([path (in-list (list (build-path webify-directory "read-syntax-demod.rkt")
                                 staged-root))])
        (define before (fingerprint))
        (call-with-output-file path
          (lambda (out) (displayln "\n;; Cache invalidation regression." out))
          #:exists 'append)
        (check-not-equal? (fingerprint) before)
        (define-values (changed-status changed-output changed-path) (demod! #:cache-root cache-root))
        (check-equal? changed-status 0 changed-output)
        (check-equal? changed-path cold-path)
        (check-false (regexp-match? #rx"using cached expander/read-syntax" changed-output)))
      ;; Reject an old extraction fingerprint instead of accepting a stale
      ;; bootstrap-produced linklet after the cache format/tooling changes.
      (call-with-output-file (path-add-extension linklet-path #".fingerprint.rktd")
        (lambda (out) (write '(expander-read-syntax-cache-format 2) out))
        #:exists 'truncate/replace)
      (define-values (stale-status stale-output _stale-path) (demod! #:cache-root cache-root))
      (check-equal? stale-status 0 stale-output)
      (check-false (regexp-match? #rx"using cached expander/read-syntax" stale-output)))
    (lambda () (delete-directory/files isolated))))

(module+ main
  (void))
