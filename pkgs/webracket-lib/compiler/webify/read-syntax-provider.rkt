#lang racket/base

;;; Probe support for the separate staged original-Racket `read-syntax` track.

(provide webify-read-syntax-provider-source
         webify-read-syntax-export-symbols
         webify-read-syntax-default-cache-root
         webify-read-syntax-cache-paths
         webify-read-syntax-source-fingerprint
         webify-read-syntax-demod-command
         webify-read-syntax-demod!
         webify-read-syntax-linklet
         webify-read-syntax-lowered-provider-cache-path
         webify-read-syntax-private-cell-symbol
         webify-read-syntax-alias-forms)

(require racket/file
         racket/list
         racket/path
         racket/runtime-path
         racket/system
         (only-in "provider-cache.rkt"
                  cached-fingerprint-valid?
                  call-with-provider-cache-lock
                  write-cache-fingerprint!))

(define-runtime-path repo-root "../../../..")
(define-runtime-path demod-tool "read-syntax-demod.rkt")
(define-runtime-path provider-source "read-syntax-provider.rkt")
(define-runtime-path faslable-source "faslable-linklet.rkt")
(define simplified-repo-root (simplify-path repo-root))

;; current-racket-executable : -> path?
;;   Use the running Racket installation, independently of the working directory.
(define (current-racket-executable)
  (define exec-file (find-system-path 'exec-file))
  (or (find-executable-path
       (path->complete-path exec-file (find-system-path 'orig-dir)))
      (find-executable-path exec-file)
      (error 'webify-read-syntax-demod-command "could not locate the running Racket executable")))

(define webify-read-syntax-provider-source
  (build-path repo-root "racket-src/expander/read-syntax-provider-root.rkt"))

(define webify-read-syntax-export-symbols
  '(webify-expander-read-syntax
    webify-expander-read-syntax/recursive
    webify-expander-syntax->datum
    webify-expander-syntax-source
    webify-expander-syntax-line
    webify-expander-syntax-column
    webify-expander-syntax-position))

(define webify-read-syntax-default-cache-root
  (build-path (find-system-path 'temp-dir) "webracket-read-syntax-provider-cache"))

(define read-syntax-cache-format-version 3)

;; webify-read-syntax-cache-paths : [path-string?] -> (values path? path? path?)
;;   Return the flattened linklet, dependency file, and host compilation cache paths.
(define (webify-read-syntax-cache-paths
         [cache-root webify-read-syntax-default-cache-root])
  (define root (if (path? cache-root) cache-root (string->path cache-root)))
  (values (build-path root "read-syntax.rktl")
          (build-path root "read-syntax-dep.rktd")
          (build-path root "read-syntax-demod-cache")))

;; webify-read-syntax-lowered-provider-cache-path : [path-string?] -> path?
;;   Return the cache file for lowered read-syntax provider forms.
(define (webify-read-syntax-lowered-provider-cache-path
         [cache-root webify-read-syntax-default-cache-root])
  (define root (if (path? cache-root) cache-root (string->path cache-root)))
  (build-path root "expander-read-syntax-provider.rktd"))

;; webify-read-syntax-source-paths : -> (listof path?)
;;   Return source files that invalidate the private read-syntax provider cache.
(define (webify-read-syntax-source-paths)
  (sort
   (map simplify-path
        (append
         (list webify-read-syntax-provider-source)
         (find-files file-exists? (build-path repo-root "racket-src/expander/read"))
         (find-files file-exists? (build-path repo-root "racket-src/expander/syntax"))
         (find-files file-exists? (build-path repo-root "racket-src/expander/common"))
         (find-files file-exists? (build-path repo-root "racket-src/expander/compile"))
         (find-files file-exists? (build-path repo-root "racket-src/expander/eval"))
         (find-files file-exists? (build-path repo-root "racket-src/expander/namespace"))
         (find-files file-exists? (build-path repo-root "racket-src/expander/host"))))
   string<?
   #:key path->string))

;; webify-read-syntax-source-fingerprint : -> any/c
;;   Fingerprint staged dependencies, extraction tooling, and the host Racket version.
(define (webify-read-syntax-source-fingerprint)
  (define compiler-root
    (path-only (collection-file-path "main.rkt" "compiler/demodularizer")))
  (define tooling
    (append (list demod-tool provider-source faslable-source)
            (find-files (lambda (path) (equal? (path-get-extension path) #".rkt"))
                        compiler-root)))
  `(expander-read-syntax-cache-format
    ,read-syntax-cache-format-version
    (host-racket ,(version) ,(system-type 'vm))
    (tooling
     ,@(for/list ([path (in-list (sort (map simplify-path tooling) string<? #:key path->string))])
         (list (path->string path)
               (file-size path)
               (file-or-directory-modify-seconds path))))
    ,@(for/list ([path (in-list (webify-read-syntax-source-paths))])
        (list (path->string (find-relative-path simplified-repo-root path))
              (file-size path)
              (file-or-directory-modify-seconds path)))))

;; webify-read-syntax-demod-command : [path-string?] -> (listof string?)
;;   Run the repository adapter using the installed Racket demodularizer.
(define (webify-read-syntax-demod-command
         [cache-root webify-read-syntax-default-cache-root])
  (define-values (out-rktl dep-rktd demod-cache)
    (webify-read-syntax-cache-paths cache-root))
  (list (path->string (current-racket-executable))
        (path->string demod-tool)
        (path->string webify-read-syntax-provider-source)
        (path->string demod-cache)
        (path->string out-rktl)
        (path->string dep-rktd)))

;; webify-read-syntax-demod! : [#:cache-root path-string?] [#:force? boolean?] [#:verbose? boolean?]
;;                         -> (values exact-integer? string? path?)
;;   Generate or reuse the flattened read-syntax linklet.
(define (webify-read-syntax-demod! #:cache-root [cache-root webify-read-syntax-default-cache-root]
                                   #:force? [force? #f]
                                   #:verbose? [verbose? #f])
  (define-values (out-rktl _dep-rktd _demod-cache)
    (webify-read-syntax-cache-paths cache-root))
  (define fingerprint-path
    (path-add-extension out-rktl #".fingerprint.rktd"))
  (define fingerprint (webify-read-syntax-source-fingerprint))
  (make-directory* cache-root)
  (cond
    [(and (not force?)
          (file-exists? out-rktl)
          (cached-fingerprint-valid? fingerprint-path fingerprint))
     (when verbose?
       (fprintf (current-error-port)
                "provider-cache: expander/read-syntax demod hit: ~a\n"
                out-rktl))
     (values 0 "using cached expander/read-syntax demod linklet\n" out-rktl)]
    [else
     (call-with-provider-cache-lock
      out-rktl
      (lambda ()
        (cond
          [(and (not force?)
                (file-exists? out-rktl)
                (cached-fingerprint-valid? fingerprint-path fingerprint))
           (when verbose?
             (fprintf (current-error-port)
                      "provider-cache: expander/read-syntax demod hit: ~a\n"
                      out-rktl))
           (values 0 "using cached expander/read-syntax demod linklet\n" out-rktl)]
          [else
           (when verbose?
             (fprintf (current-error-port)
                      "provider-cache: expander/read-syntax demod miss; regenerating: ~a\n"
                      out-rktl))
           (define stdout (open-output-string))
           (define stderr (open-output-string))
           (define command (webify-read-syntax-demod-command cache-root))
           (define status
             (parameterize ([current-output-port stdout]
                            [current-error-port stderr])
               (apply system*/exit-code command)))
           (when (zero? status)
             (write-cache-fingerprint! fingerprint-path fingerprint))
           (values status
                   (string-append (get-output-string stdout)
                                  (get-output-string stderr))
                   out-rktl)])))]))

;; webify-read-syntax-linklet : [#:cache-root path-string?] [#:force? boolean?] [#:verbose? boolean?] -> any/c
;;   Return the cached flattened read-syntax linklet, generating it if needed.
(define (webify-read-syntax-linklet #:cache-root [cache-root webify-read-syntax-default-cache-root]
                                    #:force? [force? #f]
                                    #:verbose? [verbose? #f])
  (define-values (status output out-rktl)
    (webify-read-syntax-demod! #:cache-root cache-root
                               #:force? force?
                               #:verbose? verbose?))
  (unless (zero? status)
    (error 'webify-read-syntax-linklet
           "expander/read-syntax demod failed with status ~a\n~a"
           status
           output))
  (call-with-input-file out-rktl read))

;; webify-read-syntax-private-cell-symbol : symbol? -> symbol?
;;   Private top-level cell used to publish read-syntax provider exports safely.
(define (webify-read-syntax-private-cell-symbol export)
  (unless (memq export webify-read-syntax-export-symbols)
    (raise-argument-error 'webify-read-syntax-private-cell-symbol
                          "expander/read-syntax export symbol"
                          export))
  (string->symbol (format "webify-expander-read-syntax-export-cell$~a" export)))

;; webify-read-syntax-alias-forms : (hash/c symbol? symbol?) -> (listof datum?)
;;   Bind private Webify-owned read-syntax names to generated provider cells.
(define (webify-read-syntax-alias-forms export-cells)
  (for/list ([export (in-list webify-read-syntax-export-symbols)])
    (define cell (hash-ref export-cells export))
    `(begin
       (define ,(webify-read-syntax-private-cell-symbol export)
         ,cell)
       (define ,export
         (module-variable-ref
          ,(webify-read-syntax-private-cell-symbol export))))))
