#lang racket/base

;; Build the private staged read-syntax provider using the installed compiler.

(provide demodularize-read-syntax)

(require compiler/demodularizer/main
         racket/cmdline
         racket/file
         racket/list
         racket/match
         racket/path
         "faslable-linklet.rkt")

;; compiled-read-syntax-linklet : compiled-module-expression? -> list?
;;   Recover the closed runtime body and public exports of the merged provider.
(define (compiled-read-syntax-linklet compiled)
  (define who    'demodularize-read-syntax)
  (define parsed (webify-compiled-expression->zo compiled))
  (unless (webify-zo-linklet-bundle? parsed)
    (error who "expected one merged read-syntax module bundle"))
  (define bundle (webify-zo-linklet-bundle->hash parsed))
  (define linklet
    (webify-faslable-correlated-linklet->datum (hash-ref bundle 0 #f)))
  (unless (and (list? linklet) (>= (length linklet) 3) (eq? (car linklet) 'linklet))
    (error who "expected a machine-independent runtime linklet"))
  ;; The fixed staged provider is closed after extraction. Reject future host
  ;; imports instead of binding them to unrelated WebRacket primitives.
  (unless (andmap null? (cadr linklet))
    (error who "unsupported read-syntax provider imports: ~s" (cadr linklet)))
  (define-values (variables syntaxes) (module-compiled-exports compiled 'defined-names))
  (define phase0 (assv 0 variables))
  (unless (and phase0 (not (assv 0 syntaxes)))
    (error who "expected runtime variable exports for the read-syntax provider"))
  (define exports
    (for/list ([entry (in-list (cdr phase0))])
      (match entry
        [(list public '() internal)
         (unless (memq internal (caddr linklet))
           (error who "missing runtime definition for export ~s" public))
         (list internal public)]
        [_ (error who "unexpected read-syntax export metadata: ~s" entry)])))
  `(linklet () ,exports ,@(cdddr linklet)))

;; demodularize-read-syntax : path-string? path-string? -> list?
;;   Extract the staged syntax reader and its reachable host definitions.
(define (demodularize-read-syntax source work-directory)
  (define compiled
    (demodularize source
                  #:work-directory work-directory
                  #:keep-syntax? #f
                  #:include-submodules '()
                  ;; Extract the fixed runtime provider's exports. Its syntax
                  ;; objects, properties, namespace state, and mutable default
                  ;; read handler remain reachable runtime definitions.
                  #:prune-definitions? #t
                  #:recompile #f
                  #:return-bundle? #t))
  (compiled-read-syntax-linklet compiled))

(module+ main
  (command-line
   #:args (source work-directory output dependencies)
   (define work-path (simple-form-path work-directory))
   (define linklet (demodularize-read-syntax source work-path))
   (call-with-output-file output
     (lambda (out) (write linklet out) (newline out))
     #:exists 'truncate/replace)
   ;; Record host compilation dependencies for inspection. The provider's
   ;; fingerprint invalidates both extraction and lowered forms.
   (define dependency-files
     (sort (find-files (lambda (path) (equal? (path-get-extension path) #".dep"))
                       work-path)
           string<? #:key path->string))
   (call-with-output-file dependencies
     (lambda (out)
       (write (for/list ([path (in-list dependency-files)])
                (list (path->string (find-relative-path work-path path))
                      (call-with-input-file path read)))
              out)
       (newline out))
     #:exists 'truncate/replace)))
