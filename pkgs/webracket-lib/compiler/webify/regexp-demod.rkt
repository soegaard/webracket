#lang racket/base

;; Build the staged regexp provider using the installed Racket compiler.

(provide demodularize-regexp)

(require compiler/demodularizer/main
         racket/cmdline
         racket/file
         racket/list
         racket/match
         racket/path
         "faslable-linklet.rkt")

;; compiled-regexp-linklet : compiled-module-expression? -> list?
;;   Recover the runtime body and public export names from a merged module.
(define (compiled-regexp-linklet compiled)
  (define who 'demodularize-regexp)
  (define parsed (webify-compiled-expression->zo compiled))
  (unless (webify-zo-linklet-bundle? parsed)
    (error who "expected one merged regexp module bundle"))
  (define bundle (webify-zo-linklet-bundle->hash parsed))
  (define linklet
    (webify-faslable-correlated-linklet->datum (hash-ref bundle 0 #f)))
  (unless (and (list? linklet) (>= (length linklet) 3) (eq? (car linklet) 'linklet))
    (error who "expected a machine-independent runtime linklet"))
  (define-values (variables syntaxes) (module-compiled-exports compiled 'defined-names))
  (define phase0 (assv 0 variables))
  (unless (and phase0 (not (assv 0 syntaxes)))
    (error who "expected runtime variable exports for the regexp provider"))
  (define exports
    (for/list ([entry (in-list (cdr phase0))])
      (match entry
        [(list public '() internal)
         (unless (memq internal (caddr linklet))
           (error who "missing runtime definition for export ~s" public))
         (list internal public)]
        [_ (error who "unexpected regexp export metadata: ~s" entry)])))
  ;; The merged regexp implementation uses the host's built-in formatter in
  ;; keyword-arity diagnostics. WebRacket supplies that bootstrap primitive.
  ;; Reject other imports instead of silently changing their binding identity.
  (define primitive-aliases
    (append-map
     (lambda (imports)
       (filter-map
        (lambda (entry)
          (define-values (external internal)
            (match entry
              [(? symbol? name) (values name name)]
              [(list (? symbol? external) (? symbol? internal))
               (values external internal)]
              [_ (error who "unexpected regexp import: ~s" entry)]))
          (unless (eq? external 'format)
            (error who "unsupported regexp provider import: ~s" external))
          (and (not (eq? external internal))
               `(define-values (,internal) ,external)))
        imports))
     (cadr linklet)))
  `(linklet () ,exports ,@primitive-aliases ,@(cdddr linklet)))

;; demodularize-regexp : path-string? path-string? -> list?
;;   Extract the staged regexp implementation with its reachable host helpers.
(define (demodularize-regexp source work-directory)
  (define compiled
    (demodularize source
                  #:work-directory work-directory
                  #:keep-syntax? #f
                  #:include-submodules '()
                  ;; This is an export-rooted extraction of the fixed regexp
                  ;; implementation, not a general module loader. In particular,
                  ;; unrelated host racket/base initializers must not become
                  ;; part of the WebRacket provider. Keep the definitions needed
                  ;; by regexp exports, including their struct and table setup.
                  #:prune-definitions? #t
                  #:recompile #f
                  #:return-bundle? #t))
  (compiled-regexp-linklet compiled))

(module+ main
  (command-line
   #:args (source work-directory output dependencies)
   (define work-path (simple-form-path work-directory))
   (define linklet (demodularize-regexp source work-path))
   (call-with-output-file output
     (lambda (out) (write linklet out) (newline out))
     #:exists 'truncate/replace)
   ;; Record the host compilation dependencies for inspection. The provider's
   ;; fingerprint separately invalidates both extraction and lowered forms.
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
