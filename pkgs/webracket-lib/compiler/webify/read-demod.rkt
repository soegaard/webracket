#lang racket/base

;; Build the staged expander/read provider using the installed Racket compiler.

(provide demodularize-read)

(require compiler/demodularizer/main
         racket/cmdline
         racket/file
         racket/list
         racket/match
         racket/path
         "faslable-linklet.rkt")

;; compiled-read-linklet : compiled-module-expression? -> list?
;;   Recover the closed runtime body and public exports of the merged reader.
(define (compiled-read-linklet compiled)
  (define who    'demodularize-read)
  (define parsed (webify-compiled-expression->zo compiled))
  (unless (webify-zo-linklet-bundle? parsed)
    (error who "expected one merged expander/read module bundle"))
  (define bundle (webify-zo-linklet-bundle->hash parsed))
  (define linklet
    (webify-faslable-correlated-linklet->datum (hash-ref bundle 0 #f)))
  (unless (and (list? linklet) (>= (length linklet) 3) (eq? (car linklet) 'linklet))
    (error who "expected a machine-independent runtime linklet"))
  ;; The reader's reachable definitions have no module imports. Do not turn a
  ;; future unresolved host import into an unrelated WebRacket primitive.
  (unless (andmap null? (cadr linklet))
    (error who "unsupported expander/read provider imports: ~s" (cadr linklet)))
  (define-values (variables syntaxes) (module-compiled-exports compiled 'defined-names))
  (define phase0 (assv 0 variables))
  (unless (and phase0 (not (assv 0 syntaxes)))
    (error who "expected runtime variable exports for the expander/read provider"))
  (define exports
    (for/list ([entry (in-list (cdr phase0))])
      (match entry
        [(list public '() internal)
         (unless (memq internal (caddr linklet))
           (error who "missing runtime definition for export ~s" public))
         (list internal public)]
        [_ (error who "unexpected expander/read export metadata: ~s" entry)])))
  `(linklet () ,exports ,@(cdddr linklet)))

;; demodularize-read : path-string? path-string? -> list?
;;   Extract the staged reader together with its reachable host definitions.
(define (demodularize-read source work-directory)
  (define compiled
    (demodularize source
                  #:work-directory work-directory
                  #:keep-syntax? #f
                  #:include-submodules '()
                  ;; Extract this fixed provider's exported implementation,
                  ;; excluding unrelated racket/base module initialization.
                  ;; Reachable reader parameters, structs, and tables remain.
                  #:prune-definitions? #t
                  #:recompile #f
                  #:return-bundle? #t))
  (compiled-read-linklet compiled))

(module+ main
  (command-line
   #:args (source work-directory output dependencies)
   (define work-path (simple-form-path work-directory))
   (define linklet (demodularize-read source work-path))
   (call-with-output-file output
     (lambda (out) (write linklet out) (newline out))
     #:exists 'truncate/replace)
   ;; Keep the installed compiler's dependency inventory for inspection. The
   ;; provider fingerprint invalidates both extraction and lowered forms.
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
