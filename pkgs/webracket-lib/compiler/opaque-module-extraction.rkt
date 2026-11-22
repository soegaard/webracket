#lang racket

;; Extraction policy for the experimental separate-module compiler. Only host
;; support may load compiled implementations; application imports are declarations
;; containing unknown, mutable bindings and their public binding identities.
(provide opaque-file->module-graph+sources opaque-file->module-reports current-opaque-extraction-events
         opaque-report-interface
         (rename-out [normalize-exports normalize-module-report-exports]
                     [with-metadata module-report-with-metadata]))
(require file/sha1 syntax/modresolve racket/runtime-path compiler/compilation-path
         (only-in compiler/cm make-compilation-manager-load/use-compiled-handler
                  manager-skip-file-handler manager-compile-notify-handler)
         "driver.rkt" "webify/module-extractor.rkt"
         (only-in "webify/module-extractor-spike.rkt"
                  webify-module-bundle-entry webify-module-bundle-entry-key
                  webify-module-bundle-entry-datum webify-module-bundle-entry-exports))

(define-runtime-path policy-source "opaque-module-extraction.rkt")
(define current-opaque-extraction-events (make-parameter '()))
;; Restart extraction before retaining results compiled against stale host code.
(struct exn:host-input-change exn () #:transparent)
(define current-fresh-host-cache? (make-parameter #f))
(define current-installed-host-fallback? (make-parameter #t))

;; record! : symbol? hash? -> void?
;;   Expose extraction work and loader choices without relying on wall-clock tests.
(define (record! kind fields)
  (current-opaque-extraction-events
   (cons (hash-set fields 'kind (symbol->string kind)) (current-opaque-extraction-events))))

;; canonical-path : path-string? -> path?
;;   Use a single file identity for declarations, dependency keys, and cache paths.
(define (canonical-path path) (simplify-path (path->complete-path path) #t))

;; content-digest : path-string? -> (or/c string? #f)
;;   Detect same-size and same-timestamp edits as well as removed dependencies.
(define (content-digest path)
  (and (file-exists? path) (call-with-input-file path sha1)))

;; metadata : report? symbol? -> any/c
;;   Read serializable policy metadata preserved in a report cache.
(define (metadata report key)
  (for/first ([entry (in-list (webify-module-report-bundle-entries report))]
              #:when (eq? key (webify-module-bundle-entry-key entry)))
    (webify-module-bundle-entry-datum entry)))

;; opaque-report-interface : report? -> list?
;;   Return (public-name defining-path canonical-binding) rows, without bodies.
(define (opaque-report-interface report) (metadata report 'opaque-interface))

;; with-metadata : report? symbol? any/c -> report?
;;   Attach a policy record without disturbing compiled protocol metadata.
(define (with-metadata report key value)
  (struct-copy webify-module-report report
    [bundle-entries
     (cons (webify-module-bundle-entry key 'metadata '() '() value #f)
           (filter (lambda (e) (not (eq? key (webify-module-bundle-entry-key e))))
                   (webify-module-report-bundle-entries report)))]))

;; normalize-exports : report? hash? -> report?
;;   Keep internal definitions local while publishing canonical public names.
(define (normalize-exports report names)
  (match-define `(linklet ,imports ,exports ,body ...)
    (webify-module-report-phase0-linklet-datum report))
  (define public (hash-values names))
  (define reserved (append public (map (lambda (e) (if (pair? e) (cadr e) e)) exports)))
  ;; private-name : symbol? -> symbol?
  ;;   Avoid collisions with another private or public export when renaming cells.
  (define (private-name external)
    (for/first ([index (in-naturals)]
                #:do [(define name (string->symbol (format "webracket-private:~a:~a" external index)))]
                #:unless (memq name reserved))
      (set! reserved (cons name reserved))
      name))
  (define renamed
    (for/list ([export (in-list exports)])
      (define internal (if (pair? export) (car export) export))
      (define external (if (pair? export) (cadr export) export))
      (list internal
            (hash-ref names external
                      (lambda ()
                        (if (memq external public)
                            (private-name external)
                            external))))))
  (define datum `(linklet ,imports ,renamed ,@body))
  (struct-copy webify-module-report report
    [phase0-exports renamed] [phase0-linklet-datum datum]
    [bundle-entries
     (for/list ([entry (in-list (webify-module-report-bundle-entries report))])
       (if (equal? (webify-module-bundle-entry-key entry) 0)
           (struct-copy webify-module-bundle-entry entry [exports renamed] [datum datum])
           entry))]))

;; opaque-file->module-reports : path-string? -> (values symbol? list? list?)
;;   Keep any rebuilt host bytecode under the provider cache, using installed .zo files.
(define (opaque-file->module-reports filename
                                    #:interfaces [interfaces #f] ; Default: discover sources.
                                    #:path->name [path->name #f] ; Default: source-relative names.
                                    #:provider-interfaces [provider-interfaces #f]
                                    #:module-paths [module-paths #f]) ; Default: discover collection providers.
  (define policy (provider-cache-path "opaque-host-generation.rktd"))
  (define generation
    (and (file-exists? policy) (call-with-input-file policy read)))
  ;; extract : (or/c string? #f) boolean? -> (values symbol? list? list?)
  ;;   After a host input changes, rebuild its host environment into a private
  ;;   generation. Installed bytecode can otherwise retain inlined macro values
  ;;   when a dependency rebuild has the same whole-second timestamp.
  (define (extract generation fresh?)
    (parameterize ([current-compiled-file-roots
                    (if generation
                        (list (path->complete-path (provider-cache-path generation)))
                        (cons (path->complete-path (provider-cache-path "host-compiled"))
                              (current-compiled-file-roots)))]
                   [current-fresh-host-cache? fresh?]
                   [current-installed-host-fallback? (not generation)])
      (extract-opaque-module-reports filename interfaces path->name provider-interfaces module-paths)))
  (with-handlers ([exn:host-input-change?
                   (lambda (_exn)
                     (make-directory* (current-provider-cache-dir))
                     (define directory
                       (make-temporary-file "host-generation-~a" 'directory
                                            (current-provider-cache-dir)))
                     (define next (path->string (file-name-from-path directory)))
                     (record! 'host-invalidation (hasheq 'generation next))
                     (define-values (root reports paths) (extract next #t))
                     (call-with-output-file policy (lambda (out) (write next out))
                                            #:exists 'truncate/replace)
                     (values root reports paths))])
    (extract generation #f)))

;; extract-opaque-module-reports : path-string? -> (values symbol? list? list?)
;;   Discover interfaces dependency-first and compile each body against placeholders.
(define (extract-opaque-module-reports filename interfaces path->name provider-interfaces module-paths)
  (define started (current-inexact-milliseconds))
  (define root (canonical-path filename))
  (define name-local (or path->name (make-local-module-namer root)))
  (define sources (make-hash))
  (define dependencies (make-hash))
  (define order '())
  (define active (make-hash))
  ;; discover! : path? -> void?
  ;;   Read direct dependencies before exposing any user module to the host loader.
  (define (discover! path)
    (when (hash-ref active path #f)
      (error 'separate-modules "local module cycle is not supported: ~a" path))
    (unless (hash-has-key? sources path)
      (hash-set! active path #t)
      (define stx (read-webracket/base-module path))
      (hash-set! sources path stx)
      ;; requires : any/c -> (listof path?)
      ;;   Traverse top-level begins, but never quoted data or nested modules.
      (define (requires form)
        (match form
          [(cons (or 'begin '#%module-begin) forms) (append-map requires forms)]
          [(cons 'require _) (local-require-form-paths form (path-only path))]
          [_ '()]))
      (define collection-deps
        (if module-paths
            (for/list ([name (in-list (module-datum-direct-require-symbols (syntax->datum stx)))])
              (hash-ref module-paths name
                        (lambda () (error 'compile-module "collection import has no runtime interface: ~a" name))))
            '()))
      (define deps
        (match (syntax->datum stx)
          [`(module ,_ ,_ ,forms ...)
           (remove-duplicates (append collection-deps (map canonical-path (append-map requires forms))))]))
      (hash-set! dependencies path deps)
      (cond
        [interfaces
         (for ([dependency (in-list deps)])
           (unless (hash-has-key? interfaces dependency)
             (error 'compile-module "user import has no opaque runtime interface: ~a" dependency)))]
        [else (for-each discover! deps)])
      (hash-remove! active path)
      (set! order (cons path order))))
  (discover! root)
  (set! order (reverse order))
  (define reports (make-hash))
  (define namespace #f)
  (define compile-report #f)
  (define managed-loader #f)
  (define rebuilt-host? #f)
  (define notify-host-compile (manager-compile-notify-handler))
  (define declared (make-hash))
  (define active-user-name (make-parameter #f))
  (define active-user-directory (make-parameter #f))
  (define base-resolver (current-module-name-resolver))
  (define base-loader (current-load))
  (define host-digests (make-hash))
  ;; user-path? : path? -> boolean?
  ;;   Identify declarations without testing for a dependency source on disk.
  (define (user-path? path)
    (or (hash-has-key? sources path)
        (and interfaces (hash-has-key? interfaces path))))
  ;; interface-for : path? -> list?
  ;;   Read only public declaration rows for an independently compiled import.
  (define (interface-for path)
    (if (and interfaces (hash-has-key? interfaces path))
        (hash-ref interfaces path)
        (opaque-report-interface (hash-ref reports path))))
  ;; digest : path-string? -> (or/c string? #f)
  ;;   Hash host inputs once per build, never retain stale digests between builds.
  (define (digest path) (hash-ref! host-digests path (lambda () (content-digest path))))
  ;; resolve-index : module-path-index? path? -> any/c
  ;;   Resolve catalog aliases without looking for an installed collection.
  (define (resolve-index mpi source)
    (define-values (spec base) (module-path-index-split mpi))
    (or (and module-paths (hash-ref module-paths (module-path-compile-stub-name spec) #f))
        (resolve-module-path-index mpi source)))
  ;; guarded-resolver : resolver arguments -> resolved-module-path?
  ;;   Reject undeclared local imports instead of falling back to a real user .zo.
  (define guarded-resolver
    (case-lambda
      [(module-path source syntax load?)
       (define importer (and (resolved-module-path? source) (resolved-module-path-name source)))
       (define catalog-path
         (and module-paths
              (or (and (path? importer) (user-path? (canonical-path importer)))
                  (and (not importer) (active-user-name)
                       (equal? (current-load-relative-directory) (active-user-directory)))
                  (and (symbol? importer) (active-user-name)
                       (string=? (symbol->string importer) (symbol->string (active-user-name)))))
              (hash-ref module-paths (module-path-compile-stub-name module-path) #f)))
       (define resolved (if catalog-path (make-resolved-module-path catalog-path)
                            (base-resolver module-path source syntax #f)))
       (define name (resolved-module-path-name resolved))
       (define path (and (path? name) (canonical-path name)))
       (define user-import?
         (and path
              (or (user-path? path)
                  (and (configured-local-collection-root)
                       (path-within? (configured-local-collection-root) path))
                  (and (or (string? module-path)
                           (and (pair? module-path) (eq? (car module-path) 'file)))
                       (or (and (path? importer) (user-path? (canonical-path importer)))
                           (and (symbol? importer) (active-user-name)
                                (equal? (current-load-relative-directory) (active-user-directory))
                                (equal? (symbol->string importer) (symbol->string (active-user-name)))))))))
       (when (and load? user-import? (not (hash-ref declared path #f)))
         (error 'separate-modules "user import has no opaque runtime interface: ~a" name))
       (if (and path (hash-ref declared path #f))
           (make-resolved-module-path path)
           (base-resolver module-path source syntax load?))]
      [(resolved other-namespace) (base-resolver resolved other-namespace)]))
  ;; observe-load : path? any/c -> any/c
  ;;   Report actual source/bytecode loads and prohibit user implementation loads.
  (define (observe-load path module-name)
    (define source
      (if (equal? (path-get-extension path) #".zo")
          (build-path (path-only (path-only path))
                      (regexp-replace #rx"_([^_.]+)[.]zo$"
                                      (path->string (file-name-from-path path)) ".\\1"))
          path))
    (when (user-path? (canonical-path source))
      (error 'separate-modules "attempted to load a user implementation: ~a" path))
    (record! 'host-load (hasheq 'path (path->string path)))
    (base-loader path module-name))
  ;; ensure-namespace! : -> void?
  ;;   Lazily allocate a fresh declaration space; host modules use normal .zo loading.
  (define (ensure-namespace!)
    (unless namespace
      (define begin (current-inexact-milliseconds))
      (set! namespace (make-base-namespace))
      (set! compile-report
            (make-local-module-report-compiler namespace guarded-resolver
                                               #:provider-interfaces provider-interfaces
                                               #:opaque-providers? (and module-paths #t)))
      (unless (null? (use-compiled-file-paths))
        (set! managed-loader
              (parameterize ([current-namespace namespace])
                (make-compilation-manager-load/use-compiled-handler))))
      (record! 'namespace (hasheq 'milliseconds (- (current-inexact-milliseconds) begin)))))
  ;; declare! : path? -> void?
  ;;   Publish aliases/re-exports with their original identity, using unknown cells.
  (define (declare! path)
    (unless (hash-ref declared path #f)
      (define rows (interface-for path))
      (for-each declare!
                (if interfaces
                    (remove-duplicates (filter (lambda (p) (not (equal? p path))) (map cadr rows)))
                    (hash-ref dependencies path)))
      (define own
        (sort (remove-duplicates
               (for/list ([row (in-list rows)] #:when (equal? (cadr row) path)) (caddr row)))
              symbol<?))
      (define reexports
        (filter (lambda (row) (not (equal? (cadr row) path))) rows))
      (define aliases
        (for/list ([row (in-list reexports)] [i (in-naturals)])
          (list row (string->symbol (format "opaque-import:~a" i)))))
      (parameterize ([current-namespace namespace]
                     [current-module-name-resolver guarded-resolver]
                     [current-module-declare-name (make-resolved-module-path path)]
                     [current-module-declare-source path]
                     [compile-enforce-module-constants #f])
        ;; Keep the generator's syntax bindings, so an export named `provide`
        ;; or `define-values` cannot capture the placeholder's declaration forms.
        (eval #`(module opaque racket/base
                  #,@(for/list ([binding (in-list own)])
                       #`(define-values (#,(datum->syntax #f binding)) #f))
                  #,@(for/list ([alias (in-list aliases)])
                       (match-define (list (list _ dependency binding) id) alias)
                       #`(require (only-in (file #,(path->string dependency))
                                          [#,(datum->syntax #f binding) #,(datum->syntax #f id)])))
                  (provide
                   #,@(for/list ([row (in-list rows)] #:when (equal? (cadr row) path))
                        #`(rename-out [#,(datum->syntax #f (caddr row)) #,(datum->syntax #f (car row))]))
                   #,@(for/list ([alias (in-list aliases)])
                        #`(rename-out [#,(datum->syntax #f (cadr alias)) #,(datum->syntax #f (caar alias))]))))))
      (hash-set! declared path #t)))
  ;; host-inputs : compiled-module? path? -> (listof path?)
  ;;   Follow loaded host declarations at every phase, including transitive macros.
  (define (host-inputs compiled source)
    (define seen (make-hash))
    (define files (make-hash))
    ;; visit : resolved-module-path? -> void?
    ;;   Stop at user placeholders and primitive modules, recording host source files.
    (define (visit resolved)
      (unless (hash-ref seen resolved #f)
        (hash-set! seen resolved #t)
        (define name (resolved-module-path-name resolved))
        (define path (if (pair? name) (car name) name))
        (unless (and (path? path) (user-path? (canonical-path path)))
          (when (and (path? path) (file-exists? path)) (hash-set! files path #t))
          (when (module-declared? resolved #f)
            (for* ([phase (in-list (module->imports resolved))] [mpi (in-list (cdr phase))])
              ;; Reflected MPIs have unbound self indexes. Resolve relative
              ;; imports against their declaring file, never the process cwd.
              (define target
                (resolve-module-path-index mpi
                 (cond [(pair? name) (cons 'submod name)]
                       [(path? name) name] [else source])))
              (visit (make-resolved-module-path
                      (if (and (pair? target) (eq? (car target) 'submod))
                          (cdr target) target))))))))
    (parameterize ([current-namespace namespace])
      (for* ([phase (in-list (module-compiled-imports compiled))] [mpi (in-list (cdr phase))])
        (define path (resolve-index mpi source))
        (define resolved
          (make-resolved-module-path (if (and (pair? path) (eq? (car path) 'submod))
                                         (cdr path) path)))
        (visit resolved)))
    (define paths (hash-keys files))
    (sort (remove-duplicates
           (append paths
                   (if (null? (use-compiled-file-paths)) '()
                       (for/list ([path (in-list paths)])
                         (get-compilation-bytecode-file path)))))
          string<? #:key path->string))
  ;; public-interface : compiled-module? path? -> (values list? hash?)
  ;;   Use authoritative exports, preserving alias groups and re-export origins.
  (define (public-interface compiled path)
    (define-values (values-exports syntax-exports) (module-compiled-exports compiled 'defined-names))
    (when (pair? (cdr (or (assoc 0 syntax-exports) '(0))))
      (error 'separate-modules "local syntax exports are not supported by the runtime-only prototype: ~a" path))
    (define rows (cdr (or (assoc 0 values-exports) '(0))))
    (define own-names (make-hasheq))
    (for ([row (in-list (sort rows symbol<? #:key car))] #:when (null? (cadr row)))
      (hash-ref! own-names (caddr row) (lambda () (car row))))
    (values
     (for/list ([row (in-list rows)])
       (match-define (list public origins internal) row)
       (cond
         [(null? origins) (list public path (hash-ref own-names internal))]
         [else
          (define origin (car origins))
          (define mpi (if (pair? origin) (car origin) origin))
          (define imported (if (pair? origin) (caddr origin) public))
          (when (and (pair? origin) (not (and (equal? (cadr origin) 0) (equal? (cadddr origin) 0))))
            (error 'separate-modules "unsupported re-export phase: ~a" public))
          (define dependency (canonical-path (resolve-index mpi path)))
          (unless (or (hash-has-key? reports dependency)
                      (and interfaces (hash-has-key? interfaces dependency)))
            (error 'separate-modules "re-export requires a local runtime interface: ~a from ~a" public dependency))
          (define target (assoc imported (interface-for dependency)))
          (unless target (error 'separate-modules "missing re-export ~a" imported))
          (cons public (cdr target))]))
     own-names))
  (for ([path (in-list order)])
    (define begin (current-inexact-milliseconds))
    (define cache (provider-cache-path "opaque-local-reports"
                                       (string-append (provider-cache-string-segment (path->string path)) ".rktd")))
    (define key
      (list 'opaque-local-report 3 (and interfaces #t) (version) (system-type 'vm)
            (getenv "WEBRACKET_BROWSER") (current-webracket/base-provider-substitutions?)
            (collection-paths-fingerprint) (cache-readable-datum (use-compiled-file-paths))
            (cache-readable-datum (current-compiled-file-roots)) (digest policy-source)
            (local-module-graph-extractor-fingerprint) (path->string path) (content-digest path)
            (for/list ([dep (in-list (hash-ref dependencies path))])
              (list (path->string dep) (cache-readable-datum (interface-for dep))))
            (cache-readable-datum provider-interfaces)))
    (define cached
      (and (not (current-provider-cache-force?)) (file-exists? cache)
           (with-handlers ([exn:fail? (lambda (_) #f)])
             (match (call-with-input-file cache read)
               [(list saved-key host-fingerprints report)
                (unless (or (current-fresh-host-cache?)
                            (for/and ([item (in-list host-fingerprints)])
                              (equal? (cadr item) (digest (car item)))))
                  (raise (exn:host-input-change "host dependencies changed" (current-continuation-marks))))
                (and (equal? key saved-key) (cache-datum->provider-report report))]
               [_ #f]))))
    (define report
      (or cached
          (parameterize ([current-load observe-load]
                         [compile-enforce-module-constants #f]
                         [compile-context-preservation-enabled #t])
            (ensure-namespace!)
            (define public #f)
            (define own #f)
            (define host-paths '())
            (define compile-start (current-inexact-milliseconds))
            (define decompile-start #f)
            (define raw
              (parameterize ([current-load/use-compiled (or managed-loader (current-load/use-compiled))]
                             [manager-compile-notify-handler
                              (lambda (candidate)
                                (set! rebuilt-host? #t)
                                (record! 'host-recompile (hasheq 'path (path->string candidate)))
                                (notify-host-compile candidate))]
                             [manager-skip-file-handler
                              (lambda (candidate)
                                (when (user-path? (canonical-path candidate))
                                  (error 'separate-modules "host dependency requires a user implementation: ~a" candidate))
                                #f)])
                (for-each declare! (hash-ref dependencies path))
                (parameterize ([active-user-name (cadr (syntax->datum (hash-ref sources path)))]
                               [active-user-directory (path-only path)])
                  (compile-report
                   path #:compiled-observer
                   (lambda (compiled)
                     (record! 'host-compile
                              (hasheq 'path (path->string path)
                                      'milliseconds (- (current-inexact-milliseconds) compile-start)))
                     (set!-values (public own) (public-interface compiled path))
                     (set! host-paths (host-inputs compiled path))
                     (set! decompile-start (current-inexact-milliseconds)))))))
            (when (and rebuilt-host? (current-installed-host-fallback?))
              ;; The same check is needed on a cold report cache: a rebuilt
              ;; dependency can leave an installed parent's timestamp unchanged.
              (raise (exn:host-input-change "host bytecode required rebuilding" (current-continuation-marks))))
            (record! 'decompile
                     (hasheq 'path (path->string path)
                             'milliseconds (- (current-inexact-milliseconds) decompile-start)))
            (define normalized (with-metadata (normalize-exports raw own) 'opaque-interface public))
            (define host-fingerprints
              (for/list ([host (in-list host-paths)]) (list (path->string host) (digest host))))
            (make-directory* (path-only cache))
            (call-with-output-file cache
              (lambda (out) (write (list key host-fingerprints (provider-report->cache-datum normalized)) out))
              #:exists 'truncate/replace)
            normalized)))
    (hash-set! reports path report)
    (record! 'module (hasheq 'path (path->string path) 'name (symbol->string (name-local path))
                            'cacheHit (and cached #t) 'compilations (if cached 0 1)
                            'milliseconds (- (current-inexact-milliseconds) begin))))
  (define localized
    (for/list ([path (in-list order)])
      (define-values (report extra-paths)
        (localize-module-report (hash-ref reports path) path name-local
                                #:known-paths interfaces #:collection-interfaces module-paths))
      (for ([extra (in-list extra-paths)])
        (unless (user-path? (canonical-path extra))
          (error 'separate-modules "user dependency was not discovered before compilation: ~a" extra)))
      ;; The loader uses symbolic identities, while declarations/cache keys use paths.
      (with-metadata report 'opaque-interface
                     (for/list ([row (in-list (opaque-report-interface report))])
                       (list (car row) (name-local (cadr row)) (caddr row))))))
  (record! 'extraction (hasheq 'milliseconds (- (current-inexact-milliseconds) started)))
  (values (name-local root) localized order))

;; opaque-file->module-graph+sources : path-string? -> (values graph? (listof path?))
;;   Compose the cached independent reports with the existing provider graph policy.
(define (opaque-file->module-graph+sources filename)
  (define-values (root reports paths) (opaque-file->module-reports filename))
  (define begin (current-inexact-milliseconds))
  (define graph (webracket/base-reports->module-graph root reports #:local-source-paths paths))
  (record! 'graph (hasheq 'milliseconds (- (current-inexact-milliseconds) begin)))
  (values graph paths))
