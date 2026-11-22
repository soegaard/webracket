#lang racket

;; Host expansion uses Racket's serialized linklet directory, including its
;; phase linklets, binding metadata, and language-generated submodules. Wasm
;; consumes only the extracted phase-0 report. Neither format embeds sources.
(provide compile-expansion-artifact read-expansion-interface expansion-binary-path
         expansion-host-identity expansion-runtime-exports current-expansion-host-digests)
(require racket/linklet syntax/modresolve compiler/compilation-path
         "module-artifact.rkt" "driver.rkt" "opaque-module-extraction.rkt"
         "webify/module-extractor.rkt"
         (only-in "webify/module-extractor-spike.rkt"
                  webify-module-bundle-entry-key webify-module-bundle-entry-datum))

;; A build session shares immutable host input checks across module namespaces.
(define current-expansion-host-digests (make-parameter #f))

;; expansion-host-identity : -> list?
;;   Gate host bytecode separately from the Wasm core's semantic ABI.
(define (expansion-host-identity)
  (list 'racket-expansion-directory 1 (version) (system-type 'vm)))

;; expansion-binary-path : path-string? hash? -> path?
;;   Resolve only a published basename, so an artifact can be relocated.
(define (expansion-binary-path interface descriptor)
  (artifact-binary-path interface descriptor 'directory))

;; read-expansion-interface : path-string? -> hash?
;;   Validate the manifest without loading code or consulting producer paths.
(define (read-expansion-interface path)
  (define d (call-with-input-file path read))
  (unless (and (hash? d) (eq? (hash-ref d 'format #f) 'webracket-expansion-artifact)
               (equal? (hash-ref d 'version #f) 1))
    (error 'expansion-artifact "unsupported expansion interface: ~a" path))
  (check-module-id! (hash-ref d 'id))
  (unless (equal? (hash-ref d 'host) (expansion-host-identity))
    (error 'expansion-artifact "incompatible Racket expansion host: ~a" path))
  (unless (equal? (hash-ref d 'manifest-hash)
                  (artifact-digest (hash-remove d 'manifest-hash)))
    (error 'expansion-artifact "expansion manifest fingerprint mismatch: ~a" path))
  (expansion-binary-path path d)
  d)

;; expansion-runtime-exports : hash? -> list?
;;   Include private bytecode-accessible bindings in the runtime cell interface.
(define (expansion-runtime-exports d)
  (append (hash-ref d 'runtime-exports) (hash-ref d 'hidden-exports)))

;; compile-expansion-artifact : path? symbol? path? list? hash? hash? -> (values report? hash? hash?)
;;   Expand one source using published directories and opaque value declarations.
(define (compile-expansion-artifact source id destination expansion-interfaces runtime-catalog collection-paths
                                    #:discover [discover #f]
                                    #:cache? [cache? #t]) ; Defaults: a closed catalog and local extraction cache.
  (define started (current-inexact-milliseconds))
  (check-module-id! id)
  (define source-path (simplify-path (path->complete-path source) #f))
  (define logical-root (build-path (find-system-path 'temp-dir) "webracket-logical-module-root"))
  (define logical-source (build-path logical-root (format "~a.rkt" id)))
  (define catalog
    (for/fold ([catalog (hasheq)]) ([path (in-list expansion-interfaces)])
      (define d (read-expansion-interface path))
      (define name (hash-ref d 'id))
      (when (and (hash-has-key? catalog name) (not (equal? d (cdr (hash-ref catalog name)))))
        (error 'expansion-artifact "conflicting expansion identity: ~a" name))
      (hash-set catalog name (cons (path->complete-path path) d))))
  (when (hash-has-key? catalog id)
    (error 'expansion-artifact "input catalog contains the module being compiled: ~a" id))
  (define host-digests (or (current-expansion-host-digests) (make-hash)))
  ;; host-digest : path-string? -> (or/c string? #f)
  ;;   Hash each installed host input once per invocation, including missing files.
  (define (host-digest path)
    (hash-ref! host-digests path (lambda () (and (file-exists? path) (artifact-file-digest path)))))
  (for ([(name item) (in-hash catalog)])
    (define d (cdr item))
    (unless (equal? (artifact-file-digest (expansion-binary-path (car item) d)) (hash-ref d 'directory-hash))
      (error 'expansion-artifact "expansion directory digest mismatch: ~a" name))
    (unless (for/and ([entry (in-list (hash-ref d 'host-inputs))])
              (equal? (host-digest (car entry)) (cadr entry)))
      (error 'expansion-artifact "installed host expansion inputs changed: rebuild ~a" name))
    (when (hash-has-key? runtime-catalog name)
      (unless (equal? (hash-ref d 'manifest-hash)
                      (hash-ref (cdr (hash-ref runtime-catalog name)) 'expansion-manifest-hash #f))
        (error 'expansion-artifact "runtime/expansion artifact generation mismatch: ~a" name))
      (unless (equal? (hash-ref d 'binding-map) (hash-ref (cdr (hash-ref runtime-catalog name)) 'binding-map #f))
        (error 'expansion-artifact "runtime/expansion binding map mismatch: ~a" name))
      (unless (equal? (sort (expansion-runtime-exports d) symbol<? #:key car)
                      (sort (hash-ref (cdr (hash-ref runtime-catalog name)) 'exports) symbol<? #:key car))
        (error 'expansion-artifact "runtime/expansion binding interface mismatch: ~a" name))))
  (define ids (remove-duplicates (append (hash-keys catalog) (hash-keys runtime-catalog))))
  (define id-paths
    (for/hasheq ([name (in-list ids)])
      (values name (simplify-path
                    (build-path (path-only source-path)
                                (find-relative-path (path-only logical-source)
                                                    (build-path logical-root (format "~a.rkt" name)))) #f))))
  (define path-ids (hash-set (for/hash ([(name path) (in-hash id-paths)]) (values path name)) source-path id))
  (define aliases
    (for*/fold ([aliases (for/hasheq ([(name path) (in-hash collection-paths)])
                           (values name (simplify-path (path->complete-path path) #f)))])
               ([(name item) (in-hash catalog)]
                                            [alias (in-list (hash-ref (cdr item) 'module-paths))])
      (when (and (hash-has-key? aliases alias) (not (equal? (hash-ref aliases alias) (hash-ref id-paths name))))
        (error 'expansion-artifact "conflicting collection alias: ~a" alias))
      (hash-set aliases alias (hash-ref id-paths name))))
  (define namespace (make-base-namespace))
  (define declared (make-hasheq))
  (define visiting (make-hasheq))
  (define base-resolver (current-module-name-resolver))
  ;; add-artifacts! : (listof path-string?) -> void?
  ;;   Extend the live declaration catalog while an expansion is suspended.
  (define (add-artifacts! paths)
    (for ([file (in-list paths)])
      (define d (read-expansion-interface file))
      (define name (hash-ref d 'id))
      (when (eq? name id) (error 'expansion-artifact "expansion dependency cycle: ~a" id))
      (define prior (hash-ref catalog name #f))
      (when (and prior (not (equal? d (cdr prior))))
        (error 'expansion-artifact "conflicting expansion identity: ~a" name))
      (unless (equal? (artifact-file-digest (expansion-binary-path file d)) (hash-ref d 'directory-hash))
        (error 'expansion-artifact "expansion directory digest mismatch: ~a" name))
      (unless (for/and ([entry (in-list (hash-ref d 'host-inputs))])
                (equal? (host-digest (car entry)) (cadr entry)))
        (error 'expansion-artifact "installed host expansion inputs changed: rebuild ~a" name))
      (set! catalog (hash-set catalog name (cons (path->complete-path file) d)))
      (define path
        (simplify-path
         (build-path (path-only source-path)
                     (find-relative-path (path-only logical-source)
                                         (build-path logical-root (format "~a.rkt" name)))) #f))
      (set! id-paths (hash-set id-paths name path))
      (set! path-ids (hash-set path-ids path name))
      (for ([alias (in-list (hash-ref d 'module-paths))])
        (when (and (hash-has-key? aliases alias) (not (equal? (hash-ref aliases alias) path)))
          (error 'expansion-artifact "conflicting collection alias: ~a" alias))
        (set! aliases (hash-set aliases alias path))))
    (for ([file (in-list paths)])
      (define d (read-expansion-interface file))
      (unless (equal? (dependency-key (hash-ref d 'requires) #f) (hash-ref d 'dependency-key))
        (error 'expansion-artifact "stale expansion dependency: rebuild ~a" (hash-ref d 'id)))))
  ;; resolve : module-path? (or/c resolved-module-path? #f) syntax? boolean? -> resolved-module-path?
  ;;   Catalog identities win before filesystem lookup, at every phase.
  (define resolver
    (case-lambda
      [(spec from stx load?)
       (define from-name (and from (resolved-module-path-name from)))
       (define own-import?
         (or (and (path? from-name) (hash-has-key? path-ids (simplify-path from-name #f)))
             (and (or (not from-name) (symbol? from-name))
                  (equal? (current-load-relative-directory) (path-only source-path)))))
       (define discovered
         (and discover own-import? load?
              (discover spec (if (and (path? from-name) (hash-has-key? path-ids (simplify-path from-name #f)))
                                 (hash-ref path-ids (simplify-path from-name #f)) id))))
       (when discovered (add-artifacts! (cadr discovered)))
       (define alias (and own-import? (hash-ref aliases (module-path-compile-stub-name spec) #f)))
       (define resolved
         (cond [discovered (make-resolved-module-path (hash-ref id-paths (car discovered)))]
               [alias (make-resolved-module-path alias)]
               [else (base-resolver spec from stx #f)]))
       (define path (resolved-module-path-name resolved))
       (define name (and (path? path) (hash-ref path-ids (simplify-path path #f) #f)))
       (cond
         [(and name (not (eq? name id)))
          (when load? (declare! name))
          resolved]
         [(and own-import? load? (or (string? spec) (and (pair? spec) (eq? (car spec) 'file))))
          (error 'expansion-artifact "local dependency has no published interface: ~a" spec)]
         [else (base-resolver spec from stx load?)])]
      [(resolved other-namespace) (base-resolver resolved other-namespace)]))
  ;; dependency-key : list? boolean? -> list?
  ;;   Ordinary imports observe syntax; shifted imports also execute runtime code.
  (define (dependency-key requires implementation? [active '()]) ; Default: no active dependency traversal.
    (for/list ([row (in-list requires)])
      (match-define (list phase name) row)
      (define item (hash-ref catalog name #f))
      (cond
        [item
         (when (memq name active) (error 'expansion-artifact "expansion dependency cycle: ~a" name))
         (define d (cdr item))
         (list phase name
               (if (or implementation? (not (equal? phase 0)))
                   (artifact-digest (list (hash-ref d 'own-implementation-hash)
                                          (dependency-key (hash-ref d 'requires) #t (cons name active))))
                   (hash-ref d 'expansion-hash)))]
        [else
         (unless (equal? phase 0)
           (error 'expansion-artifact "phase ~a requires a compiled expansion artifact for ~a" phase name))
         (define d (cdr (hash-ref runtime-catalog name
                                  (lambda () (error 'expansion-artifact "missing expansion dependency: ~a" name)))))
         (list phase name (hash-ref d 'interface-hash))])))
  ;; A consumer cache hit must still reject a dependency whose own macros were
  ;; compiled against an older phase input. Otherwise stale directories could
  ;; silently bypass the check in declare! without being loaded this time.
  (for ([(name item) (in-hash catalog)])
    (define d (cdr item))
    (unless (equal? (dependency-key (hash-ref d 'requires) #f) (hash-ref d 'dependency-key))
      (error 'expansion-artifact "stale expansion dependency: rebuild ~a" name)))
  ;; declare! : symbol? -> void?
  ;;   Declare dependencies before visiting them; never instantiate phase zero here.
  (define (declare! name)
    (when (hash-ref visiting name #f)
      (error 'expansion-artifact "expansion dependency cycle: ~a" name))
    (unless (hash-ref declared name #f)
      (hash-set! visiting name #t)
      (define item (hash-ref catalog name #f))
      (define path (hash-ref id-paths name))
      (define code
        (cond
          [item
           (define d (cdr item))
           (unless (equal? (dependency-key (hash-ref d 'requires) #f) (hash-ref d 'dependency-key))
             (error 'expansion-artifact "stale expansion dependency: rebuild ~a" name))
           (for ([row (in-list (hash-ref d 'requires))]) (declare! (cadr row)))
           (define binary (expansion-binary-path (car item) d))
           (unless (equal? (artifact-file-digest binary) (hash-ref d 'directory-hash))
             (error 'expansion-artifact "expansion directory digest mismatch: ~a" name))
           (parameterize ([read-accept-compiled #t]) (call-with-input-file binary read))]
          [else
           (define d (cdr (hash-ref runtime-catalog name)))
           (define rows (hash-ref d 'exports))
           (define origins (remove-duplicates (filter (lambda (origin) (not (eq? origin name))) (map cadr rows))))
           (for-each declare! origins)
           (define reexports
             (for/list ([row (in-list rows)] #:unless (eq? (cadr row) name))
               (cons row (gensym 'opaque-import))))
           ;; Value-only interfaces remain opaque. A phase shift is rejected by
           ;; dependency-key or the initializer, never satisfied by dummy values.
           ;; Keep generator bindings hygienic, including exports named provide.
           #`(module opaque racket/base
               #,@(for/list ([binding (in-list (remove-duplicates
                                               (for/list ([row (in-list rows)] #:when (eq? (cadr row) name)) (caddr row))))])
                    #`(define-values (#,(datum->syntax #f binding))
                        (error 'expansion-artifact
                               "executing a shifted import requires an expansion artifact: ~a" '#,name)))
               #,@(for/list ([alias (in-list reexports)])
                    #`(require (only-in (file #,(path->string (hash-ref id-paths (cadar alias))))
                                       [#,(datum->syntax #f (caddar alias)) #,(datum->syntax #f (cdr alias))])))
               (provide
                #,@(for/list ([row (in-list rows)] #:when (eq? (cadr row) name))
                     #`(rename-out [#,(datum->syntax #f (caddr row)) #,(datum->syntax #f (car row))]))
                #,@(for/list ([alias (in-list reexports)])
                     #`(rename-out [#,(datum->syntax #f (cdr alias)) #,(datum->syntax #f (caar alias))]))))]))
      (parameterize ([current-namespace namespace] [current-module-name-resolver resolver]
                     [current-module-declare-name (make-resolved-module-path path)]
                     [current-module-declare-source path] [compile-enforce-module-constants #f])
        (eval code))
      (hash-remove! visiting name)
      (hash-set! declared name #t)))
  (define stem (format "~a-~a" (last (string-split (symbol->string id) "/")) (substring (artifact-digest id) 0 8)))
  (make-directory* destination)
  (define interface (build-path destination (string-append stem ".wre")))
  (define binary (build-path destination (string-append stem ".zo")))
  (define cache (build-path destination (string-append "." stem ".expansion.rktd")))
  (define source-key
    (artifact-digest (list (expansion-host-identity) id (path->string source-path) (artifact-file-digest source-path)
                           (sort (for/list ([(name path) (in-hash aliases)])
                                   (list name (hash-ref path-ids (simplify-path path #f)))) symbol<? #:key car)
                           (collection-paths-fingerprint)
                           (local-module-graph-extractor-fingerprint)
                           (artifact-file-digest (build-path webracket-root "pkgs/webracket-lib/compiler/expansion-artifact.rkt"))
                           (current-webracket/base-provider-substitutions?) (getenv "WEBRACKET_BROWSER"))))
  (define cached
    (and cache? (file-exists? interface) (file-exists? cache)
         (with-handlers ([exn:fail? (lambda (_) #f)])
           (define d (read-expansion-interface interface))
           (and (equal? source-key (hash-ref d 'source-key))
                (equal? (dependency-key (hash-ref d 'requires) #f) (hash-ref d 'dependency-key))
                (for/and ([entry (in-list (hash-ref d 'host-inputs))])
                  (equal? (host-digest (car entry)) (cadr entry)))
                (equal? (artifact-file-digest binary) (hash-ref d 'directory-hash))
                (list d (cache-datum->provider-report (call-with-input-file cache read)))))))
  (define expansion-output (open-output-string))
  (define-values (report descriptor)
    (cond
      [cached
       ;; A phase-0 dependency's body can change without re-expanding this
       ;; module. Refresh its executable closure fingerprint for future shifted
       ;; imports while retaining the directory and extracted runtime report.
       (define d (hash-remove (car cached) 'manifest-hash))
       (define refreshed
         (hash-set d 'implementation-hash
                   (artifact-digest (list (hash-ref d 'own-implementation-hash)
                                          (dependency-key (hash-ref d 'requires) #t)))))
       (define complete (hash-set refreshed 'manifest-hash (artifact-digest refreshed)))
       (call-with-output-file interface (lambda (out) (write complete out) (newline out)) #:exists 'replace)
       (values (cadr cached) complete)]
      [else
       (define compiled #f)
       (define raw
         (parameterize ([current-namespace namespace] [current-module-name-resolver resolver]
                        [compile-enforce-module-constants #f] [compile-context-preservation-enabled #t]
                        [current-output-port expansion-output])
           (compile-webracket/base-module-file-report
            source-path #:namespace namespace #:module-name-resolver resolver
            #:compiled-observer (lambda (code) (set! compiled code)))))
       (unless (linklet-directory? compiled)
         (error 'expansion-artifact "host compiler did not produce a linklet directory"))
       (unless (and (null? (module-compiled-submodules compiled #f))
                    (for/and ([child (in-list (module-compiled-submodules compiled #t))])
                      (define name (module-compiled-name child))
                      (eq? (if (list? name) (last name) name) 'configure-runtime)))
         (error 'expansion-artifact "user submodules are not supported by this prototype"))
       ;; resolve-index : module-path-index? path? -> any/c
       ;;   Resolve paths using the same declaration aliases as compilation.
       (define (resolve-index mpi base)
         (define-values (spec parent) (module-path-index-split mpi))
         (or (hash-ref aliases (module-path-compile-stub-name spec) #f)
             (resolve-module-path-index mpi base)))
       (define requires
         (sort (remove-duplicates
                (for*/list ([entry (in-list (module-compiled-imports compiled))]
                            #:do [(unless (exact-nonnegative-integer? (car entry))
                                    (error 'expansion-artifact "unsupported dependency phase: ~a" (car entry)))]
                            [mpi (in-list (cdr entry))]
                            #:do [(define path (resolve-index mpi source-path))]
                            #:when (and (path? path) (hash-has-key? path-ids (simplify-path path #f))))
                  (list (car entry) (hash-ref path-ids (simplify-path path #f)))))
               string<? #:key (lambda (v) (format "~s" v))))
       (define dep-key (dependency-key requires #f))
       (define-values (value-exports syntax-exports) (module-compiled-exports compiled 'defined-names))
       (define own-names (make-hasheq))
       (define rows (cdr (or (assoc 0 value-exports) '(0))))
       (for ([row (in-list (sort rows symbol<? #:key car))] #:when (null? (cadr row)))
         (hash-ref! own-names (caddr row) (lambda () (car row))))
       ;; export-row : list? -> list?
       ;;   Preserve canonical defining bindings across public re-exports.
       (define (export-row row)
         (match-define (list public origins internal) row)
         (cond
           [(null? origins) (list public id (hash-ref own-names internal))]
           [else
            (define origin (car origins))
            (define path (resolve-index (if (pair? origin) (car origin) origin) source-path))
            (define name (and (path? path) (hash-ref path-ids (simplify-path path #f) #f)))
            (unless name (error 'expansion-artifact "re-export has no published interface: ~a" public))
            (define binding (if (pair? origin) (caddr origin) public))
            (define exports (if (hash-has-key? catalog name)
                                (expansion-runtime-exports (cdr (hash-ref catalog name)))
                                (hash-ref (cdr (hash-ref runtime-catalog name)) 'exports)))
            (define mapping (and (hash-has-key? catalog name)
                                 (assoc binding (hash-ref (cdr (hash-ref catalog name)) 'binding-map))))
            (define target (assoc (if mapping (cdr mapping) binding) exports))
            (unless target (error 'expansion-artifact "missing re-export binding: ~a from ~a" binding name))
            (cons public (cdr target))]))
       (define public (map export-row rows))
       ;; Racket CS's indirect-export reflection needs machine code, while the
       ;; directory we publish remains machine-independent. Recompilation does
       ;; not expand or execute macros. No bytecode slot number becomes an ABI.
       (define indirect
         (parameterize ([current-namespace namespace] [current-module-name-resolver resolver]
                        [current-compile-target-machine (system-type 'target-machine)]
                        [current-directory (path-only source-path)]
                        [current-load-relative-directory (path-only source-path)])
           (module-compiled-indirect-exports (compiled-expression-recompile compiled))))
       ;; Indirect-export reflection can name the public binding's internal
       ;; name when a public alias also names a private definition. Keep the
       ;; actual phase-0 linklet export declarations as binding evidence too;
       ;; matching source-level export spellings alone loses that distinction.
       (define runtime-bindings
         (remove-duplicates
          (append (cdr (or (assoc 0 indirect) '(0)))
                  (map (lambda (binding) (if (pair? binding) (cadr binding) binding))
                       (webify-module-report-phase0-exports raw)))))
       (define hidden
         (for/list ([binding (in-list runtime-bindings)]
                    #:unless (hash-has-key? own-names binding))
           ;; Use a separate cell namespace. Source bindings can be private
           ;; even when their name is also another binding's public alias.
           (define canonical
             (for/first ([suffix (in-naturals)]
                         #:do [(define candidate (string->symbol (format "webracket-private:~a:~a" binding suffix)))]
                         #:unless (member candidate (hash-values own-names)))
               candidate))
           (hash-set! own-names binding canonical)
           (list canonical id canonical)))
       (define normalized (normalize-module-report-exports raw own-names))
       (define-values (localized _) (localize-module-report normalized source-path
                                      (lambda (path) (hash-ref path-ids (simplify-path path #f)))
                                      #:known-paths path-ids #:collection-interfaces aliases))
       (define result (module-report-with-metadata localized 'opaque-interface (append public hidden)))
       ;; host-inputs : -> list?
       ;;   Track installed support transitively, including bytecode and macros.
       (define (host-inputs)
         (define seen (make-hash))
         (define files (make-hash))
         ;; visit : any/c -> void?
         ;;   Stop at artifact identities and traverse only installed host support.
         (define (visit path)
           (unless (hash-has-key? seen path)
             (hash-set! seen path #t)
             (when (and (path? path) (not (hash-has-key? path-ids (simplify-path path #f))))
               (for ([file (in-list (list path (get-compilation-bytecode-file path)))])
                 (hash-set! files (path->string file) (and (file-exists? file) (artifact-file-digest file))))
               (when (module-declared? path #f)
                 (for* ([entry (in-list (module->imports path))] [mpi (in-list (cdr entry))])
                   (visit (resolve-module-path-index mpi path)))))))
         (parameterize ([current-namespace namespace])
           (for* ([entry (in-list (module-compiled-imports compiled))] [mpi (in-list (cdr entry))])
             (visit (resolve-index mpi source-path))))
         (sort (hash->list files) string<? #:key car))
       (define host-files (for/list ([item (in-list (host-inputs))]) (list (car item) (cdr item))))
       ;; Persist the original directory, never a decompiled/reconstructed copy.
       (parameterize ([current-write-relative-directory (path-only source-path)])
         (call-with-output-file binary (lambda (out) (write compiled out)) #:exists 'replace))
       (define entries
         (for/list ([entry (in-list (webify-module-report-bundle-entries localized))]
                    #:when (webify-module-bundle-entry-datum entry))
           (list (webify-module-bundle-entry-key entry) (webify-module-bundle-entry-datum entry))))
       (define expansion-entries (filter (lambda (entry) (not (equal? (car entry) 0))) entries))
       ;; Preserve phases/origins in the native directory; expose readable names
       ;; for tooling without serializing opaque module-path-index objects.
       ;; export-summary : list? -> list?
       ;;   List exported names and their defining names at each phase.
       (define (export-summary exports)
         (for/list ([entry (in-list exports)])
           (list (car entry)
                 (for/list ([row (in-list (cdr entry))])
                   (list (car row) (caddr row)
                         (for/list ([origin (in-list (cadr row))])
                           (define path (resolve-index (if (pair? origin) (car origin) origin) source-path))
                           (define owner (or (and (path? path) (hash-ref path-ids (simplify-path path #f) #f))
                                             (list 'host (format "~s" path))))
                           (if (pair? origin)
                               (list owner (cadr origin) (caddr origin) (cadddr origin))
                               (list owner (car entry) (car row) (car entry)))))))))
       (define d
         (hasheq 'format 'webracket-expansion-artifact 'version 1 'id id 'host (expansion-host-identity)
                 'directory (path->string (file-name-from-path binary)) 'directory-hash (artifact-file-digest binary)
                 'runtime-exports public 'hidden-exports hidden
                 'binding-map (sort (hash->list own-names) symbol<? #:key car)
                 'value-exports (export-summary value-exports) 'syntax-exports (export-summary syntax-exports)
                 'module-paths (sort (for/list ([(alias path) (in-hash aliases)] #:when (equal? path source-path)) alias) symbol<?)
                 'requires requires 'dependency-key dep-key 'host-inputs host-files 'source-key source-key
                 'expansion-hash (artifact-digest (list expansion-entries public hidden dep-key host-files))
                 'own-implementation-hash (artifact-digest (list entries host-files))
                 'implementation-hash (artifact-digest (list (artifact-digest (list entries host-files))
                                                            (dependency-key requires #t)))))
       (define complete (hash-set d 'manifest-hash (artifact-digest d)))
       (call-with-output-file cache (lambda (out) (write (provider-report->cache-datum result) out)) #:exists 'replace)
       (call-with-output-file interface (lambda (out) (write complete out) (newline out)) #:exists 'replace)
       (values result complete)]))
  (values report descriptor
          (hasheq 'expansionInterface (path->string interface)
                  'expansionMilliseconds (- (current-inexact-milliseconds) started)
                  'expansions (if cached 0 1) 'expansionCacheHit (and cached #t)
                  'expansionOutput (get-output-string expansion-output)
                  'expansionBytes (file-size binary) 'expansionInterfaceBytes (file-size interface)
                  'expansionHash (hash-ref descriptor 'expansion-hash))))
