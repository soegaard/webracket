#lang racket

;; Experimental root-driven builds. The published index contains artifacts only;
;; source ownership and incremental records remain private to the build directory.
(provide build-module-graph read-build-index)
(require json racket/runtime-path racket/serialize syntax/modresolve
         "cli-lib.rkt" "compile-module.rkt" "expansion-artifact.rkt"
         "module-artifact.rkt" "link-modules.rkt"
         (only-in "driver.rkt" cache-datum->provider-report provider-report->cache-datum
                  module-path-compile-stub-name webracket/base-provider-substitute webracket/base-provider-substitution-pairs
                  collection-paths-fingerprint)
         "webify/module-extractor.rkt"
         "webify/module-protocol.rkt")


;; canonical-path : path-string? -> path?
;;   Normalize lexical paths without consulting unavailable dependency sources.
(define (canonical-path path) (simplify-path (path->complete-path path) #f))

;; atomic-datum! : path? any/c -> void?
;;   Preserve unchanged metadata and replace complete files atomically.
(define (atomic-datum! path value)
  (define bytes (string->bytes/utf-8 (format "~s\n" value)))
  (unless (and (file-exists? path) (equal? (file->bytes path) bytes))
    (make-directory* (path-only path))
    (define temporary (make-temporary-file ".metadata-~a" #f (path-only path)))
    (display-to-file bytes temporary #:exists 'replace)
    (rename-file-or-directory temporary path #t)))

;; copy-preserving! : path? path? -> void?
;;   Copy immutable artifacts while retaining timestamps for reused Wasm.
(define (copy-preserving! from to)
  (unless (equal? (canonical-path from) (canonical-path to))
    (make-directory* (path-only to))
    (unless (and (file-exists? to) (equal? (artifact-file-digest from) (artifact-file-digest to)))
      (copy-file from to #t)
      (file-or-directory-modify-seconds to (file-or-directory-modify-seconds from)))))

;; read-build-index : path-string? -> hash?
;;   Resolve portable artifact locations, never producer source directories.
(define (read-build-index filename)
  (define path (canonical-path filename))
  (define d (call-with-input-file path read))
  (unless (and (hash? d) (eq? (hash-ref d 'format #f) 'webracket-build-index)
               (equal? (hash-ref d 'version #f) 1))
    (error 'build-modules "unsupported artifact index: ~a" path))
  ;; resolve : string? -> path?
  ;;   Index paths are relative to their package and survive relocation.
  (define (resolve value)
    (unless (and (string? value) (relative-path? value)
                 (not (member 'up (explode-path value))))
      (error 'build-modules "artifact index path must remain inside its package: ~s" value))
    (canonical-path (build-path (path-only path) value)))
  (hash-set* d 'core (resolve (hash-ref d 'core))
             'modules (for/hasheq ([(id entry) (in-hash (hash-ref d 'modules))])
                        (check-module-id! id)
                        (values id (for/hasheq ([(key file) (in-hash entry)])
                                     (unless (memq key '(runtime expansion))
                                       (error 'build-modules "unknown index artifact kind: ~a" key))
                                     (values key (resolve file)))))))

;; build-module-graph : config? -> hash?
;;   Build reachable owned modules and link compatible published artifacts.
(define (build-module-graph cfg #:project-root [project-root #f] #:prefix [prefix ""]
                            #:indexes [index-files '()] #:collections [collections (hasheq)]
                            #:aliases [configured-aliases (hasheq)] #:compile-only? [compile-only? #f]) ; Defaults: source directory, no prefix/catalog overrides, compile and link.
  (parameterize ([current-module-interface-cache (make-hash)]
                 [current-artifact-core-abi-checks (make-hasheq)])
    (build-module-graph/session cfg project-root prefix index-files collections configured-aliases compile-only?)))

;; build-module-graph/session : config? any/c string? list? hash? hash? boolean? -> hash?
;;   Coordinate one build with validated declarations and immutable generations.
(define (build-module-graph/session cfg project-root prefix index-files collections configured-aliases compile-only?)
  (define started (current-inexact-milliseconds))
  (define root-source (canonical-path (webracket-compile-config-source-filename cfg)))
  (define project (canonical-path (or project-root (path-only root-source))))
  (define destination (canonical-path (webracket-compile-config-dest-dir cfg)))
  (define cache (build-path destination ".build-cache"))
  (make-directory* cache)
  (define state-file (build-path cache "state.rktd"))
  (define previous
    (with-handlers ([exn:fail? (lambda (_) (hasheq))])
      (define s (deserialize (call-with-input-file state-file read)))
      (if (equal? (hash-ref s 'version #f) 1) s (hasheq))))
  (define old-modules (hash-ref previous 'modules (hasheq)))
  (define events '())
  (define expansion-time 0)
  (define records (make-hasheq))
  (define expansions (make-hasheq))
  (define runtimes (make-hasheq))
  (define active '())
  (define host-resolver (current-module-name-resolver))
  (define target (if (webracket-compile-config-browser cfg) 'browser 'node))
  (define snapshots (make-hash))
  ;; digest : path? -> (or/c string? #f)
  ;;   Read an input's content once, independently of filesystem timestamps.
  (define (digest path)
    (hash-ref! snapshots (path->string (canonical-path path))
               (lambda () (and (file-exists? path) (artifact-file-digest path)))))
  ;; event! : symbol? symbol? hash? -> void?
  ;;   Count actual work and retain the reason a stage ran or was reused.
  (define (event! stage id fields)
    (set! events (cons (hash-set* fields 'stage (symbol->string stage) 'module (symbol->string id)) events)))
  ;; stage-directory : symbol? symbol? -> path?
  ;;   Never overwrite a previously successful artifact generation.
  (define (stage-directory stage id)
    (make-temporary-file (format "~a-~a-~~a" stage (last (string-split (symbol->string id) "/"))) 'directory cache))
  ;; stage-config : path? [path?] -> config?
  ;;   All jobs share semantic options and caches, with separate outputs.
  (define (stage-config directory [source root-source]) ; Default: root source, ignored by core/protocol stages.
    (struct-copy webracket-compile-config cfg
      [source-filename (path->string source)] [dest-dir (path->string directory)]
      [provider-cache-dir (path->string (build-path cache "host-cache"))]
      [runtime-provider-cache-dir (path->string (build-path cache "runtime-cache"))]))
  (define roots
    (sort (cons (cons prefix project)
                (for/list ([(name path) (in-hash collections)])
                  (cons (symbol->string name) (canonical-path path))))
          > #:key (lambda (row) (string-length (path->string (cdr row))))))
  ;; identify : path? -> (or/c symbol? #f)
  ;;   Assign identities only within explicitly owned source roots.
  (define (identify path)
    (for/first ([root (in-list roots)]
                #:do [(define relative (find-relative-path (cdr root) (canonical-path path)))]
                #:when (and (relative-path? relative) (not (member 'up (explode-path relative)))
                            (equal? (path-get-extension relative) #".rkt")))
      (string->symbol (string-append (if (equal? (car root) "") "" (string-append (car root) "/"))
                                     (path->string (path-replace-extension relative #""))))))
  (define root-id (identify root-source))
  (unless root-id (error 'build-modules "root source is outside the configured source roots"))
  (check-module-id! root-id)
  (define published (make-hasheq))
  (define aliases (hash-copy configured-aliases))
  (define input-cores '())
  ;; alias! : symbol? symbol? -> void?
  ;;   Reject ambiguous collection identities before expansion.
  (define (alias! name id)
    (when (and (hash-has-key? aliases name) (not (eq? (hash-ref aliases name) id)))
      (error 'build-modules "conflicting collection alias: ~a" name))
    (hash-set! aliases name id))
  (for ([file (in-list index-files)])
    (define index (read-build-index file))
    (set! input-cores (cons (hash-ref index 'core) input-cores))
    (for ([(id entry) (in-hash (hash-ref index 'modules))])
      (define runtime (and (hash-ref entry 'runtime #f) (read-module-interface (hash-ref entry 'runtime))))
      (define expansion (and (hash-ref entry 'expansion #f) (read-expansion-interface (hash-ref entry 'expansion))))
      (for ([d (in-list (filter values (list runtime expansion)))])
        (unless (eq? id (hash-ref d 'id)) (error 'build-modules "index identity mismatch: ~a" id))
        (for ([alias (in-list (hash-ref d 'module-paths '()))]) (alias! alias id)))
      (define value (hash-set* entry 'runtime-data runtime 'expansion-data expansion))
      (when (and (hash-has-key? published id)
                 (not (equal? (list runtime expansion)
                              (list (hash-ref (hash-ref published id) 'runtime-data)
                                    (hash-ref (hash-ref published id) 'expansion-data)))))
        (error 'build-modules "conflicting published module identity: ~a" id))
      (hash-set! published id value)
      (alias! id id)))
  (when (hash-has-key? published root-id)
    (error 'build-modules "root identity is owned by a published package: ~a" root-id))
  ;; source-for : symbol? -> (or/c path? #f)
  ;;   Published ownership wins even if producer files happen to be present.
  (define (source-for id)
    (and (not (hash-has-key? published id))
         (for/first ([root (in-list roots)]
                     #:do [(define text (symbol->string id))
                           (define start (if (equal? (car root) "") "" (string-append (car root) "/")))]
                     #:when (string-prefix? text start)
                     #:do [(define path (build-path (cdr root) (string-append (substring text (string-length start)) ".rkt")))]
                     #:when (file-exists? path))
           (canonical-path path))))
  (define logical-root (build-path (find-system-path 'temp-dir) "webracket-build-identities"))
  ;; resolve-request : any/c symbol? -> (or/c symbol? #f)
  ;;   Resolve catalog imports before looking for an owned source file.
  (define (resolve-request spec owner)
    (define old-resolution
      (and (hash-has-key? published owner)
           (for/first ([row (in-list (hash-ref (or (hash-ref (hash-ref published owner) 'expansion-data) (hasheq)) 'resolutions '()))]
                       #:when (equal? (car row) spec))
             (cadr row))))
    (define file-spec (cond [(string? spec) spec]
                           [(and (pair? spec) (eq? (car spec) 'file)) (cadr spec)] [else #f]))
    (define name (module-path-compile-stub-name spec))
    (define routed (and (symbol? name) (webracket/base-provider-substitute name)))
    (cond
      [old-resolution old-resolution]
      [file-spec
       (define virtual
         (canonical-path (if (absolute-path? file-spec) file-spec
                             (build-path logical-root (or (path-only (format "~a.rkt" owner)) 'same) file-spec))))
       (define relative (find-relative-path logical-root virtual))
       (define logical
         (and (relative-path? relative) (not (member 'up (explode-path relative)))
              (string->symbol (path->string (path-replace-extension relative #"")))))
       (cond [(and logical (or (hash-has-key? published logical) (source-for logical))) logical]
             [else
              (define owner-source (source-for owner))
              (define actual (and owner-source (canonical-path (build-path (path-only owner-source) file-spec))))
              (define id (and actual (identify actual)))
              (unless (and id (source-for id))
                (error 'build-modules "dependency has no published artifact or owned source: ~a requires ~s" owner spec))
              id])]
      [(and (symbol? name) (hash-has-key? aliases name)) (hash-ref aliases name)]
      [(memq name '(racket racket/base webracket/base webracket/full)) #f]
      [(and routed (or (hash-has-key? published routed) (source-for routed))) routed]
      [else #f]))
  (define compiler-key (call-with-artifact-config cfg (lambda () (compiler-identity cfg #:independent? #t))))
  (define environment (artifact-digest (list compiler-key (expansion-host-identity) target (collection-paths-fingerprint))))
  (define sdk-key (artifact-digest (list 'sdk compiler-key target)))
  (define protocol-key (artifact-digest (list sdk-key webify-module-protocol-linklet)))
  (define core-path #f)
  (define protocol-path #f)
  ;; sdk! : -> void?
  ;;   Prepare each SDK component once, or adopt supplied compatible interfaces.
  (define (sdk!)
    (define old-core (hash-ref previous 'core #f))
    (set! core-path
          (cond [(pair? input-cores) (car input-cores)]
                [(and (equal? sdk-key (hash-ref previous 'sdk-key #f)) old-core
                      (with-handlers ([exn:fail? (lambda (_) #f)])
                        (check-artifact-binary! old-core (read-module-interface old-core)))) old-core]
                [else
                 (define directory (stage-directory 'core 'core))
                 (define core-cfg (struct-copy webracket-compile-config (stage-config directory)
                                   [runtime-provider-cache-dir (path->string (build-path directory "runtime-cache"))]))
                 (define result (prepare-module-core core-cfg))
                 (event! 'core 'core (hash-set result 'reason "SDK inputs changed"))
                 (string->path (hash-ref result 'interface))]))
    (define core (read-module-interface core-path))
    (unless (and (eq? (hash-ref core 'kind) 'core) (eq? (hash-ref core 'target) target))
      (error 'build-modules "core target/interface mismatch"))
    (for ([other (in-list input-cores)])
      (unless (equal? (hash-ref core 'runtime-abi) (hash-ref (read-module-interface other) 'runtime-abi))
        (error 'build-modules "published core ABI mismatch")))
    (define supplied (hash-ref published webify-module-protocol-name #f))
    (define old-protocol (hash-ref previous 'protocol #f))
    (set! protocol-path
          (cond [supplied (hash-ref supplied 'runtime)]
                [(and (equal? protocol-key (hash-ref previous 'protocol-key #f)) old-protocol
                      (with-handlers ([exn:fail? (lambda (_) #f)])
                        (check-artifact-binary! old-protocol (read-module-interface old-protocol)))) old-protocol]
                [else
                 (define result (compile-module-protocol (stage-config (stage-directory 'protocol 'module-protocol)) core-path))
                 (event! 'protocol 'module-protocol result)
                 (string->path (hash-ref result 'interface))]))
    (hash-set! runtimes webify-module-protocol-name protocol-path))
  ;; with-task : symbol? symbol? (-> any/c) -> any/c
  ;;   Detect stage cycles and preserve a readable dependency chain on failure.
  (define (with-task stage id thunk)
    (define task (list stage id))
    (when (member task active) (error 'build-modules "dependency cycle: ~s" (reverse (cons task active))))
    (dynamic-wind (lambda () (set! active (cons task active)))
                  (lambda ()
                    (with-handlers ([exn:fail? (lambda (e) (error 'build-modules "~a\n  dependency chain: ~s" (exn-message e) (reverse active)))]) (thunk)))
                  (lambda () (set! active (cdr active)))))
  ;; exp-path : symbol? -> path?
  ;;   Locate a completed expansion generation.
  (define (exp-path id) (hash-ref (hash-ref expansions id) 'path))
  ;; exp-data : symbol? -> hash?
  ;;   Read the completed generation's declaration.
  (define (exp-data id) (hash-ref (hash-ref expansions id) 'data))
  (define implementation-keys (make-hasheq))
  ;; implementation-key : symbol? [list?] -> string?
  ;;   Include transitive executable inputs when a dependency is phase-shifted.
  (define (implementation-key id [seen '()]) ; Default: empty traversal.
    (when (memq id seen) (error 'build-modules "expansion dependency cycle: ~a" id))
    (hash-ref! implementation-keys id
      (lambda ()
        (define d (exp-data id))
        (artifact-digest (list (hash-ref d 'own-implementation-hash)
                               (for/list ([row (in-list (hash-ref d 'requires))])
                                 (list (car row) (cadr row) (implementation-key (cadr row) (cons id seen)))))))))
  ;; dependency-key : list? -> list?
  ;;   Match the expansion artifact's phase-sensitive input contract.
  (define (dependency-key requires)
    (for/list ([row (in-list requires)])
      (define id (cadr row))
      (list (car row) id (if (equal? (car row) 0) (hash-ref (exp-data id) 'expansion-hash) (implementation-key id)))))
  ;; ensure-expansion! : symbol? -> void?
  ;;   Satisfy resolver requests without replaying the suspended expansion.
  (define (ensure-expansion! id)
    (unless (hash-has-key? expansions id)
      (with-task 'expansion id
        (lambda ()
          (define external (hash-ref published id #f))
          (cond
            [external
             (define d (hash-ref external 'expansion-data))
             (unless d (error 'build-modules "published module has no expansion artifact: ~a" id))
             (for ([row (in-list (hash-ref d 'requires))]) (ensure-expansion! (cadr row)))
             (unless (equal? (dependency-key (hash-ref d 'requires)) (hash-ref d 'dependency-key))
               (error 'build-modules "stale published expansion; rebuild package containing ~a" id))
             (for ([entry (in-list (hash-ref d 'host-inputs))])
               (unless (equal? (digest (car entry)) (cadr entry))
                 (error 'build-modules "published host expansion inputs changed: ~a" id)))
             (define path (hash-ref external 'expansion))
             (unless (equal? (artifact-file-digest (expansion-binary-path path d)) (hash-ref d 'directory-hash))
               (error 'build-modules "expansion directory digest mismatch: ~a" id))
             (define runtime (hash-ref external 'runtime-data))
             (when (and runtime (not (equal? (hash-ref runtime 'expansion-manifest-hash #f) (hash-ref d 'manifest-hash))))
               (error 'build-modules "runtime/expansion generation mismatch: ~a" id))
             (hash-set! expansions id (hasheq 'path path 'data d 'external? #t))]
            [else
             (define source (source-for id))
             (unless source (error 'build-modules "missing owned source or published artifact: ~a" id))
             (define own-aliases
               (for/fold ([names
                           (for/fold ([names (hasheq id source)])
                                     ([pair (in-list webracket/base-provider-substitution-pairs)]
                                      #:when (and (webracket-compile-config-provider-substitutions? cfg) (eq? (cdr pair) id)))
                             (hash-set names (car pair) source))])
                         ([(name target) (in-hash aliases)] #:when (eq? target id))
                 (hash-set names name source)))
             (define source-key (list environment (path->string source) (digest source) (sort (hash-keys own-aliases) symbol<?)))
             (define old (hash-ref old-modules id #f))
             (define cached
               (and old (equal? source-key (hash-ref old 'source-key))
                    (with-handlers ([exn:fail? (lambda (_) #f)])
                      (define d (read-expansion-interface (hash-ref old 'expansion)))
                      (and (for/and ([r (in-list (hash-ref d 'resolutions '()))])
                             (equal? (resolve-request (car r) id) (cadr r)))
                           (begin (for ([row (in-list (hash-ref d 'requires))]) (ensure-expansion! (cadr row))) #t)
                           (equal? (dependency-key (hash-ref d 'requires)) (hash-ref d 'dependency-key))
                           (for/and ([entry (in-list (hash-ref d 'host-inputs))]) (equal? (digest (car entry)) (cadr entry)))
                           (equal? (artifact-file-digest (expansion-binary-path (hash-ref old 'expansion) d)) (hash-ref d 'directory-hash))
                           (equal? (artifact-file-digest (hash-ref old 'report)) (hash-ref old 'report-hash))
                           d))))
             (define record
               (cond
                 [cached
                  (define current-impl
                    (artifact-digest (list (hash-ref cached 'own-implementation-hash)
                                           (for/list ([row (in-list (hash-ref cached 'requires))])
                                             (list (car row) (cadr row) (implementation-key (cadr row)))))))
                  (cond
                    [(equal? current-impl (hash-ref cached 'implementation-hash)) old]
                    [else
                     (define directory (clone-generation old 'refresh id))
                     (define path (build-path directory (file-name-from-path (hash-ref old 'expansion))))
                     (define d (hash-set (hash-remove cached 'manifest-hash) 'implementation-hash current-impl))
                     (atomic-datum! path (hash-set d 'manifest-hash (artifact-digest d)))
                     (event! 'refresh id (hasheq 'reason "transitive implementation changed"))
                     (relocate-record old directory)])]
                 [else
                  (define directory (if old (clone-generation old 'expand id) (stage-directory 'expand id)))
                  (define resolutions '())
                  (define start (current-inexact-milliseconds))
                  (define nested-start expansion-time)
                  (define-values (report descriptor result)
                    (parameterize ([current-module-name-resolver host-resolver]
                                   [current-compile-target-machine (system-type 'target-machine)])
                      (call-with-artifact-config cfg
                        (lambda ()
                          (compile-expansion-artifact source id directory '() (hasheq) own-aliases
                            #:cache? #f #:discover
                            (lambda (spec owner)
                              (define dependency (resolve-request spec owner))
                              (and dependency
                                   (begin
                                     (when (eq? owner id) (set! resolutions (cons (list spec dependency) resolutions)))
                                     (ensure-expansion! dependency)
                                     (list dependency (expansion-closure dependency))))))))))
                  (define d (hash-set (hash-remove descriptor 'manifest-hash) 'resolutions (remove-duplicates (reverse resolutions))))
                  (define path (string->path (hash-ref result 'expansionInterface)))
                  (atomic-datum! path (hash-set d 'manifest-hash (artifact-digest d)))
                  (define report-file (build-path directory "report.rktd"))
                  (atomic-datum! report-file (provider-report->cache-datum report))
                  (define elapsed (- (current-inexact-milliseconds) start (- expansion-time nested-start)))
                  (set! expansion-time (+ expansion-time elapsed))
                  (event! 'expand id (hash-set* result 'milliseconds elapsed
                                               'reason (if old "expansion inputs changed" "new module")))
                  (hasheq 'source-key source-key 'expansion path 'report report-file 'report-hash (artifact-file-digest report-file)
                          'runtime (and old (let ([p (hash-ref old 'runtime #f)]) (and p (build-path directory (file-name-from-path p))))))]))
             (define d (read-expansion-interface (hash-ref record 'expansion)))
             (hash-set! records id record)
             (hash-set! expansions id (hasheq 'path (hash-ref record 'expansion) 'data d 'external? #f))])))))
  ;; clone-generation : hash? symbol? symbol? -> path?
  ;;   Retain reusable artifact bytes in a new private staging generation.
  (define (clone-generation record stage id)
    (define directory (stage-directory stage id))
    (for ([file (in-list (directory-list (path-only (hash-ref record 'expansion)) #:build? #t))] #:when (file-exists? file))
      (copy-preserving! file (build-path directory (file-name-from-path file))))
    directory)
  ;; relocate-record : hash? path? -> hash?
  ;;   Point a private record at its staged copies.
  (define (relocate-record record directory)
    (for/fold ([r record]) ([field '(expansion report runtime)] #:when (hash-ref record field #f))
      (hash-set r field (build-path directory (file-name-from-path (hash-ref record field))))))
  ;; expansion-closure : symbol? -> (listof path?)
  ;;   Return only the requested declaration's transitive expansion catalog.
  (define (expansion-closure id)
    (define seen (make-hasheq))
    ;; visit : symbol? -> void?
    ;;   Include a shared dependency once, even in a diamond.
    (define (visit name)
      (unless (hash-has-key? seen name)
        (hash-set! seen name #t)
        (for ([row (in-list (hash-ref (exp-data name) 'requires))]) (visit (cadr row)))))
    (visit id)
    (map exp-path (sort (hash-keys seen) symbol<?)))
  (define declarations (make-hasheq))
  ;; declaration! : symbol? -> path?
  ;;   Make private runtime declarations; incomplete artifacts are never published.
  (define (declaration! id)
    (hash-ref! declarations id
      (lambda ()
        (define e (hash-ref published id #f))
        (cond [(and e (hash-ref e 'runtime #f)) (hash-ref e 'runtime)]
              [else
               (define d (exp-data id))
               (define directory (stage-directory 'declaration id))
               (define expansion (exp-path id))
               (copy-preserving! expansion (build-path directory (file-name-from-path expansion)))
               (copy-preserving! (expansion-binary-path expansion d) (build-path directory (hash-ref d 'directory)))
               (define path (build-path directory "declaration.wri"))
               (write-module-interface! path
                 (hasheq 'version 2 'kind 'module 'id id 'target target
                         'runtime-abi (hash-ref (read-module-interface core-path) 'runtime-abi)
                         'module-paths (hash-ref d 'module-paths) 'exports (expansion-runtime-exports d)
                         'public-exports (hash-ref d 'runtime-exports) 'hidden-exports (hash-ref d 'hidden-exports)
                         'binding-map (hash-ref d 'binding-map) 'expansion (path->string (file-name-from-path expansion))
                         'expansion-manifest-hash (hash-ref d 'manifest-hash) 'wasm "pending.wasm"))
               path]))))
  ;; ensure-runtime! : symbol? -> void?
  ;;   Demand Wasm only from the actual runtime initialization/import graph.
  (define (ensure-runtime! id)
    (unless (hash-has-key? runtimes id)
      (with-task 'runtime id
        (lambda ()
          (define external (hash-ref published id #f))
          (cond
            [external
             (define path (hash-ref external 'runtime #f))
             (unless path (error 'build-modules "published module has no Wasm artifact: ~a" id))
             (define d (read-module-interface path))
             (for-each ensure-runtime! (hash-ref d 'initializations))
             (hash-set! runtimes id path)]
            [else
             (ensure-expansion! id)
             (define record (hash-ref records id))
             (define d (exp-data id))
             (define old (hash-ref old-modules id #f))
             (define path (hash-ref record 'runtime #f))
             (define reused
               (and path old (equal? (hash-ref old 'compiler-key #f) compiler-key)
                    (equal? (hash-ref old 'runtime-directory-hash #f) (hash-ref d 'directory-hash))
                    (with-handlers ([exn:fail? (lambda (_) #f)])
                      (define prior (read-module-interface path))
                      (for-each ensure-runtime! (hash-ref prior 'initializations))
                      (and (for/and ([row (in-list (hash-ref prior 'requirements))])
                             (equal? (cadr row) (hash-ref (read-module-interface (hash-ref runtimes (car row))) 'interface-hash)))
                           (check-artifact-binary! path prior) prior))))
             (cond
               [reused
                (unless (equal? (hash-ref reused 'expansion-manifest-hash) (hash-ref d 'manifest-hash))
                  (when (equal? (hash-ref record 'expansion) (hash-ref old 'expansion))
                    (define dir (clone-generation record 'runtime-refresh id))
                    (set! record (relocate-record record dir))
                    (set! path (hash-ref record 'runtime))
                    (hash-set! expansions id (hasheq 'path (hash-ref record 'expansion) 'data d 'external? #f)))
                  (write-module-interface! path (hash-set reused 'expansion-manifest-hash (hash-ref d 'manifest-hash))))
                (event! 'reuse-runtime id (hasheq 'compilations 0 'assemblies 0))]
               [else
                (when (and old (equal? (hash-ref record 'expansion) (hash-ref old 'expansion)))
                  (define dir (clone-generation record 'compile id))
                  (set! record (relocate-record record dir))
                  (hash-set! expansions id (hasheq 'path (hash-ref record 'expansion) 'data d 'external? #f)))
                (define report (cache-datum->provider-report (call-with-input-file (hash-ref record 'report) read)))
                (define deps
                  (for/list ([path (in-list (expansion-closure id))]
                             #:do [(define name (hash-ref (read-expansion-interface path) 'id))]
                             #:unless (eq? id name)) name))
                (define inputs (cons protocol-path (map declaration! deps)))
                (define result
                  (compile-module-artifact (stage-config (path-only (hash-ref record 'expansion)) (source-for id))
                    id core-path inputs #:expansion? #t #:module-paths (hash-ref d 'module-paths)
                    #:prepared (list report d
                                     (hasheq 'expansionInterface (path->string (hash-ref record 'expansion))
                                             'expansionMilliseconds 0 'expansions 0))
                    #:runtime-dependencies (lambda (names) (for-each ensure-runtime! names))))
                (set! path (string->path (hash-ref result 'interface)))
                (event! 'compile id result)])
             (set! record (hash-set* record 'runtime path 'compiler-key compiler-key 'runtime-directory-hash (hash-ref d 'directory-hash)))
             (hash-set! records id record)
             (hash-set! runtimes id path)])))))
  ;; publish! : -> path?
  ;;   Package complete artifact sets under content identities, with a relative index.
  (define (publish!)
    (define output (build-path destination "artifact-index.rktd"))
    (define objects (build-path destination "artifacts"))
    ;; relative : path? -> string?
    ;;   Keep published references independent of the producer location.
    (define (relative path) (path->string (find-relative-path destination path)))
    ;; copy-interface : path? boolean? -> path?
    ;;   Copy a complete artifact association under its content identity.
    (define (copy-interface path expansion?)
      (define d (if expansion? (read-expansion-interface path) (read-module-interface path)))
      (define key (artifact-digest d))
      (define directory (build-path objects key))
      (define target (build-path directory (file-name-from-path path)))
      (copy-preserving! path target)
      (copy-preserving! (if expansion? (expansion-binary-path path d) (artifact-binary-path path d))
                        (build-path directory (hash-ref d (if expansion? 'directory 'wasm))))
      (when (and (not expansion?) (hash-ref d 'expansion #f))
        (define e-path (artifact-binary-path path d 'expansion))
        (define e (read-expansion-interface e-path))
        (copy-preserving! e-path (build-path directory (file-name-from-path e-path)))
        (copy-preserving! (expansion-binary-path e-path e) (build-path directory (hash-ref e 'directory))))
      target)
    (define core (copy-interface core-path #f))
    (define modules
      (for/hasheq ([id (in-list (remove-duplicates (append (hash-keys expansions) (hash-keys runtimes))))])
        (define r (hash-ref runtimes id #f))
        (define e (hash-ref expansions id #f))
        (define entry
          (cond [r
                 (define path (copy-interface r #f))
                 (define d (read-module-interface path))
                 (if e (hasheq 'runtime (relative path) 'expansion (relative (artifact-binary-path path d 'expansion)))
                     (hasheq 'runtime (relative path)))]
                [else (hasheq 'expansion (relative (copy-interface (hash-ref e 'path) #t)))]))
        (values id entry)))
    (atomic-datum! output (hasheq 'format 'webracket-build-index 'version 1 'core (relative core) 'modules modules))
    output)
  (define link-result #f)
  (define link-key #f)
  (define index-path #f)
  (parameterize ([current-artifact-compiler-key compiler-key]
                 [current-expansion-host-digests snapshots])
    (call-with-artifact-config cfg
      (lambda ()
        (sdk!)
        (ensure-expansion! root-id)
        (ensure-runtime! root-id)
        (unless compile-only?
          ;; Validate every runtime input before accepting a link cache hit.
          (for ([path (in-list (cons core-path (hash-values runtimes)))])
            (check-artifact-binary! path (read-module-interface path)))
          (set! link-key
                (artifact-digest (list compiler-key root-id
                                       (for/list ([id (in-list (sort (hash-keys runtimes) symbol<?))])
                                         (define d (read-module-interface (hash-ref runtimes id)))
                                         (list id (hash-ref d 'wasm-hash) (hash-ref d 'interface-hash)
                                               (hash-ref d 'requirements) (hash-ref d 'initializations)))
                                       (hash-ref (read-module-interface core-path) 'wasm-hash))))
          (define old-link (hash-ref previous 'link #f))
          (define hit
            (and old-link (equal? link-key (hash-ref previous 'link-key #f))
                 (for/and ([row (in-list (hash-ref previous 'link-files '()))])
                   (and (file-exists? (car row)) (equal? (artifact-file-digest (car row)) (cadr row))))))
          (cond
            [hit (set! link-result old-link) (event! 'reuse-link root-id (hasheq 'milliseconds 0))]
            [else
             (set! link-result (link-module-artifacts root-id core-path (map (lambda (id) (hash-ref runtimes id)) (sort (hash-keys runtimes) symbol<?)) (stage-directory 'link root-id)))
             (event! 'link root-id link-result)])
          (void)))))
  ;; Input changes during a build must not publish a cache record for mixed inputs.
  (for ([(file hash) (in-hash snapshots)])
    (unless (equal? hash (and (file-exists? file) (artifact-file-digest file)))
      (error 'build-modules "input changed during build; retry: ~a" file)))
  (for ([(path item) (in-hash (current-module-interface-cache))])
    (unless (equal? (car item) (artifact-file-digest path))
      (error 'build-modules "interface changed during build; retry: ~a" path)))
  (unless compile-only? (set! index-path (publish!)))
  (define link-files
    (if link-result
        (for/list ([file (in-list (directory-list (path-only (hash-ref link-result 'host)) #:build? #t))] #:when (file-exists? file))
          (list file (artifact-file-digest file))) '()))
  (atomic-datum! state-file (serialize (hasheq 'version 1 'sdk-key sdk-key 'protocol-key protocol-key 'core core-path 'protocol protocol-path
                                   'modules (for/hasheq ([(id r) (in-hash records)]) (values id r))
                                   'link-key link-key 'link link-result 'link-files link-files)))
  (define ordered (reverse events))
  ;; sum : string? symbol? -> real?
  ;;   Sum exclusive stage counters and timings.
  (define (sum stage field)
    (for/sum ([e (in-list ordered)] #:when (equal? (hash-ref e 'stage) stage)) (hash-ref e field 0)))
  (define elapsed (- (current-inexact-milliseconds) started))
  (define sdk-time (+ (sum "core" 'milliseconds) (sum "protocol" 'milliseconds)))
  (define result
    (hasheq 'root (symbol->string root-id) 'core (path->string core-path)
            'rootInterface (path->string (hash-ref runtimes root-id))
            'interfaces (map (lambda (id) (path->string (hash-ref runtimes id))) (sort (hash-keys runtimes) symbol<?))
            'artifactIndex (and index-path (path->string index-path)) 'host (and link-result (hash-ref link-result 'host))
            'expansions (sum "expand" 'expansions) 'compilerInvocations (length (filter (lambda (e) (equal? (hash-ref e 'stage) "compile")) ordered))
            'compilations (sum "compile" 'compilations) 'assemblies (sum "compile" 'assemblies)
            'links (length (filter (lambda (e) (equal? (hash-ref e 'stage) "link")) ordered))
            'expansionMilliseconds (sum "expand" 'milliseconds)
            'compileMilliseconds (sum "compile" 'compileMilliseconds) 'assemblyMilliseconds (sum "compile" 'assemblyMilliseconds)
            'linkMilliseconds (sum "link" 'milliseconds) 'sdkMilliseconds sdk-time
            'validationAndSchedulingMilliseconds (- elapsed sdk-time expansion-time (sum "compile" 'compileMilliseconds)
                                                    (sum "compile" 'assemblyMilliseconds) (sum "link" 'milliseconds))
            'coreBytes (and (not compile-only?) (file-size (artifact-binary-path core-path (read-module-interface core-path))))
            'moduleBytes (and (not compile-only?) (for/sum ([p (in-list (hash-values runtimes))])
                           (define d (read-module-interface p))
                           (if (file-exists? (artifact-binary-path p d)) (file-size (artifact-binary-path p d)) 0)))
            'milliseconds elapsed
            'events ordered))
  (call-with-output-file (build-path destination "build.json") (lambda (out) (write-json result out) (newline out)) #:exists 'replace)
  result)

(module+ main
  (define dest #f)
  (define project #f)
  (define prefix "")
  (define indexes '())
  (define collections (hasheq))
  (define aliases (hasheq))
  (define target "--node")
  (define compile-only? #f)
  (command-line #:program "build-modules.rkt"
    #:once-each
    [("--dest") path "Build destination" (set! dest path)]
    [("--project-root") path "Owned project source root" (set! project path)]
    [("--prefix") name "Logical project identity prefix" (set! prefix name)]
    [("--node") "Node target" (set! target "--node")]
    [("--browser") "Browser target" (set! target "--browser")]
    [("--compile-only") "Compile without reading dependency Wasm or linking" (set! compile-only? #t)]
    #:multi
    [("--artifact-index") path "Published artifact package (repeatable)" (set! indexes (cons path indexes))]
    [("--collection") name path "Owned collection source root" (set! collections (hash-set collections (string->symbol name) path))]
    [("--alias") name id "Collection alias for a module identity" (set! aliases (hash-set aliases (string->symbol name) (string->symbol id)))]
    #:args (source)
    (unless dest (error 'build-modules "--dest is required"))
    (define cfg (webracket-cli-command-payload (parse-webracket-cli (vector target "--dest" dest source))))
    (write-json (build-module-graph cfg #:project-root project #:prefix prefix #:indexes (reverse indexes)
                                    #:collections collections #:aliases aliases #:compile-only? compile-only?))
    (newline)))
