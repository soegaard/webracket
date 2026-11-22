#lang racket

;; Experimental root-driven builds. The published index contains artifacts only;
;; source ownership and incremental records remain private to the build directory.
(provide build-module-graph read-build-index)
(require json racket/runtime-path racket/serialize syntax/modresolve
         "cli-lib.rkt" "compile-module.rkt" "expansion-artifact.rkt"
         "module-artifact.rkt" "module-phase.rkt" "link-modules.rkt"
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
               (memv (hash-ref d 'version #f) '(1 2)))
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
                            #:aliases [configured-aliases (hasheq)] #:submodules [submodules '()] #:compile-only? [compile-only? #f]
                            #:artifact-cache [artifact-cache #f]) ; Defaults: source directory, no catalog overrides, compile and link, destination-local artifact cache.
  (parameterize ([current-module-interface-cache (make-hash)]
                 [current-artifact-core-abi-checks (make-hasheq)])
    (build-module-graph/session cfg project-root prefix index-files collections configured-aliases submodules compile-only? artifact-cache)))

;; build-module-graph/session : config? any/c string? list? hash? hash? list? boolean? any/c -> hash?
;;   Coordinate one build with validated declarations and immutable generations.
(define (build-module-graph/session cfg project-root prefix index-files collections configured-aliases submodules compile-only? artifact-cache)
  (define started (current-inexact-milliseconds))
  (define root-source (canonical-path (webracket-compile-config-source-filename cfg)))
  (define project (canonical-path (or project-root (path-only root-source))))
  (define destination (canonical-path (webracket-compile-config-dest-dir cfg)))
  (define cache (build-path destination ".build-cache"))
  (define generated (canonical-path (or artifact-cache (build-path cache "generated"))))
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
  (define root-file-id (identify root-source))
  (define root-id (and root-file-id (module-id root-file-id submodules)))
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
  (when (hash-has-key? published root-file-id)
    (error 'build-modules "root identity is owned by a published package: ~a" root-id))
  ;; source-for : symbol? -> (or/c path? #f)
  ;;   Published ownership wins even if producer files happen to be present.
  (define (source-for id)
    (and (not (hash-has-key? published (module-id-file id)))
         (for/first ([root (in-list roots)]
                     #:do [(define text (symbol->string (module-id-file id)))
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
      [(and (pair? spec) (eq? (car spec) 'submod))
       (define base (cadr spec))
       (define root
         (cond [(equal? base ".") owner]
               [(equal? base "..")
                (define children (module-id-submodules owner))
                (when (null? children) (error 'build-modules "submodule path escapes its containing file: ~s" spec))
                (module-id (module-id-file owner) (drop-right children 1))]
               [else (resolve-request base owner)]))
       (and root
            (module-id (module-id-file root)
                       (for/fold ([children (module-id-submodules root)]) ([child (in-list (cddr spec))])
                         (cond [(equal? child "..")
                                (when (null? children) (error 'build-modules "submodule path escapes its containing file: ~s" spec))
                                (drop-right children 1)]
                               [else (append children (list child))]))))]
      [file-spec
       (define virtual
         (canonical-path (if (absolute-path? file-spec) file-spec
                             (build-path logical-root (or (path-only (format "~a.rkt" (module-id-file owner))) 'same) file-spec))))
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
  ;; dependency-key : list? -> list?
  ;;   Match the expansion artifact's composed phase-sensitive input contract.
  (define (dependency-key requires)
    (phase-dependency-key requires (external-data)))
  (define completed-files (make-hasheq))
  ;; ensure-expansion! : symbol? -> void?
  ;;   Expand a containing file once, then select its requested module view.
  (define (ensure-expansion! id)
    (define file-id (module-id-file id))
    (unless (hash-ref completed-files file-id #f)
      (with-task 'expansion file-id
        (lambda ()
          (cond
            [(hash-has-key? published file-id) (load-published-file! file-id)]
            [else (expand-owned-file! file-id)])
          (hash-set! completed-files file-id #t))))
    (unless (hash-has-key? expansions id)
      (error 'build-modules "module has no requested submodule: ~a" id)))
  ;; external-data : -> hash?
  ;;   Supply only completed dependency generations to semantic fingerprinting.
  (define (external-data)
    (for/hasheq ([(id entry) (in-hash expansions)]) (values id (hash-ref entry 'data))))
  ;; ensure-family-dependencies! : hash? symbol? -> void?
  ;;   Containment itself is not a dependency and cannot cause a build cycle.
  (define (ensure-family-dependencies! family file-id)
    (for* ([id (in-list (sort (hash-keys family) symbol<?))]
           [row (in-list (hash-ref (hash-ref family id) 'requires))]
           #:unless (eq? (module-id-file (cadr row)) file-id))
      (ensure-expansion! (cadr row))))
  ;; load-published-file! : symbol? -> void?
  ;;   Validate one complete native directory without consulting producer sources.
  (define (load-published-file! file-id)
    (define root (hash-ref (hash-ref published file-id) 'expansion-data))
    (unless root (error 'build-modules "published module has no expansion artifact: ~a" file-id))
    (define family
      (for/hasheq ([id (in-list (hash-ref root 'family-members (list file-id)))])
        (define entry (hash-ref published id (lambda () (error 'build-modules "incomplete published module family: ~a" id))))
        (define d (hash-ref entry 'expansion-data))
        (unless d (error 'build-modules "published module has no expansion artifact: ~a" id))
        (unless (equal? (hash-ref d 'directory-hash) (hash-ref root 'directory-hash))
          (error 'build-modules "mixed published directory generations: ~a" id))
        (for ([input (in-list (hash-ref d 'host-inputs))])
          (unless (equal? (digest (car input)) (cadr input))
            (error 'build-modules "published host expansion inputs changed: ~a" id)))
        (unless (equal? (artifact-file-digest (expansion-binary-path (hash-ref entry 'expansion) d)) (hash-ref d 'directory-hash))
          (error 'build-modules "expansion directory digest mismatch: ~a" id))
        (define runtime (hash-ref entry 'runtime-data))
        (when (and runtime (not (equal? (hash-ref runtime 'expansion-manifest-hash #f) (hash-ref d 'manifest-hash))))
          (error 'build-modules "runtime/expansion generation mismatch: ~a" id))
        (values id d)))
    (ensure-family-dependencies! family file-id)
    (cond
      [(hash-has-key? root 'own-expansion-hash)
       (define refreshed (refresh-expansion-family family (external-data)))
       (for ([(id d) (in-hash family)])
         (unless (equal? (hash-ref d 'dependency-key) (hash-ref (hash-ref refreshed id) 'dependency-key))
           (error 'build-modules "stale published expansion; rebuild package containing ~a" id)))]
      [else
       (unless (equal? (dependency-key (hash-ref root 'requires)) (hash-ref root 'dependency-key))
         (error 'build-modules "stale published expansion; rebuild package containing ~a" file-id))])
    (for ([(id d) (in-hash family)])
      (hash-set! expansions id (hasheq 'path (hash-ref (hash-ref published id) 'expansion) 'data d 'external? #t))))
  ;; expand-owned-file! : symbol? -> void?
  ;;   Re-expand a file only when a source, resolution, host, or phase input changed.
  (define (expand-owned-file! file-id)
    (define source (source-for file-id))
    (unless source (error 'build-modules "missing owned source or published artifact: ~a" file-id))
    (define own-aliases
      (for/fold ([names
                  (for/fold ([names (hasheq file-id source)])
                            ([pair (in-list webracket/base-provider-substitution-pairs)]
                             #:when (and (webracket-compile-config-provider-substitutions? cfg) (eq? (cdr pair) file-id)))
                    (hash-set names (car pair) source))])
                ([(name target) (in-hash aliases)] #:when (eq? target file-id))
        (hash-set names name source)))
    (define source-key (list environment (path->string source) (digest source) (sort (hash-keys own-aliases) symbol<?)))
    (define old-root (hash-ref old-modules file-id #f))
    (define cached
      (and old-root (equal? source-key (hash-ref old-root 'source-key))
           (with-handlers ([exn:fail? (lambda (_) #f)])
             (define root (read-expansion-interface (hash-ref old-root 'expansion)))
             (define family
               (for/hasheq ([id (in-list (hash-ref root 'family-members (list file-id)))])
                 (define record (hash-ref old-modules id))
                 (values id (read-expansion-interface (hash-ref record 'expansion)))))
             (and (for*/and ([(id d) (in-hash family)] [r (in-list (hash-ref d 'resolutions '()))])
                    (equal? (resolve-request (car r) id) (cadr r)))
                  (begin (ensure-family-dependencies! family file-id) #t)
                  (let ([updated (refresh-expansion-family family (external-data))])
                    (and (for/and ([(id d) (in-hash family)])
                           (define record (hash-ref old-modules id))
                           (and (equal? source-key (hash-ref record 'source-key))
                                (equal? (hash-ref d 'expansion-hash) (hash-ref (hash-ref updated id) 'expansion-hash))
                                (for/and ([input (in-list (hash-ref d 'host-inputs))]) (equal? (digest (car input)) (cadr input)))
                                (equal? (artifact-file-digest (expansion-binary-path (hash-ref record 'expansion) d)) (hash-ref d 'directory-hash))
                                (equal? (artifact-file-digest (hash-ref record 'report)) (hash-ref record 'report-hash))))
                         updated))))))
    (cond
      [cached
       (for ([(id d) (in-hash cached)])
         (define old (hash-ref old-modules id))
         (define old-d (read-expansion-interface (hash-ref old 'expansion)))
         (define record
           (cond [(equal? old-d d) old]
                 [else
                  (define directory (clone-generation old 'refresh id))
                  (define record (relocate-record old directory))
                  (atomic-datum! (hash-ref record 'expansion) d)
                  (event! 'refresh id (hasheq 'reason "transitive implementation changed"))
                  record]))
         (hash-set! records id record)
         (hash-set! expansions id (hasheq 'path (hash-ref record 'expansion) 'data d 'external? #f)))]
      [else
       (define directory (stage-directory 'expand file-id))
       (define resolutions (make-hasheq))
       (define family '())
       (define start (current-inexact-milliseconds))
       (define nested-start expansion-time)
       (define-values (_report _d result)
         (parameterize ([current-module-name-resolver host-resolver]
                        [current-compile-target-machine (system-type 'target-machine)])
           (call-with-artifact-config cfg
             (lambda ()
               (compile-expansion-artifact source file-id directory '() (hasheq) own-aliases
                 #:cache? #f #:family (lambda (rows) (set! family rows))
                 #:discover
                 (lambda (spec owner)
                   (define dependency (resolve-request spec owner))
                   (and dependency
                        (not (eq? (module-id-file dependency) file-id))
                        (begin
                          (when (eq? (module-id-file owner) file-id)
                            (hash-update! resolutions owner (lambda (rows) (cons (list spec dependency) rows)) '()))
                          (ensure-expansion! dependency)
                          (list dependency (expansion-closure dependency))))))))))
       (define elapsed (- (current-inexact-milliseconds) start (- expansion-time nested-start)))
       (set! expansion-time (+ expansion-time elapsed))
       (event! 'expand file-id (hash-set* result 'milliseconds elapsed 'reason (if old-root "expansion inputs changed" "new file")))
       (for ([row (in-list family)])
         (match-define (list report descriptor result) row)
         (define id (hash-ref descriptor 'id))
         (define path (string->path (hash-ref result 'expansionInterface)))
         (define d (hash-set (hash-remove descriptor 'manifest-hash) 'resolutions (remove-duplicates (reverse (hash-ref resolutions (module-id-base id) '())))))
         (define complete (hash-set d 'manifest-hash (artifact-digest d)))
         (atomic-datum! path complete)
         (define report-file (build-path directory (string-append (module-id-stem id) ".report.rktd")))
         (atomic-datum! report-file (provider-report->cache-datum report))
         (define old (hash-ref old-modules id #f))
         (define old-runtime (and old (hash-ref old 'runtime #f)))
         (define runtime
           (and old-runtime
                (let* ([prior (read-module-interface old-runtime)]
                       [target (build-path directory (file-name-from-path old-runtime))])
                  (copy-preserving! old-runtime target)
                  (copy-preserving! (artifact-binary-path old-runtime prior) (build-path directory (hash-ref prior 'wasm)))
                  target)))
         (define record (hasheq 'source-key source-key 'expansion path 'report report-file
                                'report-hash (artifact-file-digest report-file) 'runtime runtime))
         (hash-set! records id record)
         (hash-set! expansions id (hasheq 'path path 'data complete 'external? #f)))]))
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
  (define (semantic-closure id)
    (define seen (make-hasheq))
    ;; visit : symbol? -> void?
    ;;   Include a shared dependency once, even in a diamond.
    (define (visit name)
      (unless (hash-has-key? seen name)
        (hash-set! seen name #t)
        (for ([phase (in-list (hash-ref (exp-data name) 'code-phases '(0)))])
          (hash-set! seen (module-phase-id name phase) #t))
        (for ([row (in-list (hash-ref (exp-data name) 'requires))]) (visit (cadr row)))))
    (visit (module-id-base id))
    (sort (hash-keys seen) symbol<?))
  ;; expansion-closure : symbol? -> (listof path?)
  ;;   Supply complete families and their native dependencies for host declaration.
  (define (expansion-closure id)
    (define seen (make-hasheq))
    ;; visit : symbol? -> void?
    ;;   A full directory may declare siblings without instantiating their bodies.
    (define (visit id)
      (unless (hash-ref seen id #f)
        (hash-set! seen id #t)
        (for ([member (in-list (hash-ref (exp-data id) 'family-members (list id)))]) (visit member))
        (for ([row (in-list (hash-ref (exp-data id) 'requires))]) (visit (cadr row)))))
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
                 (hasheq 'version (cond [(not (zero? (module-id-phase id))) 4] [(null? (module-id-submodules id)) 2] [else 3]) 'kind 'module 'id id 'target target
                         'runtime-abi (hash-ref (read-module-interface core-path) 'runtime-abi)
                         'module-paths (hash-ref d 'module-paths) 'exports (expansion-runtime-exports d)
                         'public-exports (hash-ref d 'runtime-exports) 'hidden-exports (hash-ref d 'hidden-exports)
                         'binding-map (hash-ref d 'binding-map) 'expansion (path->string (file-name-from-path expansion))
                         'expansion-manifest-hash (hash-ref d 'manifest-hash) 'wasm "pending.wasm"))
               path]))))
  ;; generate-published-runtime! : symbol? -> path?
  ;;   Materialize missing units in a content cache, leaving packages immutable.
  (define (generate-published-runtime! id)
    (ensure-expansion! id)
    (define expansion (exp-path id))
    (define-values (report d recovery)
      (recover-expansion-artifact expansion (expansion-closure id)
                                  #:cache-directory (build-path generated "reports")))
    (event! 'recover id recovery)
    (define initializations (phase-runtime-dependencies id (module-id-phase id) (external-data)))
    (define deps (remove id (semantic-closure id)))
    (define inputs (cons protocol-path (map declaration! deps)))
    (define key
      (artifact-digest
       (list 'published-wasm 1 id compiler-key (hash-ref (read-module-interface core-path) 'runtime-abi)
             (hash-ref recovery 'reportHash) initializations
             (for/list ([input (in-list inputs)])
               (define declaration (read-module-interface input))
               (list (hash-ref declaration 'id) (hash-ref declaration 'interface-hash))))))
    (define base (build-path generated "wasm" key))
    (define directory (build-path base (hash-ref d 'manifest-hash)))
    (define path (build-path directory (string-append (module-id-stem id) ".wri")))
    (define latest (build-path base "latest.rktd"))
    (define unit-latest
      (build-path generated "units"
                  (string-append (artifact-digest (list id compiler-key (hash-ref (read-module-interface core-path) 'runtime-abi))) ".rktd")))
    ;; valid : path? -> (or/c hash? #f)
    ;;   A local cache entry must contain valid Wasm even for compile-only builds.
    (define (valid candidate)
      (with-handlers ([exn:fail? (lambda (_) #f)])
        (define prior (read-module-interface candidate))
        (and (eq? (hash-ref prior 'id) id) (check-artifact-binary! candidate prior) prior)))
    (define prior-path
      (or (and (valid path) path)
          (and (file-exists? latest)
               (with-handlers ([exn:fail? (lambda (_) #f)])
                 (define manifest (call-with-input-file latest read))
                 (and (string? manifest) (regexp-match? #px"^[0-9a-f]+$" manifest)
                      (let ([candidate (build-path base manifest (file-name-from-path path))])
                        (and (valid candidate) candidate)))))))
    (cond
      [prior-path
       (define prior (read-module-interface prior-path))
       (for-each ensure-runtime! (hash-ref prior 'initializations))
       (copy-preserving! prior-path path)
       (copy-preserving! (artifact-binary-path prior-path prior) (build-path directory (hash-ref prior 'wasm)))
       (copy-preserving! expansion (build-path directory (file-name-from-path expansion)))
       (copy-preserving! (expansion-binary-path expansion d) (build-path directory (hash-ref d 'directory)))
       (write-module-interface! path (hash-set prior 'expansion-manifest-hash (hash-ref d 'manifest-hash)))
       (event! 'reuse-runtime id (hasheq 'compilations 0 'assemblies 0))]
      [else
       ;; A changed report can contain only unused syntax or directory metadata.
       ;; Seed the backend's narrower code/interface cache; it independently
       ;; checks the lowered forms, imports, exports, and initialization graph.
       (define seed
         (and (file-exists? unit-latest)
              (with-handlers ([exn:fail? (lambda (_) #f)])
                (match (call-with-input-file unit-latest read)
                  [(list (? string? previous-key) (? string? manifest))
                   (and (regexp-match? #px"^[0-9a-f]+$" previous-key) (regexp-match? #px"^[0-9a-f]+$" manifest)
                        (let ([candidate (build-path generated "wasm" previous-key manifest (file-name-from-path path))])
                          (and (valid candidate) candidate)))]
                  [_ #f]))))
       (when seed
         (define prior (read-module-interface seed))
         (copy-preserving! seed path)
         (copy-preserving! (artifact-binary-path seed prior) (build-path directory (hash-ref prior 'wasm))))
       (define result
         (compile-published-module (stage-config directory) expansion core-path inputs
           #:prepared (list report d recovery) #:initializations initializations
           #:runtime-dependencies (lambda (names) (for-each ensure-runtime! names))))
       (set! path (string->path (hash-ref result 'interface)))
       (event! 'compile id result)])
    (atomic-datum! latest (hash-ref d 'manifest-hash))
    (atomic-datum! unit-latest (list key (hash-ref d 'manifest-hash)))
    path)
  ;; ensure-runtime! : symbol? -> void?
  ;;   Demand Wasm only from the actual runtime initialization/import graph.
  (define (ensure-runtime! id)
    (unless (hash-has-key? runtimes id)
      (with-task 'runtime id
        (lambda ()
          (define external (hash-ref published id #f))
          (cond
            [external
             (define path (or (hash-ref external 'runtime #f) (generate-published-runtime! id)))
             (define d (read-module-interface path))
             (for-each ensure-runtime! (hash-ref d 'initializations))
             (hash-set! runtimes id path)]
            [else
             (ensure-expansion! id)
             (define record (hash-ref records id))
             (define d (exp-data id))
             (define phase-initializations (phase-runtime-dependencies id (module-id-phase id) (external-data)))
             (define code-key (artifact-digest (list (hash-ref record 'report-hash) phase-initializations)))
             (define old (hash-ref old-modules id #f))
             (define path (hash-ref record 'runtime #f))
             (define reused
               (and path old (equal? (hash-ref old 'compiler-key #f) compiler-key)
                    (equal? (hash-ref old 'runtime-code-hash #f) code-key)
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
                (define deps (remove id (semantic-closure id)))
                (define inputs (cons protocol-path (map declaration! deps)))
                (define result
                  (compile-module-artifact (stage-config (path-only (hash-ref record 'expansion)) (source-for id))
                    id core-path inputs #:expansion? #t #:initializations phase-initializations #:module-paths (hash-ref d 'module-paths)
                    #:prepared (list report d
                                     (hasheq 'expansionInterface (path->string (hash-ref record 'expansion))
                                             'expansionMilliseconds 0 'expansions 0))
                    #:runtime-dependencies (lambda (names) (for-each ensure-runtime! names))))
                (set! path (string->path (hash-ref result 'interface)))
                (event! 'compile id result)])
             (set! record (hash-set* record 'runtime path 'compiler-key compiler-key 'runtime-code-hash code-key))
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
    (atomic-datum! output (hasheq 'format 'webracket-build-index 'version 2 'core (relative core) 'modules modules))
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
            'recoveries (sum "recover" 'recoveries) 'recoveryMilliseconds (sum "recover" 'recoveryMilliseconds)
            'compilations (sum "compile" 'compilations) 'assemblies (sum "compile" 'assemblies)
            'links (length (filter (lambda (e) (equal? (hash-ref e 'stage) "link")) ordered))
            'expansionMilliseconds (sum "expand" 'milliseconds)
            'compileMilliseconds (sum "compile" 'compileMilliseconds) 'assemblyMilliseconds (sum "compile" 'assemblyMilliseconds)
            'linkMilliseconds (sum "link" 'milliseconds) 'sdkMilliseconds sdk-time
            'validationAndSchedulingMilliseconds (- elapsed sdk-time expansion-time (sum "recover" 'recoveryMilliseconds) (sum "compile" 'compileMilliseconds)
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
  (define artifact-cache #f)
  (define strip-names? #f)
  (define submodules '())
  (command-line #:program "build-modules.rkt"
    #:once-each
    [("--dest") path "Build destination" (set! dest path)]
    [("--project-root") path "Owned project source root" (set! project path)]
    [("--prefix") name "Logical project identity prefix" (set! prefix name)]
    [("--node") "Node target" (set! target "--node")]
    [("--browser") "Browser target" (set! target "--browser")]
    [("--compile-only") "Compile without reading dependency Wasm or linking" (set! compile-only? #t)]
    [("--artifact-cache") path "Shared cache for Wasm generated from published directories" (set! artifact-cache path)]
    [("--strip-wasm-names") "Omit the Wasm names section" (set! strip-names? #t)]
    #:multi
    [("--submodule") name "Select a submodule entry; repeat for nested names" (set! submodules (append submodules (list (string->symbol name))))]
    [("--artifact-index") path "Published artifact package (repeatable)" (set! indexes (cons path indexes))]
    [("--collection") name path "Owned collection source root" (set! collections (hash-set collections (string->symbol name) path))]
    [("--alias") name id "Collection alias for a module identity" (set! aliases (hash-set aliases (string->symbol name) (string->symbol id)))]
    #:args (source)
    (unless dest (error 'build-modules "--dest is required"))
    (define cfg (webracket-cli-command-payload
                 (parse-webracket-cli (list->vector (append (list target "--dest" dest)
                                                           (if strip-names? '("--strip-wasm-names") '()) (list source))))))
    (write-json (build-module-graph cfg #:project-root project #:prefix prefix #:indexes (reverse indexes)
                                    #:collections collections #:aliases aliases #:submodules submodules #:compile-only? compile-only? #:artifact-cache artifact-cache))
    (newline)))
