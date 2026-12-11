#lang racket

;; Host expansion uses Racket's serialized linklet directory, including its
;; phase linklets, binding metadata, and language-generated submodules. Wasm
;; consumes a selected code phase through the runtime report. Neither embeds sources.
(provide compile-expansion-artifact read-expansion-interface expansion-binary-path
         expansion-host-identity expansion-runtime-exports current-expansion-host-digests current-expansion-interface-cache refresh-expansion-family
         recover-expansion-artifact provider-needs-native-expansion? artifact-runtime-provider-substitute)
(require racket/linklet racket/runtime-path syntax/modresolve compiler/compilation-path file/sha1
         "module-artifact.rkt" "module-phase.rkt" "driver.rkt" "opaque-module-extraction.rkt"
         (only-in "webify/io-format-provider.rkt"
                  [io-format-provider-name format-provider-name]
                  [io-format-provider-symbols format-provider-exports]
                  io-format-provider-source-identity)
         (only-in "installed-modules.rkt" installed-host-module? installed-module-source installed-source-identity host-support-module?)
         (only-in "compiler.rkt" compiler-primitive? constants non-literal-constant?)
         (only-in "webify/primitive-modules.rkt" primitive-module-names)
         (only-in "webify/handler-normalization.rkt" linklet-free-variables normalize-linklet-handlers)
         "webify/module-extractor.rkt"
         (only-in "webify/module-extractor-spike.rkt"
                  webify-module-bundle-entry-key webify-module-bundle-entry-datum compiled-module->extractor-spike webify-module-report/select-phase))

;; A build session shares immutable host input checks across module namespaces.
(define current-expansion-host-digests (make-parameter #f))
(define current-expansion-provider-inputs (make-parameter #f))
;; Cache parsed manifests for one build or expansion. Every lookup checks the
;; current bytes, including same-size replacements with restored timestamps.
(define current-expansion-interface-cache (make-parameter #f))

;; native-primitive-owners : promise?
;;   Catalog predefined value bindings without loading any library source.
(define native-primitive-owners
  (delay
    (for/fold ([owners (hasheq)]) ([name (in-list (append primitive-module-names '(#%flfxnum #%extfl)))]
                                  #:when (module-predefined? (make-resolved-module-path name)))
      (define-values (vs _ss) (module->exports (make-resolved-module-path name)))
      (for/fold ([known owners]) ([row (in-list (cdr (or (assoc 0 vs) '(0))))])
        (if (hash-has-key? known (car row)) known (hash-set known (car row) name))))))

;; unavailable-native-imports : report? list? -> list?
;;   Track unavailable re-exports that native compilation has turned into intrinsics.
(define (unavailable-native-imports report declarations)
  (define owners (force native-primitive-owners))
  ;; The primitive table alone is not a runtime-availability test: bootstrap
  ;; expansion also supplies procedures such as make-parameter. Restrict this
  ;; boundary check to the unavailable exports recorded in module interfaces.
  (define declared
    (for/hasheq ([row (in-list declarations)]
                 #:when (and (zero? (cadddr row)) (eq? (cadr row) (hash-ref owners (caddr row) #f))))
      (values (caddr row) (cdr row))))
  (for/list ([binding (in-list (linklet-free-variables (webify-module-report-phase0-linklet-datum report)))]
              #:when (and (hash-has-key? declared binding)
                          (not (compiler-primitive? binding))
                          (not (memq binding constants))
                          (not (non-literal-constant? binding))))
    (cons binding (hash-ref declared binding))))

;; provider-needs-native-expansion? : module-path? -> boolean?
;;   Preserve mixed-phase exports and shared native contract-family bindings.
(define (provider-needs-native-expansion? spec)
  (module-declared? spec #t)
  (define source (resolve-module-path spec #f))
  (define inputs (current-expansion-provider-inputs))
  (when inputs (hash-set! inputs source #t))
  (define-values (values syntaxes) (module->exports spec))
  ;; Contract facades share native bindings, but the erased adapter exports a
  ;; larger union of names. Substituting only one facade changes both the import
  ;; surface and shared binding identity. Keep the family native for expansion;
  ;; runtime-provider-binding routes its proven runtime imports after expansion.
  (or (and (path? source) (installed-host-module? spec)
           (webracket/base-erased-contract-provider-name? (installed-source-identity source)) #t)
      (for/or ([row (in-list (append values syntaxes))])
        (and (not (eqv? (car row) 0)) (pair? (cdr row))))))

;; artifact-runtime-provider-substitute : symbol? -> symbol?
;;   Apply contract erasure to selected Wasm dependencies without rewriting host macros.
(define (artifact-runtime-provider-substitute name)
  (cond
    [(and (current-webracket/base-provider-substitutions?)
          (webracket/base-erased-contract-provider-name? name)) 'webracket/contract]
    [else (webracket/base-provider-substitute name)]))

;; runtime-provider-binding : symbol? symbol? -> list?
;;   Translate a proven native binding origin, including private macro helpers.
(define (runtime-provider-binding provider binding)
  (define routed (artifact-runtime-provider-substitute provider))
  (list routed
        (if (and (not (eq? routed provider)) (eq? provider 'racket/private/promise) (eq? binding 'delay))
            'make-delayed-promise binding)))

;; installed-module-name : resolved-module-name? -> (or/c symbol? #f)
;;   Preserve an installed module's submodule chain in its portable identity.
(define (installed-module-name name)
  (define file (module-name-file name))
  (and file (module-id (installed-source-identity file) (module-name-submodules name))))

;; file-module-path? : module-path? -> boolean?
;;   Recognize paths that reflection can resolve without consulting collections.
(define (file-module-path? spec)
  (match spec
    [(or (? string?) (? path?) `(file ,_)) #t]
    [`(submod ,base ,_ ...) (file-module-path? base)]
    [_ #f]))

;; expansion-host-identity : -> list?
;;   Gate host bytecode separately from the Wasm core's semantic ABI.
(define (expansion-host-identity)
  ;; Version 11 preserves native ownership for installed macro templates and
  ;; applies phase-aware provider selection to included declarations.
  (list 'racket-expansion-directory 11 (version) (system-type 'vm)))

;; expansion-binary-path : path-string? hash? -> path?
;;   Resolve only a published basename, so an artifact can be relocated.
(define (expansion-binary-path interface descriptor)
  (artifact-binary-path interface descriptor 'directory))

;; read-expansion-interface : path-string? [#:cache (or/c hash? #f)] -> hash?
;;   Validate the manifest without loading code or consulting producer paths.
(define (read-expansion-interface path #:cache [cache (current-expansion-interface-cache)]) ; Default: the current build's cache, or no reuse.
  (cond
    [cache
     (define key (simplify-path (path->complete-path path) #f))
     (define bytes (file->bytes key))
     (define digest (sha1 (open-input-bytes bytes)))
     (define prior (hash-ref cache key #f))
     (cond
       [(and prior (equal? digest (car prior))) (cdr prior)]
       [else
        (define d (validate-expansion-interface path (read (open-input-bytes bytes))))
        (hash-set! cache key (cons digest d))
        d])]
    [else (validate-expansion-interface path (call-with-input-file path read))]))

;; validate-expansion-interface : path-string? any/c -> hash?
;;   Check all manifest invariants before admitting a descriptor to the cache.
(define (validate-expansion-interface path d)
  (unless (and (hash? d) (eq? (hash-ref d 'format #f) 'webracket-expansion-artifact)
               (memv (hash-ref d 'version #f) '(1 2 3 4)))
    (error 'expansion-artifact "unsupported expansion interface: ~a" path))
  (check-module-id! (hash-ref d 'id))
  (when (and (< (hash-ref d 'version) 3) (not (zero? (module-id-phase (hash-ref d 'id)))))
    (error 'expansion-artifact "phase identities require expansion interface version 3: ~a" path))
  (when (>= (hash-ref d 'version) 2)
    (define id (hash-ref d 'id))
    (define members (hash-ref d 'family-members))
    (unless (and (eq? (hash-ref d 'file-id) (module-id-file id))
                 (equal? (hash-ref d 'submodule-path) (module-id-submodules id))
                 (list? members) (member id members) (member (module-id-file id) members)
                 (= (length members) (length (remove-duplicates members)))
                 (for/and ([name (in-list members)])
                   (and (module-id-valid? name) (eq? (module-id-file name) (module-id-file id)))))
      (error 'expansion-artifact "inconsistent module family identity: ~a" path)))
  (when (>= (hash-ref d 'version) 3)
    (define id (hash-ref d 'id))
    (define phases (hash-ref d 'code-phases #f))
    (unless (and (eq? (hash-ref d 'module-id #f) (module-id-base id))
                 (eqv? (hash-ref d 'code-phase #f) (module-id-phase id))
                 (list? phases) (andmap exact-integer? phases)
                 (equal? phases (sort (remove-duplicates phases) <))
                 (member (module-id-phase id) phases)
                 (equal? phases (sort (map car (hash-ref d 'phase-code-hashes '())) <))
                 (for/and ([phase (in-list phases)])
                   (member (module-phase-id id phase) (hash-ref d 'family-members))))
      (error 'expansion-artifact "inconsistent phase identity: ~a" path)))
  (when (and (>= (hash-ref d 'version) 4) (not (vector? (hash-ref d 'module-path-indexes #f))))
    (error 'expansion-artifact "missing canonical module path indexes: ~a" path))
  (when (and (>= (hash-ref d 'version) 4)
             (not (and (string? (hash-ref d 'source-location-base #f))
                       (complete-path? (hash-ref d 'source-location-base)))))
    (error 'expansion-artifact "missing source location decoding context: ~a" path))
  (unless (equal? (hash-ref d 'host) (expansion-host-identity))
    (error 'expansion-artifact "incompatible Racket expansion host: ~a" path))
  (unless (eq? (hash-ref d 'compilation-policy #f)
               (if (hash-ref d 'native-declaration #f) 'native-module-constants 'opaque-module-imports))
    (error 'expansion-artifact "incompatible provider compilation policy; rebuild artifact: ~a" path))
  (unless (hash-has-key? d 'unavailable-runtime-exports)
    (error 'expansion-artifact "missing native re-export metadata: ~a" path))
  (check-unavailable-exports! d (expansion-runtime-exports d))
  (check-unavailable-exports! (hash-set d 'unavailable-runtime-exports (hash-ref d 'unavailable-runtime-imports #f)) '())
  (unless (equal? (hash-ref d 'manifest-hash)
                  (artifact-digest (hash-remove d 'manifest-hash)))
    (error 'expansion-artifact "expansion manifest fingerprint mismatch: ~a" path))
  (expansion-binary-path path d)
  d)

;; expansion-runtime-exports : hash? -> list?
;;   Include private bytecode-accessible bindings in the runtime cell interface.
(define (expansion-runtime-exports d)
  (append (hash-ref d 'runtime-exports) (hash-ref d 'hidden-exports)))

;; native-initialization-imports : compiled-module-expression? report? -> list?
;;   Preserve native recursion flags separately from the full expansion inventory.
;;   A false flag can defer a parent until a later module* dependency reaches it.
(define (native-initialization-imports code report)
  (define imports (module-compiled-imports code))
  (define recurs
    (for*/first ([entry (in-list (webify-module-report-bundle-entries report))]
                  #:when (eq? (webify-module-bundle-entry-key entry) 'decl)
                  [form (in-list (cdddr (webify-module-bundle-entry-datum entry)))]
                  #:when (match form [`(define-values (recur-requires) ',_) #t] [_ #f]))
      (cadr (caddr form))))
  (unless (and (list? recurs) (= (length recurs) (length imports))
               (for/and ([flags (in-list recurs)] [group (in-list imports)])
                 (and (list? flags) (andmap boolean? flags) (= (length flags) (length (cdr group))))))
    (error 'expansion-artifact "invalid native initialization import flags: ~a"
           (webify-module-report-name report)))
  (for/list ([group (in-list imports)] [flags (in-list recurs)])
    (cons (car group) (for/list ([mpi (in-list (cdr group))] [recur? (in-list flags)] #:when recur?) mpi))))

;; compile-expansion-artifact : path? symbol? path? list? hash? hash? -> (values report? hash? hash?)
;;   Expand one source using published directories and opaque value declarations.
(define (compile-expansion-artifact source id destination expansion-interfaces runtime-catalog collection-paths
                                    #:discover [discover #f]
                                    #:lookup [lookup #f]
                                    #:prefetch [prefetch #f]
                                    #:cache? [cache? #t]
                                    #:family [family-observer void]) ; Defaults: a closed catalog, no discovery/prefetch callbacks, and local extraction cache.
  (define started (current-inexact-milliseconds))
  (define interface-cache (or (current-expansion-interface-cache) (make-hash)))
  ;; read-interface : path-string? -> hash?
  ;;   Share validated descriptors across overlapping discovery replies.
  (define (read-interface path) (read-expansion-interface path #:cache interface-cache))
  (check-module-id! id)
  (define file-id (module-id-file id))
  (define source-path (simplify-path (path->complete-path source) #f))
  ;; Racket emits this documented hint from its actual require transformer.
  ;; Drain it at a resolver request, where the module owner is known, instead of
  ;; guessing imports from unexpanded source or executing a discovery pass twice.
  (define prefetch-log (and prefetch (make-log-receiver (current-logger) 'info 'module-prefetch)))
  ;; prefetch-imports! : symbol? -> void?
  ;;   Queue sibling imports from this file; ordinary resolver requests remain authoritative.
  (define (prefetch-imports! owner)
    (when prefetch-log
      (define specs
        (let loop ([paths '()])
          (define message (sync/timeout 0 prefetch-log))
          (cond
            [message
             (match (vector-ref message 2)
               [(list (? list? candidates) (? path? base))
                (loop (if (equal? (simplify-path base #f) (path-only source-path))
                          (append paths (filter module-path? candidates)) paths))]
               [_ (loop paths)])]
            [else (remove-duplicates paths)])))
      (when (pair? specs)
        (prefetch (for/list ([spec (in-list specs)])
                    (list spec (not (runtime-source-use? owner spec)))) owner))))
  (define native-declaration
    (and (installed-host-module? `(file ,(path->string source-path)))
         (installed-source-identity source-path)))
  (define compilation-policy (if native-declaration 'native-module-constants 'opaque-module-imports))
  (define logical-root (build-path (find-system-path 'temp-dir) "webracket-logical-module-root"))
  (define logical-source (build-path logical-root (format "~a.rkt" file-id)))
  (define catalog
    (for/fold ([catalog (hasheq)]) ([path (in-list expansion-interfaces)])
      (define d (read-interface path))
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
        (error 'expansion-artifact "runtime/expansion binding interface mismatch: ~a" name))
      (unless (equal? (hash-ref d 'unavailable-runtime-exports)
                      (hash-ref (cdr (hash-ref runtime-catalog name)) 'unavailable-runtime-exports '()))
        (error 'expansion-artifact "runtime/expansion native export mismatch: ~a" name))))
  (define ids (remove-duplicates (append (hash-keys catalog) (hash-keys runtime-catalog))))
  ;; logical-name : symbol? -> resolved-module-name?
  ;;   Keep a relocated file and its submodule chain as separate components.
  (define (logical-name name)
    ;; Never declare an artifact over an installed host module's physical path.
    (define file (build-path logical-root (format "~a.rkt" (module-id-file name))))
    (module-id-name file name))
  (define id-paths (for/hasheq ([name (in-list ids)]) (values name (logical-name name))))
  (define path-ids (hash-set (for/hash ([(name path) (in-hash id-paths)]) (values path (module-id-base name))) source-path file-id))
  ;; relocate-name : resolved-module-name? -> resolved-module-name?
  ;;   Translate legacy source-relative catalog paths into isolated declarations.
  (define (relocate-name name)
    (define file (module-name-file name))
    (define relocated
      (and file
           (module-id-name
            (simplify-path (build-path (path-only logical-source)
                                      (find-relative-path (path-only source-path) file)) #f)
            (module-id file-id (module-name-submodules name)))))
    (if (and relocated (hash-has-key? path-ids relocated)) relocated name))
  (define aliases
    (for*/fold ([aliases (for/hasheq ([(name path) (in-hash collection-paths)])
                           (values name (relocate-name (simplify-path (path->complete-path path) #f))))])
               ([(name item) (in-hash catalog)]
                                            [alias (in-list (hash-ref (cdr item) 'module-paths))])
      (when (and (hash-has-key? aliases alias) (not (equal? (hash-ref aliases alias) (hash-ref id-paths name))))
        (error 'expansion-artifact "conflicting collection alias: ~a" alias))
      (hash-set aliases alias (hash-ref id-paths name))))
  (define namespace (make-base-namespace))
  (define declared (make-hasheq))
  (define visiting (make-hasheq))
  (define base-resolver (current-module-name-resolver))
  (define base-loader (current-load))
  (define loading-host? (make-parameter #f))
  (define host-source-loads (make-hash))
  (define provider-policy-inputs (make-hash))
  ;; observe-host-load : path? any/c -> any/c
  ;;   Distinguish source fallbacks from reusable installed host bytecode.
  (define (observe-host-load path expected)
    (unless (equal? (path-get-extension path) #".zo")
      (hash-set! host-source-loads (simplify-path (path->complete-path path) #f) #t))
    (base-loader path expected))
  (define discovering? #t)
  (define host-resolutions (make-hash))
  (define dependency-resolutions (make-hash))
  (define source-uses (make-hash))
  ;; observe-source! : syntax? -> void?
  ;;   Racket's resolver has no phase argument; retain import roles before expansion.
  (define (observe-source! stx)
    ;; language! : list? any/c -> void?
    ;;   A relative host language is first resolved before its source owner is
    ;;   known. Retain that native choice for later recompilation and reflection.
    (define (language! children language)
      (when (file-module-path? language)
        (define path
          (parameterize ([current-module-name-resolver base-resolver])
            (resolve-module-path language source-path)))
        (when (and (path? path) (installed-host-module? `(file ,(path->string path))))
          (define name (installed-source-identity path))
          (when (host-support-module? name)
            (hash-set! host-resolutions (list (module-id file-id children) language) name)))))
    ;; languages! : list? list? any/c -> void?
    ;;   Inspect module declarations only, leaving quoted data and expressions alone.
    (define (languages! forms children inherited)
      (for ([form (in-list forms)])
        (match form
          [`(,(or 'begin '#%module-begin '#%plain-module-begin 'begin-for-syntax) ,body ...)
           (languages! body children inherited)]
          [`(,(or 'module 'module*) ,(? symbol? child) ,language ,body ...)
           (define nested (append children (list child)))
           (define selected (or language inherited))
           (language! nested selected)
           (languages! body nested selected)]
          [`(module+ ,(? symbol? child) ,body ...)
           (define nested (append children (list child)))
           (language! nested inherited)
           (languages! body nested inherited)]
          [_ (void)])))
    (match (syntax->datum stx)
      [`(module ,_ ,language ,body ...)
       (language! '() language)
       (languages! body '() language)]
      [_ (void)])
    (for ([row (in-list (module-datum-require-uses (syntax->datum stx)))])
      (match-define (list children spec phase selected?) row)
      (define key (list (module-id file-id children) spec))
      (hash-update! source-uses key
                    (lambda (runtime?) (or runtime? (and (null? children) selected? (eqv? phase 0)))) #f)))
  ;; runtime-source-use? : symbol? module-path? -> boolean?
  ;;   A module+ resolver query can name the enclosing file before its child exists.
  (define (runtime-source-use? owner spec)
    (hash-ref source-uses (list (module-id-base owner) spec)
      (lambda ()
        (define uses (for/list ([(key runtime?) (in-hash source-uses)] #:when (equal? (cadr key) spec)) runtime?))
        (or (null? uses) (ormap values uses)))))
  ;; register-host-resolutions! : hash? -> void?
  ;;   Retain the producer's resolved imports while relocating its directory.
  (define (register-host-resolutions! d)
    (for ([row (in-list (hash-ref d 'resolutions '()))])
      (hash-set! dependency-resolutions (list (module-id-base (hash-ref d 'id)) (car row)) (cadr row)))
    (for ([row (in-list (hash-ref d 'host-resolutions '()))])
      (hash-set! host-resolutions (list (module-id-base (hash-ref d 'id)) (car row)) (cadr row))))
  (for ([item (in-hash-values catalog)]) (register-host-resolutions! (cdr item)))
  ;; add-artifacts! : (listof path-string?) -> void?
  ;;   Extend the live declaration catalog while an expansion is suspended.
  (define (add-artifacts! paths)
    (define added '())
    (define replaced-runtime? #f)
    ;; Sibling interfaces share a directory. Check its current bytes once per
    ;; reply, even when every descriptor was already validated earlier.
    (define directories (make-hash))
    (for ([file (in-list paths)])
      (define d (read-interface file))
      (define name (hash-ref d 'id))
      (when (eq? name id) (error 'expansion-artifact "expansion dependency cycle: ~a" id))
      (define prior (hash-ref catalog name #f))
      (when (and prior (not (equal? d (cdr prior))))
        (error 'expansion-artifact "conflicting expansion identity: ~a" name))
      (define binary (expansion-binary-path file d))
      (unless (equal? (hash-ref! directories binary (lambda () (artifact-file-digest binary))) (hash-ref d 'directory-hash))
        (error 'expansion-artifact "expansion directory digest mismatch: ~a" name))
      (unless prior
        (unless (for/and ([entry (in-list (hash-ref d 'host-inputs))])
                  (equal? (host-digest (car entry)) (cadr entry)))
          (error 'expansion-artifact "installed host expansion inputs changed: rebuild ~a" name))
        (register-host-resolutions! d)
        (set! added (cons d added))
        (when (hash-has-key? runtime-catalog name) (set! replaced-runtime? #t))
        (set! catalog (hash-set catalog name (cons (path->complete-path file) d)))
        (define path (logical-name name))
        (set! id-paths (hash-set id-paths name path))
        (set! path-ids (hash-set path-ids path (module-id-base name)))
        (for ([alias (in-list (hash-ref d 'module-paths))])
          (when (and (hash-has-key? aliases alias) (not (equal? (hash-ref aliases alias) path)))
            (error 'expansion-artifact "conflicting collection alias: ~a" alias))
          (set! aliases (hash-set aliases alias path)))))
    ;; Existing entries are immutable and already checked against a closed
    ;; dependency graph. Replacing an opaque runtime declaration can change
    ;; that graph's phase fingerprints, so recheck all entries in that case.
    (for ([d (in-list (if replaced-runtime? (map cdr (hash-values catalog)) added))])
      (unless (equal? (dependency-key (hash-ref d 'requires) #f) (hash-ref d 'dependency-key))
        (error 'expansion-artifact "stale expansion dependency: rebuild ~a" (hash-ref d 'id)))))
  ;; resolve : module-path? (or/c resolved-module-path? #f) syntax? boolean? -> resolved-module-path?
  ;;   Catalog identities win before filesystem lookup, at every phase.
  (define resolver
    (case-lambda
      [(spec from stx load?)
       (define artifact (artifact-import-id spec))
       (cond
         [artifact
          (define path (hash-ref id-paths artifact
                         (lambda () (error 'expansion-artifact "unknown artifact import: ~a" artifact))))
          (when load? (declare! artifact))
          (make-resolved-module-path path)]
         [(loading-host?) (base-resolver spec from stx load?)]
         [else
           (define from-name (and from (module-name-normalize (resolved-module-path-name from))))
           (define from-file (module-name-file from-name))
           ;; A lazy host instantiation can use the same physical filename as
           ;; the installed module currently being compiled. Its already-declared
           ;; native instance is not the transient source/artifact instance.
           (define native-from?
             (and from-file (not stx) (module-declared? from #f)
                  (parameterize ([current-module-name-resolver base-resolver])
                    (installed-host-module? `(file ,(path->string from-file))))))
           (define owner
             (and (not native-from?) (not (loading-host?))
              (or (hash-ref path-ids from-name #f)
                 (and (equal? from-file source-path) (module-id file-id (module-name-submodules from-name)))
                 ;; require transformers query submodule exports without a
                 ;; syntax argument. Do not claim unrelated dynamic host loads.
                 (and (or (syntax? stx) (and (syntax-transforming?) (pair? spec) (eq? (car spec) 'submod))) (not from-file)
                      ;; Kernel declarations also use symbolic resolved names.
                      ;; They never belong to the transient source module.
                      (not (primitive-module-name? from-name))
                      (equal? (current-load-relative-directory) (path-only source-path))
                      (module-id file-id (if (and (pair? from-name) (symbol? (car from-name))) (cdr from-name) '()))))))
           ;; module* replays its enclosing module's requires with the same
           ;; transient resolved name but no syntax argument. Keep the owner
           ;; learned from the original require instead of loading native source.
           (when (and owner from-name (not from-file))
             (set! path-ids (hash-set path-ids from-name (module-id-base owner))))
           ;; The WebRacket language can lazily request a staged provider by
           ;; its physical path before the user's require is expanded. Consult
           ;; published ownership before the host loader probes that source.
           (define staged-id
             (and (not owner) (file-module-path? spec)
                  (let ([file (module-name-file (resolved-module-path-name (base-resolver spec from stx #f)))])
                    (and file (io-format-provider-source-identity file)))))
           (define queried
             (and lookup discovering?
                  (or (and staged-id (lookup staged-id file-id))
                      (and (not owner) (not from-file) (syntax-transforming?)
                           (equal? (current-load-relative-directory) (path-only source-path))
                           (lookup spec file-id)))))
           ;; A host macro's template can introduce requires absent from the
           ;; source inventory. Its lexical module, not its source location,
           ;; identifies the native declaration supplying the surrounding code.
           ;; Keep that declaration and its installed helper imports together.
           ;; User templates and relative imports still use dependency discovery.
           (define native-template-context
             (and stx (not (file-module-path? spec))
                  (with-handlers ([exn:fail? (lambda (_) #f)])
                    (parameterize ([current-module-name-resolver base-resolver])
                      (define origin (syntax-source-module stx))
                      (define resolved-origin
                        (cond [(module-path-index? origin) (module-path-index-resolve origin)]
                              [(resolved-module-path? origin) origin]
                              [else #f]))
                      (define origin-file (and resolved-origin (module-name-file (resolved-module-path-name resolved-origin))))
                      (cond
                        [(and origin-file (not (equal? origin-file source-path))
                              (installed-host-module? `(file ,(path->string origin-file))))
                         (define native (base-resolver spec from stx #f))
                         (define file (module-name-file (resolved-module-path-name native)))
                         (and file (installed-host-module? `(file ,(path->string file))) native)]
                        [else #f])))))
           (when (and owner native-template-context)
             (hash-set! host-resolutions (list (module-id-base owner) spec) spec))
           ;; Unqualified host lookups retain native ownership. Artifact MPIs
           ;; are anchored to their declaring module before they are evaluated.
           (define native-context
             (or native-template-context
                 (and native-from? (base-resolver spec from stx #f))
              (and (not owner) (not stx) (not queried)
                  (with-handlers ([exn:fail? (lambda (_) #f)])
                    (define native (base-resolver spec from stx #f))
                    (define file (module-name-file (resolved-module-path-name native)))
                    (and file
                         (installed-host-module? `(file ,(path->string file))) native)))))
           (define internal?
             (and owner (eq? (module-id-file owner) file-id)
                  (match spec [`(submod ,(or "." "..") . ,_) #t] [`(quote ,_) #t] [_ #f])))
           (define discovered
             (and (not native-context)
              (or (and discover discovering? owner load? (not internal?)
                      (not (hash-has-key? host-resolutions (list (module-id-base owner) spec)))
                      (begin
                        (prefetch-imports! owner)
                        (discover spec owner (not (runtime-source-use? owner spec)))))
                 ;; require transformers can query exports before issuing an
                 ;; import, with neither `from` nor a syntax argument. Consult
                 ;; only known ownership here; lazy host loads are not new
                 ;; application dependencies.
                 queried)))
           (when (and (pair? discovered) (eq? (car discovered) 'host))
             (hash-set! host-resolutions (list (module-id-base (or owner file-id)) spec) (cadr discovered))
             (set! discovered #f))
           (define host-spec (and owner (hash-ref host-resolutions (list (module-id-base owner) spec) #f)))
           (when discovered
             (add-artifacts! (cadr discovered))
             ;; A consumer alias can select an explicit package whose manifest
             ;; only declares its canonical name. Retain that choice for native
             ;; recompilation and reflection after discovery has finished.
             (hash-set! dependency-resolutions (list (module-id-base (or owner file-id)) spec) (car discovered))
             (define public-name (module-path-compile-stub-name spec))
             (when public-name
               (set! aliases (hash-set aliases public-name (hash-ref id-paths (car discovered))))))
           (define selected
             (or (and discovered (car discovered))
                 (and owner (hash-ref dependency-resolutions (list (module-id-base owner) spec) #f))))
           (define requested
             (or host-spec (match spec
               [`(submod ,base ,children ...)
                (define alias (hash-ref aliases (module-path-compile-stub-name base) #f))
                (if alias `(submod (file ,(path->string (module-name-file alias))) ,@children) spec)]
               [_ spec])))
           ;; Known source aliases still apply to owned imports and export
           ;; queries. Explicit host resolutions and unqualified native loads
           ;; retain the host identity selected above.
           (define alias (hash-ref aliases (module-path-compile-stub-name spec) #f))
           (define relative
             (and owner
                  (match spec
                    [(? string? file)
                     (and (relative-path? file)
                          (simplify-path (build-path (path-only (logical-name (module-id-file owner))) file) #f))]
                    [_ #f])))
           (define initial
             (cond [native-context native-context]
                   [host-spec (base-resolver host-spec from stx #f)]
                   [selected (make-resolved-module-path (hash-ref id-paths selected))]
                   [alias (make-resolved-module-path alias)]
                   [(and relative (hash-has-key? path-ids relative)) (make-resolved-module-path relative)]
                   [else (base-resolver requested from stx #f)]))
           (define resolved
             (cond
               ;; Recorded host imports remain native even when a runtime
               ;; artifact with the same collection identity is in the catalog.
               [(or native-context host-spec) initial]
               [(or owner (not discover) (not discovering?))
                (make-resolved-module-path (relocate-name (module-name-normalize (resolved-module-path-name initial))))]
               [else initial]))
           (define path (module-name-normalize (resolved-module-path-name resolved)))
           (define name (hash-ref path-ids path #f))
           (cond
             [(or native-context host-spec)
              (parameterize ([loading-host? #t] [current-load observe-host-load])
                (base-resolver (or host-spec spec) from stx load?))]
             [(and name (not (eq? (module-id-file name) file-id)))
              (when load? (declare! name))
              resolved]
             [(and owner load? (not host-spec) (not internal?) (or (string? spec) (and (pair? spec) (eq? (car spec) 'file))))
              (error 'expansion-artifact "local dependency has no published interface: ~a" spec)]
             ;; Loading a host language can recursively call the resolver with no
             ;; `from` path. Those calls do not belong to the user's source module.
             [else (parameterize ([loading-host? #t] [current-load observe-host-load])
                     (base-resolver requested from stx load?))])])]
      [(resolved other-namespace) (base-resolver resolved other-namespace)]))
  (define descriptor-catalog #f)
  (define descriptors-cache #f)
  (define phase-fingerprints (make-hash))
  ;; dependency-descriptors : -> hash?
  ;;   Prefer executable expansion metadata, retaining opaque phase-zero interfaces.
  (define (dependency-descriptors)
    (unless (eq? descriptor-catalog catalog)
      (set! descriptors-cache
            (for/fold ([descriptors (for/hasheq ([(name item) (in-hash runtime-catalog)]) (values name (cdr item)))])
                      ([(name item) (in-hash catalog)])
              (hash-set descriptors name (cdr item))))
      (set! descriptor-catalog catalog)
      (set! phase-fingerprints (make-hash)))
    descriptors-cache)
  ;; dependency-key : list? boolean? -> list?
  ;;   Compose integer and label shifts using each dependency's code phases.
  (define (dependency-key requires implementation?)
    (define descriptors (dependency-descriptors))
    (phase-dependency-key requires descriptors (if implementation? 0 1) '() phase-fingerprints))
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
    (define requested name)
    (set! name (module-id-file name))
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
           ;; Reserve the native declaration before an artifact's macro phase
           ;; can lazily request the same installed module. Declaration loads
           ;; host bytecode but does not instantiate its phase-zero body.
           (parameterize ([current-namespace namespace] [current-module-name-resolver base-resolver]
                          [current-load observe-host-load])
             (define native-name (hash-ref d 'native-declaration #f))
             (when native-name (module-declared? native-name #t)))
           (unless (equal? (dependency-key (hash-ref d 'requires) #f) (hash-ref d 'dependency-key))
             (error 'expansion-artifact "stale expansion dependency: rebuild ~a" name))
           (for* ([member (in-list (hash-ref d 'family-members (list name)))]
                  #:when (zero? (module-id-phase member))
                  [row (in-list (hash-ref (cdr (hash-ref catalog member)) 'requires))]
                  #:unless (eq? (module-id-file (cadr row)) name))
             (declare! (cadr row)))
           (define binary (expansion-binary-path (car item) d))
           (unless (equal? (artifact-file-digest binary) (hash-ref d 'directory-hash))
             (error 'expansion-artifact "expansion directory digest mismatch: ~a" name))
           (anchor-directory-imports
            (parameterize ([read-accept-compiled #t]) (call-with-input-file binary read))
            name (lambda (id) (define entry (hash-ref catalog id #f)) (and entry (cdr entry))))]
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
  (define stem (module-id-stem file-id))
  (make-directory* destination)
  (define binary (build-path destination (string-append stem ".zo")))
  ;; interface-path / report-path : symbol? -> path?
  ;;   Store per-module metadata next to the shared complete native directory.
  (define (interface-path name) (build-path destination (string-append (module-id-stem name) ".wre")))
  (define (report-path name) (build-path destination (string-append "." (module-id-stem name) ".expansion.rktd")))
  (define source-key
    (artifact-digest (list (expansion-host-identity) file-id (path->string source-path) (artifact-file-digest source-path)
                           (sort (hash->list collection-paths) symbol<? #:key car)
                           (collection-paths-fingerprint) (local-module-graph-extractor-fingerprint)
                           (artifact-file-digest (build-path webracket-root "pkgs/webracket-lib/compiler/expansion-artifact.rkt"))
                           compilation-policy
                           (current-webracket/base-provider-substitutions?) (getenv "WEBRACKET_BROWSER"))))
  (define cached
    (and cache? (file-exists? (interface-path file-id))
         (with-handlers ([exn:fail? (lambda (_) #f)])
           (define root (read-interface (interface-path file-id)))
           (define members (hash-ref root 'family-members))
           (define old (for/hasheq ([name (in-list members)]) (values name (read-interface (interface-path name)))))
           (define updated (refresh-expansion-family old (dependency-descriptors)))
           (and (for/and ([(name d) (in-hash old)])
                  (and (equal? source-key (hash-ref d 'source-key))
                       (equal? (hash-ref d 'expansion-hash) (hash-ref (hash-ref updated name) 'expansion-hash))
                       (equal? (artifact-file-digest binary) (hash-ref d 'directory-hash))
                       (for/and ([entry (in-list (hash-ref d 'host-inputs))]) (equal? (host-digest (car entry)) (cadr entry)))
                       (file-exists? (report-path name))))
                updated))))
  (define expansion-output (open-output-string))
  (define reports (make-hasheq))
  ;; select-source-imports : syntax? -> syntax?
  ;;   Pin known source aliases before module* replays requires without their original context.
  (define (select-source-imports stx)
    ;; select : module-path? symbol? -> module-path?
    ;;   Consult explicit or published ownership; ordinary discovery stays demand driven.
    (define (select spec owner)
      (define known (and lookup (lookup spec owner)))
      (cond
        [(and (pair? known) (eq? (car known) 'host))
         (hash-set! host-resolutions (list owner spec) (cadr known))
         spec]
        [else
         (when known (add-artifacts! (cadr known)))
         (define alias (hash-ref aliases (module-path-compile-stub-name spec) #f))
         (define target (or (and known (car known)) (and (not discover) alias (hash-ref path-ids alias #f))))
         (cond
           [(and target (not (eq? (module-id-file target) file-id)))
            (hash-set! dependency-resolutions (list owner spec) target)
            (artifact-import-path target)]
           [else spec])]))
    ;; walk : any/c list? phase? -> any/c
    ;;   Change only selected runtime require paths in declaration contexts.
    (define (walk form children phase)
      (match form
        [`(,(and head (or 'require '#%require)) ,specs ...)
         `(,head ,@(for/list ([spec (in-list specs)])
                     (map-require-spec-paths
                      (lambda (path at selected?)
                        (if (and selected? (eqv? at 0))
                            (select path (module-id file-id children)) path)) spec phase)))]
        [`(,(and head (or 'begin '#%module-begin)) ,body ...)
         `(,head ,@(map (lambda (part) (walk part children phase)) body))]
        [`(begin-for-syntax ,body ...)
         `(begin-for-syntax ,@(map (lambda (part) (walk part children (require-phase+ phase 1))) body))]
        [`(,(and head (or 'module 'module*)) ,name ,language ,body ...)
         `(,head ,name ,language ,@(map (lambda (part) (walk part (append children (list name)) 0)) body))]
        [`(module+ ,name ,body ...)
         `(module+ ,name ,@(map (lambda (part) (walk part (append children (list name)) 0)) body))]
        [_ form]))
    (define datum (syntax->datum stx))
    (define selected
      (match datum
        [`(module ,name ,language ,body ...)
         `(module ,name ,language ,@(map (lambda (part) (walk part '() 0)) body))]))
    (if (equal? selected datum) stx (datum->syntax stx selected stx)))
  (define descriptors
    (cond
      [cached
       (for ([(name d) (in-hash cached)])
         (hash-set! reports name (cache-datum->provider-report (call-with-input-file (report-path name) read))))
       cached]
      [else
       (define compiled #f)
       ;; Readers belong to the host. The explicit resolver argument below is
       ;; installed for expansion, after the source's #lang reader has run.
       (parameterize ([current-namespace namespace] [current-module-name-resolver base-resolver]
                      ;; Installed macro declarations can directly reference the
                      ;; workers generated by constant keyword definitions.
                      ;; Opaque user-module declarations retain their own policy.
                      [compile-enforce-module-constants (and native-declaration #t)]
                      [compile-context-preservation-enabled #t]
                      [current-load observe-host-load]
                      [current-expansion-provider-inputs provider-policy-inputs]
                      [current-provider-include-rewrite? #t]
                      [current-provider-expansion-substitute
                       (lambda (name phase)
                         (define routed (webracket/base-provider-substitute name phase))
                         (if (and (not (eq? routed name)) (provider-needs-native-expansion? name)) name routed))]
                      [current-output-port expansion-output])
         (compile-webracket/base-module-file-report source-path #:namespace namespace #:module-name-resolver resolver
           #:source-observer observe-source!
           #:source-transformer select-source-imports
           #:compiled-observer (lambda (code) (set! compiled code) (set! discovering? #f))))
       ;; Kernel-language modules with no submodules can compile to one bundle.
       ;; The directory's #f entry is exactly that module's bundle; wrapping it
       ;; preserves binding identity, code phases, and all serialized metadata.
       (when (linklet-bundle? compiled)
         ;; compile can return a correlated bundle wrapper; reconstruct its
         ;; public hash before passing it to the directory constructor.
         (set! compiled (hash->linklet-directory
                         (hasheq #f (hash->linklet-bundle (linklet-bundle->hash compiled))))))
       (unless (linklet-directory? compiled) (error 'expansion-artifact "host compiler did not produce a linklet directory or bundle"))
       (define native
         (parameterize ([current-namespace namespace] [current-module-name-resolver resolver]
                        [current-compile-target-machine (system-type 'target-machine)]
                        [current-directory (path-only source-path)] [current-load-relative-directory (path-only source-path)])
           (compiled-expression-recompile compiled)))
       (define nodes (make-hasheq))
       (define native-nodes (make-hasheq))
       ;; inventory! : compiled-module? compiled-module? list? -> void?
       ;;   Register all user modules before resolving their inter-module bindings.
       (define (inventory! code machine children)
         (define name (module-id file-id children))
         (hash-set! nodes name code)
         (hash-set! native-nodes name machine)
         (define path (module-id-name source-path name))
         (set! path-ids (hash-set path-ids path (module-id-base name)))
         (set! id-paths (hash-set id-paths name path))
         (for ([child (in-list (append (module-compiled-submodules code #t) (module-compiled-submodules code #f)))]
               [n (in-list (append (module-compiled-submodules machine #t) (module-compiled-submodules machine #f)))])
           (define child-name (last (module-compiled-name child)))
           (unless (eq? child-name 'configure-runtime) (inventory! child n (append children (list child-name))))))
       (inventory! compiled native '())
       (unless (hash-has-key? nodes (module-id-base id)) (error 'expansion-artifact "source has no requested submodule: ~a" id))
       (define native-members (sort (hash-keys nodes) symbol<?))
       (define names (make-hasheq))
       (define raw-reports (make-hasheq))
       (define localized-reports (make-hasheq))
       (define public-rows (make-hasheq))
       (define syntax-rows (make-hasheq))
       (define hidden-rows (make-hasheq))
       (define code-phases (make-hasheq))
       ;; Serialized relative MPIs retain the producer's lexical source base.
       ;; Translate those paths for metadata only; never declare over host files.
        (define reflection-path-ids
         (let ([relocated
                (for/fold ([known path-ids]) ([(name _path) (in-hash id-paths)])
                  (define file
                    (simplify-path (build-path (path-only source-path)
                                     (find-relative-path (path-only logical-source)
                                                         (build-path logical-root (format "~a.rkt" (module-id-file name))))) #f))
                  (hash-set known (module-id-name file name) (module-id-base name)))])
           ;; Reflection retains the source spelling of relative imports, even
           ;; when the artifact identity has a different prefix or file suffix.
           ;; Use the proven resolution, not a guessed logical .rkt filename.
           (for/fold ([known relocated]) ([(key name) (in-hash dependency-resolutions)]
                                         #:when (and (eq? (module-id-file (car key)) file-id)
                                                     (file-module-path? (cadr key))))
             (define path
               (parameterize ([current-module-name-resolver base-resolver])
                 (module-name-normalize (resolve-module-path (cadr key) source-path))))
             (hash-set known path (module-id-base name)))))
       ;; resolve-index : module-path-index? -> resolved-module-name?
       ;;   Reflected MPIs carry their submodule suffix; the base is the containing file.
       (define (resolve-index mpi)
         (define-values (spec parent) (module-path-index-split mpi))
         (define path (module-name-normalize
          (or (and (not (and (pair? spec) (eq? (car spec) 'submod)))
                   (hash-ref aliases (module-path-compile-stub-name spec) #f))
              (parameterize ([current-module-name-resolver resolver]) (resolve-module-path-index mpi source-path)))))
         (define name (hash-ref reflection-path-ids path #f))
         (if name (hash-ref id-paths name path) path))
       ;; phase-owner : symbol? integer? -> symbol?
       ;;   Installed providers retain their core mapping; owned code has phase cells.
       (define (phase-owner owner phase)
         (if (or (hash-has-key? nodes owner) (hash-has-key? catalog owner) (hash-has-key? runtime-catalog owner))
             (module-phase-id owner phase) owner))
       (for ([base (in-list native-members)])
         (define code (hash-ref nodes base))
         (define raw
           (parameterize ([current-directory (path-only source-path)]
                          [current-load-relative-directory (path-only source-path)]
                          [current-write-relative-directory (path-only source-path)])
             (compiled-module->extractor-spike 'expansion-artifact base compiled #:submodule-path (module-id-submodules base))))
         (define localized
           (localize-artifact-report raw source-path base (module-compiled-name compiled)
                                     reflection-path-ids aliases id-paths))
         (hash-set! localized-reports base localized)
         (define phases
           (sort (for/list ([entry (in-list (webify-module-report-bundle-entries raw))]
                            #:when (exact-integer? (webify-module-bundle-entry-key entry)))
                   (webify-module-bundle-entry-key entry)) <))
         (hash-set! code-phases base phases)
         (define-values (vs ss) (module-compiled-exports code 'defined-names))
         (define indirect (module-compiled-indirect-exports (hash-ref native-nodes base)))
         (for ([phase (in-list phases)])
           (define name (module-phase-id base phase))
           (define selected (webify-module-report/select-phase localized phase name phase-owner))
           (hash-set! raw-reports name selected)
           (hash-set! public-rows name vs)
           (hash-set! syntax-rows name ss)
           (define own (make-hasheq))
           (for ([row (in-list (sort (cdr (or (assoc phase vs) (list phase))) symbol<? #:key car))] #:when (null? (cadr row)))
             (hash-ref! own (caddr row) (lambda () (car row))))
           (define runtime-bindings
             (remove-duplicates (append (cdr (or (assoc phase indirect) (list phase)))
                                       (map (lambda (b) (if (pair? b) (cadr b) b)) (webify-module-report-phase0-exports selected)))))
           (define hidden
             (for/list ([binding (in-list runtime-bindings)] #:unless (hash-has-key? own binding))
               (define canonical
                 (for/first ([suffix (in-naturals)]
                             #:do [(define candidate (string->symbol (format "webracket-private:~a:~a" binding suffix)))]
                             #:unless (member candidate (hash-values own))) candidate))
               (hash-set! own binding canonical)
               (list canonical name canonical)))
           (hash-set! names name own)
           (hash-set! hidden-rows name hidden)))
       (define members (sort (hash-keys raw-reports) symbol<?))
       (define interfaces (make-hasheq))
       (define exporting (make-hasheq))
       ;; binding-origin : any/c symbol? integer? -> (or/c list? #f)
       ;;   Follow native re-exports without requiring a Wasm implementation.
       (define (binding-origin origin binding phase)
         (define seen (make-hash))
         ;; terminal : any/c symbol? integer? -> (or/c list? #f)
         ;;   Follow export metadata without instantiating producer modules.
         (define (terminal path binding phase)
           (define key (list path binding phase))
           (cond
             [(hash-ref seen key #f) #f]
             [(or (primitive-module-name? path)
                  (and (symbol? path) (module-predefined? (make-resolved-module-path path)))) key]
             [(not (module-declared? (make-resolved-module-path path) #f)) #f]
             [else
              (hash-set! seen key #t)
              (define-values (vs _ss) (module->exports (make-resolved-module-path path) 'defined-names))
              (define row (assoc binding (cdr (or (assoc phase vs) (list phase)))))
              (cond [(not row) #f]
                    [(null? (cadr row)) (list path (caddr row) phase)]
                    [else
                     (define from (car (cadr row)))
                     (define next (resolve-module-path-index (if (pair? from) (car from) from) (module-name-file path)))
                     (terminal (module-name-normalize next) (if (pair? from) (caddr from) binding)
                               (if (pair? from) (cadddr from) phase))])]))
         (parameterize ([current-namespace namespace] [current-module-name-resolver base-resolver])
           (terminal origin binding phase)))
       ;; native-primitive-origin : any/c symbol? integer? -> (or/c list? #f)
       ;;   Prove that an export terminates at a predefined host primitive module.
       (define (native-primitive-origin origin binding phase)
         (define actual (binding-origin origin binding phase))
         (and actual
              (or (primitive-module-name? (car actual))
                  (and (symbol? (car actual))
                       (parameterize ([current-namespace namespace] [current-module-name-resolver base-resolver])
                         (module-predefined? (make-resolved-module-path (car actual))))))
              actual))
       ;; primitive-origin : any/c symbol? integer? -> (or/c list? #f)
       ;;   Compare declared binding origins with the supported core primitive surface.
       (define (primitive-origin origin binding phase)
         (and (compiler-primitive? binding)
              ;; The reader has its own string->number implementation, while
              ;; the native kernel binding is also implemented by the core.
              ;; Prove the origin below; never capture a reader/user definition
              ;; merely because it has this public name.
              (or (eq? binding 'string->number)
                  (not (memq binding (provider-owned-primitive-alias-symbols
                                      #:expander-read-provider? #t #:io-format-provider? #t
                                      #:io-print-provider? #t #:formatting-numbers? #t))))
              (parameterize ([current-namespace namespace] [current-module-name-resolver base-resolver])
                (define actual (binding-origin origin binding phase))
                (and actual
                     (or (native-primitive-origin origin binding phase)
                         (for/or ([facade '(racket/base webracket/primitives)])
                           (define path (resolve-module-path facade #f))
                           (equal? actual (binding-origin path binding 0))))
                     (list '#%kernel binding)))))
       ;; core-imports : report? -> (listof list?)
       ;;   Prove native binding ownership before routing an import to a core primitive.
       (define (core-imports report)
         (parameterize ([current-namespace namespace] [current-module-name-resolver base-resolver])
           (filter values
            (for/list ([row (in-list (webify-module-report-linked-imports report))])
              (match-define (list local provider binding) row)
              (and (compiler-primitive? binding)
                   (not (hash-has-key? catalog provider))
                   (not (hash-has-key? runtime-catalog provider))
                   (not (hash-has-key? nodes provider))
                   (let* ([path (if (primitive-module-name? provider) provider (installed-module-source provider))]
                          [primitive (primitive-origin path binding 0)])
                     ;; These private bindings are already core primitives.
                     ;; They are not public racket/base exports: pico's reverse
                     ;; is exported as alt-reverse, and loop macros introduce
                     ;; private check bindings directly. Verify the installed
                     ;; owner, never infer ownership from a binding's name alone.
                     (define internal
                       (cond [(and (eq? provider 'racket/private/pico) (eq? binding 'reverse)) 'reverse]
                             [(and (eq? provider 'racket/private/for)
                                   (memq binding '(check-list check-naturals check-range check-range-generic))) binding]
                             [(and (eq? provider 'syntax/location)
                                   (memq binding '(variable-reference->module-source/submod
                                                   module-name-fixup module-path-fixup))) binding]
                             [else #f]))
                     (cond [primitive (cons local primitive)]
                           [(and internal (installed-host-module? provider)) (list local '#%kernel internal)]
                           [else #f])))))))
       ;; staged-format-imports : report? -> (listof list?)
       ;;   Retain repaired primitive imports as runtime dependencies, including
       ;;   their binding provenance for portable recovery and import resolution.
       (define (staged-format-imports report)
         (define reflected (webify-module-report-linked-imports report))
         (for/list ([binding (in-list (webify-linklet-import-bindings
                                      (webify-module-report-phase0-linklet-datum report)))]
                     #:do [(define local (car binding))
                           (define external (cadr binding))
                           (define origin (assoc local reflected))]
                     #:when (and (memq external format-provider-exports)
                                 (cond
                                   [origin #t]
                                   [else
                                    ;; Import repair adds same-name formatting
                                    ;; imports. Real module imports
                                    ;; retain their reflected binding owner.
                                    (eq? local external)])))
           ;; Preserve real library bindings with these names. A formatting
           ;; provider in the same graph must never capture a user's `format`.
           (if (and origin (not (primitive-module-name? (cadr origin))))
               origin
               (list local format-provider-name external))))
       ;; native-runtime-providers : report? list? list? -> (listof symbol?)
       ;;   Record real library procedures re-exported by host language facades.
       ;;   Discovery is deferred until this code phase is selected for execution.
       (define (native-runtime-providers report primitives initialized)
         (define imports (webify-module-report-linked-imports report))
         (define phase (module-id-phase (webify-module-report-name report)))
         (define candidates
           (for/list ([row (in-list imports)]
                     #:unless (or (assoc (car row) primitives)
                                  ;; Availability in the catalog does not make
                                  ;; an owner part of this module's runtime graph.
                                  (member (list (- phase (module-id-phase (cadr row)))
                                                (module-id-base (cadr row))) initialized)
                                  (hash-has-key? nodes (cadr row))
                                  (primitive-module-name? (cadr row))
                                  (host-support-module? (cadr row))
                                  ;; Existing erased-contract adapters supply
                                  ;; the helpers introduced by native macros.
                                  (and (current-webracket/base-provider-substitutions?)
                                       (webracket/base-erased-contract-provider-name? (cadr row)))
                                  ;; Hash-loop helpers already have a dedicated adapter.
                                  (and (eq? (cadr row) 'racket/private/for)
                                       (regexp-match? #rx"^check-in-(immutable-|mutable-)?hash(-keys|-values|-pairs)?$"
                                                      (symbol->string (caddr row))))))
             row))
         (cond
           [(null? candidates) '()]
           [else
            ;; Only inspect the body when an otherwise undiscovered import
            ;; might survive handler normalization.
            (define-values (_linklet eliminated _introduced)
              (normalize-linklet-handlers
               (webify-normalize-linklet-imports (webify-module-report-phase0-linklet-datum report)) imports))
            (remove-duplicates
             (for/list ([row (in-list candidates)] #:unless (memq (car row) eliminated))
               (artifact-runtime-provider-substitute (cadr row))))]))
       ;; public-interface : symbol? -> list?
       ;;   Follow canonical re-export owners, including parent and sibling modules.
       (define (public-interface name)
         (hash-ref! interfaces name
           (lambda ()
             (when (hash-ref exporting name #f) (error 'expansion-artifact "cyclic re-export: ~a" name))
             (hash-set! exporting name #t)
             (define rows (cdr (or (assoc (module-id-phase name) (hash-ref public-rows name)) (list (module-id-phase name)))))
             (define result
               (for/list ([row (in-list rows)])
                 (match-define (list public origins internal) row)
                 (cond
                   [(null? origins) (list public name (hash-ref (hash-ref names name) internal))]
                   [else
                    (define origin (car origins))
                    (define path (resolve-index (if (pair? origin) (car origin) origin)))
                    (define owner-base (hash-ref path-ids path #f))
                    (define owner (and owner-base (module-phase-id owner-base (if (pair? origin) (cadddr origin) (module-id-phase name)))))
                    (define binding (if (pair? origin) (caddr origin) public))
                    (cond
                      [(not owner)
                       (define phase (if (pair? origin) (cadddr origin) (module-id-phase name)))
                       (define primitive (primitive-origin path binding phase))
                       (define native-id (and (path? path) (installed-source-identity path)))
                       (cond [primitive (cons public primitive)]
                             [(and (memq binding format-provider-exports)
                                   (native-primitive-origin path binding phase))
                              (list public format-provider-name binding)]
                             [(and native-id (zero? phase)
                                   (not (eq? native-id (artifact-runtime-provider-substitute native-id))))
                              (cons public (runtime-provider-binding native-id binding))]
                             [(and native-id (not (zero? phase)))
                              ;; Native expansion re-exports retain their phase
                              ;; identity; no Wasm is demanded by this declaration.
                              (list public (module-phase-id native-id phase) binding)]
                             [(native-primitive-origin path binding phase)
                              => (lambda (origin) (cons public origin))]
                             [(and native-id (installed-host-module? `(file ,(path->string path))))
                              (list public native-id binding phase)]
                             [else (error 'expansion-artifact "re-export has no published interface: ~a" public)])]
                      [else
                       (define own? (hash-has-key? names owner))
                       (define d (and (not own?) (cdr (hash-ref catalog owner (lambda () (hash-ref runtime-catalog owner))))))
                       (define mapping (if own? (hash-ref (hash-ref names owner) binding #f)
                                           (cond [(assoc binding (hash-ref d 'binding-map '())) => cdr] [else #f])))
                       (define exports (if own? (append (public-interface owner) (hash-ref hidden-rows owner))
                                           (append (if (hash-has-key? d 'runtime-exports) (expansion-runtime-exports d) (hash-ref d 'exports))
                                                   (hash-ref d 'unavailable-runtime-exports '()))))
                       (define target (assoc (or mapping binding) exports))
                       (unless target (error 'expansion-artifact "missing re-export binding: ~a from ~a" binding owner))
                       (cons public (cdr target))])])))
             (hash-remove! exporting name)
             result)))
       ;; host-inputs : -> list?
       ;;   Track host support for every bundle without traversing owned directories.
       (define (host-inputs)
         (define seen (make-hash))
         (define files (make-hash))
         (define primitive-facade (installed-module-source 'webracket/primitives))
         ;; visit : any/c -> void?
         ;;   Visit installed host declarations and their phase dependencies once.
         (define (visit name)
           (define normalized (module-name-normalize name))
           (unless (hash-ref seen normalized #f)
             (hash-set! seen normalized #t)
             (define file (module-name-file normalized))
             (define staged (and file (io-format-provider-source-identity file)))
             (unless (or (not file) (hash-has-key? path-ids normalized) (hash-has-key? path-ids file)
                         ;; A host language's original MPI can still name the
                         ;; physical staged source after resolution selected its
                         ;; published directory. Its manifest supplies the input.
                         (and staged (hash-has-key? catalog staged)))
               (define bytecode (get-compilation-bytecode-file file))
               ;; Installed .zo files are the expansion toolchain inputs. Do not
               ;; require their sources merely to validate a published artifact.
               ;; If the loader actually fell back to source, fingerprint it.
               ;; The local primitive façade can change before the bytecode
               ;; loader runs. Include its source when it is available.
               (define inputs
                 (cond
                   [(and (file-exists? bytecode) (not (hash-ref host-source-loads file #f)))
                    (define compiled-inputs (list bytecode (path-replace-extension bytecode #".dep")))
                    (if (and (equal? file primitive-facade) (file-exists? file))
                        (cons file compiled-inputs)
                        compiled-inputs)]
                   [else (list file bytecode)]))
               (for ([path (in-list inputs)])
                 (hash-set! files (path->string path) (host-digest (path->string path))))
               (when (module-declared? (make-resolved-module-path normalized) #f)
                 (for* ([row (in-list (module->imports (make-resolved-module-path normalized)))] [mpi (in-list (cdr row))])
                   (visit (resolve-module-path-index mpi file)))))))
         (parameterize ([current-namespace namespace])
           (for* ([code (in-hash-values nodes)] [row (in-list (module-compiled-imports code))] [mpi (in-list (cdr row))])
             (visit (resolve-index mpi)))
           ;; A native export table can select an adapter, leaving no native
           ;; import in the compiled directory. It is still an expansion input.
           (for ([path (in-hash-keys provider-policy-inputs)]) (visit path)))
         (for/list ([row (in-list (sort (hash->list files) string<? #:key car))]) (list (car row) (cdr row))))
       (define host-files (host-inputs))
       (parameterize ([current-write-relative-directory (path-only source-path)])
         (call-with-output-file binary (lambda (out) (write compiled out)) #:exists 'replace))
       (define directory-hash (artifact-file-digest binary))
       (define unavailable-declarations
         (append
          (append-map (lambda (name) (filter (lambda (row) (= (length row) 4)) (public-interface name))) members)
          (append-map (lambda (d) (hash-ref d 'unavailable-runtime-exports '())) (hash-values (dependency-descriptors)))))
       (define base-descriptors
         (for/hasheq ([name (in-list members)])
           (define base (module-id-base name))
           (define code (hash-ref nodes base))
           (define raw (hash-ref raw-reports name))
           (define primitives (core-imports raw))
           (define staged-imports (staged-format-imports raw))
           (define requires
             (remove-duplicates
              (for*/list ([row (in-list (module-compiled-imports code))]
                          [mpi (in-list (cdr row))]
                          #:do [(define path (resolve-index mpi))]
                          #:when (hash-has-key? path-ids path))
                (list (car row) (hash-ref path-ids path)))))
           (define initialization-requires
             (remove-duplicates
              (for*/list ([row (in-list (native-initialization-imports code (hash-ref localized-reports base)))]
                          [mpi (in-list (cdr row))]
                          #:do [(define path (resolve-index mpi))]
                          #:when (hash-has-key? path-ids path))
                (list (car row) (hash-ref path-ids path)))))
           (define declared (public-interface name))
           (define public (filter (lambda (row) (= (length row) 3)) declared))
           (define unavailable (filter (lambda (row) (= (length row) 4)) declared))
           ;; Retain native initialization edges for later runtime selection.
           ;; Expanding a dormant child does not demand these Wasm artifacts.
           (define runtime-require-order
             (remove-duplicates
              (append
               (for*/list ([row (in-list (native-initialization-imports code (hash-ref localized-reports base)))]
                           [mpi (in-list (cdr row))]
                           #:do [(define path (resolve-index mpi))
                                 (define owned (hash-ref path-ids path #f))
                                 (define native-id
                                   (and (not owned)
                                        (car row) (<= (car row) (module-id-phase name))
                                        (installed-module-name path)))]
                           #:when (or owned (and native-id (not (host-support-module? native-id)))))
                 (list (car row)
                       (or owned (if (= (car row) (module-id-phase name))
                                     (artifact-runtime-provider-substitute native-id) native-id))))
               (for/list ([provider (in-list (remove-duplicates
                                             (append (native-runtime-providers raw primitives initialization-requires)
                                                     (map cadr staged-imports)
                                                     (for/list ([row (in-list public)]
                                                                #:when (and (not (eq? name format-provider-name))
                                                                            (eq? (cadr row) format-provider-name)))
                                                       format-provider-name))))])
                 (list (- (module-id-phase name) (module-id-phase provider)) (module-id-base provider))))))
           (define deferred-runtime-requires
             (for/list ([row (in-list runtime-require-order)] #:unless (member row initialization-requires))
               (module-phase-id (cadr row) (- (module-id-phase name) (car row)))))
           (define hidden (hash-ref hidden-rows name))
           (define normalized (normalize-module-report-exports raw (hash-ref names name)))
           (define localized normalized)
           (define provider-imports
             (append staged-imports
                     (for/list ([row (in-list (webify-module-report-linked-imports raw))]
                                #:do [(define target (runtime-provider-binding (cadr row) (caddr row)))]
                                #:when (and (not (equal? target (cdr row)))
                                            ;; Native contract owners must be erased even
                                            ;; when the exported binding keeps its name.
                                            ;; Other adapters retain their existing resolver
                                            ;; aliases unless the binding itself is renamed.
                                            (or (webracket/base-erased-contract-provider-name? (cadr row))
                                                (not (eq? (cadr target) (caddr row))))))
                       (cons (car row) target))))
           (hash-set! reports name
                      (module-report-with-metadata
                       (module-report-with-metadata
                        (module-report-with-metadata localized 'core-imports primitives)
                        'runtime-provider-imports provider-imports)
                       'opaque-interface (append public hidden)))
           (define entries (for/list ([entry (in-list (webify-module-report-bundle-entries (hash-ref localized-reports base)))]
                                      #:when (webify-module-bundle-entry-datum entry))
                             (list (webify-module-bundle-entry-key entry) (webify-module-bundle-entry-datum entry))))
           ;; summary : list? -> list?
           ;;   Retain phase and binding origins as portable module identities.
           (define (summary exports)
             (for/list ([row (in-list exports)])
               (list (car row)
                     (for/list ([binding (in-list (cdr row))])
                       (list (car binding) (caddr binding)
                             (for/list ([origin (in-list (cadr binding))])
                               (define owner (hash-ref path-ids (resolve-index (if (pair? origin) (car origin) origin))
                                                       (lambda () (list 'host (format "~s" (resolve-index (if (pair? origin) (car origin) origin)))))))
                               (if (pair? origin) (list owner (cadr origin) (caddr origin) (cadddr origin))
                                   (list owner (car row) (car binding) (car row)))))))))
           (values name
             (hasheq 'format 'webracket-expansion-artifact 'version 4 'id name 'file-id file-id 'module-id base 'code-phase (module-id-phase name)
                     'code-phases (hash-ref code-phases base)
                     'module-path-indexes (report-module-path-indexes (hash-ref localized-reports base))
                     'source-location-base (path->string (path-only source-path))
                     'submodule-path (module-id-submodules name) 'family-members members 'host (expansion-host-identity)
                     'native-declaration native-declaration 'compilation-policy compilation-policy
                     'directory (path->string (file-name-from-path binary)) 'directory-hash directory-hash
                     'runtime-exports public 'hidden-exports hidden 'binding-map (sort (hash->list (hash-ref names name)) symbol<? #:key car)
                     'native-export-version 1 'unavailable-runtime-exports unavailable
                     'unavailable-runtime-imports (unavailable-native-imports raw unavailable-declarations)
                     'core-imports primitives
                     'runtime-provider-imports provider-imports
                     'value-exports (summary (hash-ref public-rows name)) 'syntax-exports (summary (hash-ref syntax-rows name))
                     'module-paths (if (eq? name file-id) (sort (for/list ([(alias path) (in-hash aliases)] #:when (equal? path source-path)) alias) symbol<?) '())
                     'requires requires 'initialization-requires initialization-requires
                     'deferred-runtime-requires deferred-runtime-requires
                     'runtime-require-order runtime-require-order
                     'host-inputs host-files 'source-key source-key
                     'host-resolutions (sort (for/list ([(key spec) (in-hash host-resolutions)] #:when (eq? (car key) base))
                                               (list (cadr key) spec)) string<? #:key (lambda (row) (format "~s" row)))
                     'binding-hash (artifact-digest (list (summary (hash-ref public-rows name)) (summary (hash-ref syntax-rows name)) unavailable))
                     'phase-metadata-hash (artifact-digest (list (filter (lambda (entry) (not (exact-integer? (car entry)))) entries) host-files))
                     'phase-code-hashes (for/list ([entry (in-list entries)] #:when (exact-integer? (car entry)))
                                          (list (car entry) (artifact-digest (cadr entry))))
                     'own-expansion-hash (artifact-digest (list (filter (lambda (entry) (not (equal? (car entry) 0))) entries) public hidden unavailable host-files))
                     'own-implementation-hash (artifact-digest (list entries host-files))))))
       (refresh-expansion-family base-descriptors (dependency-descriptors))]))
  (define elapsed (- (current-inexact-milliseconds) started))
  (define family
    (for/list ([name (in-list (sort (hash-keys descriptors) symbol<?))])
      (define d (hash-ref descriptors name))
      (define report (hash-ref reports name))
      (call-with-output-file (interface-path name) (lambda (out) (write d out) (newline out)) #:exists 'replace)
      (call-with-output-file (report-path name) (lambda (out) (write (provider-report->cache-datum report) out)) #:exists 'replace)
      (list report d
            (hasheq 'expansionInterface (path->string (interface-path name))
                    'expansionMilliseconds (if (eq? name id) elapsed 0)
                    'expansions (if (and (not cached) (eq? name id)) 1 0) 'expansionCacheHit (and cached #t)
                    'expansionOutput (if (eq? name id) (get-output-string expansion-output) "")
                    'expansionBytes (file-size binary) 'expansionInterfaceBytes (file-size (interface-path name))
                    'expansionHash (hash-ref d 'expansion-hash)))))
  (family-observer family)
  (apply values (findf (lambda (entry) (eq? (hash-ref (cadr entry) 'id) id)) family)))

;; refresh-expansion-family : hash? hash? -> hash?
;;   Recompute phase-sensitive dependencies without expanding unchanged native code.
(define (refresh-expansion-family family external)
  (define catalog (for/fold ([ds external]) ([(id d) (in-hash family)]) (hash-set ds id d)))
  (define fingerprints (make-hash))
  (for/hasheq ([(id original) (in-hash family)])
    (define d (hash-remove original 'manifest-hash))
    (define updated
      (hash-set* d 'dependency-key (phase-dependency-key (hash-ref d 'requires) catalog 1 '() fingerprints)
                 'runtime-initializations (phase-runtime-dependencies id (module-id-phase id) catalog)
                 'expansion-hash (if (hash-has-key? d 'phase-code-hashes)
                                     (phase-use-fingerprint id 1 catalog '() fingerprints)
                                     (artifact-digest (list (hash-ref d 'own-expansion-hash)
                                                            (phase-dependency-key (hash-ref d 'requires) catalog 1 '() fingerprints))))
                 'implementation-hash (if (hash-has-key? d 'phase-code-hashes)
                                          (phase-use-fingerprint id 0 catalog '() fingerprints)
                                          (artifact-digest (list (hash-ref d 'own-implementation-hash)
                                                                 (phase-dependency-key (hash-ref d 'requires) catalog 0 '() fingerprints))))))
    (values id (hash-set updated 'manifest-hash (artifact-digest updated)))))

;; artifact-import-path : symbol? -> module-path?
;;   Encode an explicit artifact reference without embedding a machine-specific root.
(define (artifact-import-path id)
  (define base `(lib ,(format "~a.rkt" (module-id-file id)) "webracket-artifact"))
  (define children (module-id-submodules id))
  (if (null? children) base `(submod ,base ,@children)))

;; artifact-import-id : module-path? -> (or/c symbol? #f)
;;   Distinguish serialized artifact references from native collection imports.
(define (artifact-import-id spec)
  (match spec
    [`(lib ,(? string? file) "webracket-artifact")
     (cond
       [(string-suffix? file ".rkt")
        (define id (string->symbol (substring file 0 (- (string-length file) 4))))
        (and (module-id-valid? id) id)]
       [else #f])]
    [`(submod ,base ,(? symbol? children) ...)
     (define id (artifact-import-id base))
     (and id (module-id id children))]
    [_ #f]))

;; anchor-directory-imports : linklet-directory? symbol? procedure? -> linklet-directory?
;;   Retain each artifact's recorded ownership in unqualified serialized import MPIs.
(define (anchor-directory-imports directory file-id descriptor-ref)
  ;; visit : linklet-directory? (listof symbol?) -> linklet-directory?
  ;;   Each submodule retains its own dependency choices and native host references.
  (define (visit directory children)
    (define id (module-id file-id children))
    (define d (descriptor-ref id))
    (hash->linklet-directory
     (for/hasheq ([(key value) (in-hash (linklet-directory->hash directory))])
       (values key
        (cond
          [(and (not key) d)
           (define entries (linklet-bundle->hash value))
           (define data (hash-ref entries 'data #f))
           (define resolutions
             (for/hash ([row (in-list (hash-ref d 'resolutions '()))]
                        #:unless (eq? (module-id-file (cadr row)) file-id))
               (values (car row) (cadr row))))
           (define datum (and data (positive? (hash-count resolutions))
                              (correlated->datum (decompile-linklet data))))
           (define changed? #f)
           ;; rewrite : any/c -> any/c
           ;;   Preserve index positions and the output permutation used by all other linklets.
           (define (rewrite datum)
             (match datum
               [`(deserialize-module-path-indexes ',(? vector? indexes) ',order)
                (define anchored
                  (for/vector ([entry (in-vector indexes)])
                    (match entry
                      [(vector spec)
                       (define target (hash-ref resolutions spec #f))
                       (cond [target
                              (set! changed? #t)
                              (vector (artifact-import-path target))]
                             [else entry])]
                      [_ entry])))
                `(deserialize-module-path-indexes ',anchored ',order)]
               [(? pair?) (cons (rewrite (car datum)) (rewrite (cdr datum)))]
               [_ datum]))
           (define rewritten (and datum (rewrite datum)))
           (if changed?
               (hash->linklet-bundle
                (hash-set entries 'data
                  (parameterize ([current-compile-target-machine #f]) (compile-linklet rewritten))))
               value)]
          [(symbol? key) (visit value (append children (list key)))]
          [else value])))))
  (visit directory '()))

(define-runtime-path recovery-root ".")

;; report-module-path-indexes : report? -> vector?
;;   Preserve canonical import identities without publishing a private report.
(define (report-module-path-indexes report)
  (define indexes #f)
  (webify-module-report/map-module-path-indexes report (lambda (v) (set! indexes v) v))
  (unless indexes (error 'expansion-artifact "compiled module has no module path indexes"))
  indexes)

;; recover-binding-map : list? list? symbol? -> hash?
;;   Reconnect serialized export names to their recovered symbol identities.
(define (recover-binding-map exports bindings id)
  ;; Reading a manifest interns its symbol keys. Schemifying a compiled linklet
  ;; can instead produce uninterned export symbols, including contract wrappers.
  ;; Match only unique external names; internal definitions keep their identity.
  (define saved (make-hash))
  (for ([row (in-list bindings)])
    (hash-update! saved (symbol->string (car row)) (lambda (rows) (cons row rows)) '()))
  (define actual (make-hash))
  (for ([export (in-list exports)])
    (define external (if (pair? export) (cadr export) export))
    (hash-update! actual (symbol->string external)
                  (lambda (names) (if (memq external names) names (cons external names))) '()))
  (define names (make-hasheq bindings))
  (for ([(text symbols) (in-hash actual)])
    (define rows (hash-ref saved text '()))
    (unless (pair? rows)
      (error 'expansion-artifact "missing recovered export binding: ~a in ~a; republish the module" text id))
    (unless (and (= (length symbols) 1) (= (length rows) 1))
      (error 'expansion-artifact "ambiguous recovered export binding: ~a in ~a; republish the module" text id))
    (hash-set! names (car symbols) (cdar rows)))
  names)

;; recover-expansion-artifact : path-string? (listof path-string?) -> (values report? hash? hash?)
;;   Recover one code phase from a validated directory, without evaluating user code.
(define (recover-expansion-artifact interface interfaces #:cache-directory [cache-directory #f]) ; Default: no report cache.
  (define started (current-inexact-milliseconds))
  (define interface-cache (or (current-expansion-interface-cache) (make-hash)))
  ;; read-interface : path-string? -> hash?
  ;;   Reuse validated manifests while retaining fresh content checks on recovery.
  (define (read-interface path) (read-expansion-interface path #:cache interface-cache))
  (define d (read-interface interface))
  (define id (hash-ref d 'id))
  (define paths (make-hasheq))
  (define catalog
    (for/fold ([catalog (hasheq)]) ([path (in-list (cons interface interfaces))])
      (define entry (read-interface path))
      (define name (hash-ref entry 'id))
      (when (and (hash-has-key? catalog name) (not (equal? entry (hash-ref catalog name))))
        (error 'expansion-artifact "conflicting expansion identity: ~a" name))
      (hash-set! paths name path)
      (hash-set catalog name entry)))
  (define digests (or (current-expansion-host-digests) (make-hash)))
  (define directories (make-hash))
  (define fingerprints (make-hash))
  ;; digest : path-string? -> (or/c string? #f)
  ;;   Validate host and package bytes before accepting a recovery cache hit.
  (define (digest path)
    (hash-ref! digests path (lambda () (and (file-exists? path) (artifact-file-digest path)))))
  (for ([(name entry) (in-hash catalog)])
    (define binary (expansion-binary-path (hash-ref paths name) entry))
    (unless (equal? (hash-ref! directories binary (lambda () (artifact-file-digest binary))) (hash-ref entry 'directory-hash))
      (error 'expansion-artifact "expansion directory digest mismatch: ~a" name))
    (for ([input (in-list (hash-ref entry 'host-inputs))])
      (unless (equal? (digest (car input)) (cadr input))
        (error 'expansion-artifact "installed host expansion inputs changed: rebuild ~a" name)))
    (for ([member (in-list (hash-ref entry 'family-members (list name)))])
      (unless (and (hash-has-key? catalog member)
                   (equal? (hash-ref (hash-ref catalog member) 'directory-hash) (hash-ref entry 'directory-hash)))
        (error 'expansion-artifact "incomplete or mixed published module family: ~a" name)))
    (unless (equal? (hash-ref entry 'dependency-key) (phase-dependency-key (hash-ref entry 'requires) catalog 1 '() fingerprints))
      (error 'expansion-artifact "stale published expansion; rebuild package containing ~a" name)))
  (define key
    (artifact-digest
     (list 'recovery 1 (expansion-host-identity) (hash-ref d 'directory-hash) id (hash-ref d 'binding-map)
           (hash-ref d 'module-path-indexes #f) (expansion-runtime-exports d)
           (hash-ref d 'unavailable-runtime-exports)
           (hash-ref d 'unavailable-runtime-imports)
           (hash-ref d 'phase-code-hashes #f) (hash-ref d 'phase-metadata-hash #f)
           (hash-ref d 'source-location-base #f)
           (sort (hash-keys catalog) symbol<?)
           (for/list ([file '("expansion-artifact.rkt" "opaque-module-extraction.rkt" "driver.rkt"
                              "module-artifact.rkt" "module-phase.rkt" "webify/faslable-linklet.rkt"
                              "webify/module-extractor.rkt" "webify/module-extractor-spike.rkt"
                              "webify/handler-normalization.rkt")])
             (artifact-file-digest (build-path recovery-root file))))))
  (define cache-file (and cache-directory (build-path cache-directory (string-append key ".rktd"))))
  (define cached
    (and cache-file (file-exists? cache-file)
         (with-handlers ([exn:fail? (lambda (_) #f)])
           (match (call-with-input-file cache-file read)
             [(list (== key) hash datum)
              (and (equal? hash (artifact-digest datum)) (cache-datum->provider-report datum))]
             [_ #f]))))
  (define report
    (or cached
        (let ()
          ;; This lexical context decodes relative syntax source locations. It
          ;; does not resolve, load, or test the existence of any producer file.
          (define location-base (and (hash-ref d 'source-location-base #f)
                                     (string->path (hash-ref d 'source-location-base))))
          (define compiled (parameterize ([read-accept-compiled #t]
                                          [current-load-relative-directory location-base])
                             (call-with-input-file (expansion-binary-path interface d) read)))
          (unless (linklet-directory? compiled) (error 'expansion-artifact "expected a machine-independent linklet directory"))
          (define base (module-id-base id))
          (define raw
            (parameterize ([current-load-relative-directory location-base]
                           [current-write-relative-directory location-base])
              (compiled-module->extractor-spike 'expansion-artifact base compiled #:submodule-path (module-id-submodules id))))
          (define localized
            (cond [(hash-ref d 'module-path-indexes #f)
                   => (lambda (indexes) (webify-module-report/map-module-path-indexes raw (lambda (_) indexes)))]
                  [else
                   ;; Legacy directories can be recovered when their relative MPIs
                   ;; still map exactly to the published fingerprints. Never guess
                   ;; unresolved producer-specific absolute paths.
                   (define root (build-path (find-system-path 'temp-dir) "webracket-recovery-identities"))
                   (define known
                     (for/hash ([name (in-hash-keys catalog)])
                       (values (module-id-name (build-path root (format "~a.rkt" (module-id-file name))) name)
                               (module-id-base name))))
                   (define aliases
                     (for*/hasheq ([(name entry) (in-hash catalog)]
                                   [alias (in-list (cons (module-id-base name) (hash-ref entry 'module-paths)))])
                       (values alias (build-path root (format "~a.rkt" (module-id-file name))))))
                   (localize-artifact-report raw (build-path root (format "~a.rkt" (module-id-file id)))
                                             base (module-compiled-name compiled) known aliases)]))
          (define entries
            (for/list ([entry (in-list (webify-module-report-bundle-entries localized))]
                        #:when (webify-module-bundle-entry-datum entry))
              (list (webify-module-bundle-entry-key entry) (webify-module-bundle-entry-datum entry))))
          (unless (and (equal? (hash-ref d 'phase-metadata-hash #f)
                              (artifact-digest (list (filter (lambda (e) (not (exact-integer? (car e)))) entries)
                                                     (hash-ref d 'host-inputs))))
                       (equal? (hash-ref d 'phase-code-hashes #f)
                               (for/list ([entry (in-list entries)] #:when (exact-integer? (car entry)))
                                 (list (car entry) (artifact-digest (cadr entry))))))
            (error 'expansion-artifact "compiled directory metadata cannot be recovered exactly; republish ~a" id))
          (define selected
            (webify-module-report/select-phase localized (module-id-phase id) id
              (lambda (owner phase) (if (hash-has-key? catalog owner) (module-phase-id owner phase) owner))))
          (module-report-with-metadata
           (module-report-with-metadata
            (module-report-with-metadata
             (normalize-module-report-exports selected
               (recover-binding-map (webify-module-report-phase0-exports selected) (hash-ref d 'binding-map) id))
             'core-imports (hash-ref d 'core-imports '()))
            'runtime-provider-imports (hash-ref d 'runtime-provider-imports '()))
           'opaque-interface (expansion-runtime-exports d)))))
  (unless (or cached (not cache-file))
    (make-directory* cache-directory)
    (define datum (provider-report->cache-datum report))
    (define temporary (make-temporary-file ".recovery-~a" #f cache-directory))
    (call-with-output-file temporary (lambda (out) (write (list key (artifact-digest datum) datum) out)) #:exists 'replace)
    (rename-file-or-directory temporary cache-file #t))
  (values report d
          (hasheq 'expansionInterface (path->string (path->complete-path interface)) 'expansions 0 'expansionMilliseconds 0
                  'recoveries (if cached 0 1) 'recoveryCacheHit (and cached #t) 'recoveryKey key
                  'recoveryMilliseconds (- (current-inexact-milliseconds) started)
                  'reportHash (artifact-digest (provider-report->cache-datum report))
                  'expansionBytes (file-size (expansion-binary-path interface d)) 'expansionInterfaceBytes (file-size interface))))

;; localize-artifact-report : report? path? symbol? symbol? hash? hash? [hash?] -> report?
;;   Resolve serialized MPIs with their native self/submodule context intact.
(define (localize-artifact-report report source id root-name known aliases [artifact-paths (hasheq)]) ; Default: no explicit artifact references.
  (define localized
    (webify-module-report/map-module-path-indexes report
      (lambda (indexes)
        (define origins (make-hasheqv))
        (for/vector ([entry (in-vector indexes)] [i (in-naturals)])
          (match entry
            [(box name)
             (define head (if (pair? name) (car name) name))
             (when (and (symbol? head)
                        (member (symbol->string head) (list (symbol->string root-name) "expanded module" "self")))
               (define children (if (pair? name) (cdr name) (if (eq? name 'self) (module-id-submodules id) '())))
               (hash-set! origins i (module-path-index-join (if (null? children) source `(submod (file ,(path->string source)) ,@children)) #f)))
             entry]
            [(or (vector (? module-path? spec)) (vector (? module-path? spec) (? exact-nonnegative-integer?)))
             (define parent (and (= (vector-length entry) 2) (hash-ref origins (vector-ref entry 1) #f)))
             (define artifact (artifact-import-id spec))
             (define artifact-name (and artifact (hash-ref artifact-paths artifact #f)))
             (define relocated-spec
               (cond
                 [artifact-name
                  ;; Later MPIs can be relative to this import, including a
                  ;; macro's private parent or sibling submodule. Preserve the
                  ;; logical file base as well as the direct canonical identity.
                  (define file `(file ,(path->string (module-name-file artifact-name))))
                  (define children (module-name-submodules artifact-name))
                  (if (null? children) file `(submod ,file ,@children))]
                 [else
                  (match spec
                    [`(submod ,base ,children ...)
                     (define file (hash-ref aliases (module-path-compile-stub-name base) #f))
                     (if file `(submod (file ,(path->string (module-name-file file))) ,@children) spec)]
                    [_ spec])]))
             (define mpi (and (or (= (vector-length entry) 1) parent) (module-path-index-join relocated-spec parent)))
             (when mpi (hash-set! origins i mpi))
             (define target
               (or (hash-ref aliases (module-path-compile-stub-name spec) #f)
                   (and mpi (with-handlers ([exn:fail? (lambda (_) #f)])
                              (module-name-normalize (resolve-module-path-index mpi source))))))
             (define name
               (or artifact (hash-ref known target #f)
                   (with-handlers ([exn:fail? (lambda (_) #f)]) (installed-module-name target))))
             (if (and name (not (eq? name id))) (vector name) entry)]
            [_ entry])))))
  (webify-module-report/rename localized id))

(module+ test
  (require rackunit)

  (test-case "recovery reconnects generated exports without interning internal bindings"
    (define external (string->uninterned-symbol "answer.4"))
    (define internal (string->uninterned-symbol "answer.4"))
    (define names
      (recover-binding-map `((,internal ,external) plain)
                           '((answer.4 . canonical-answer) (plain . public-plain)) 'fixture))
    (check-eq? (hash-ref names external) 'canonical-answer)
    (check-eq? (hash-ref names 'plain) 'public-plain)
    (check-false (hash-has-key? names internal))
    (check-false (symbol-interned? external)))

  (test-case "recovery rejects ambiguous external identities and serialized mappings"
    (define one (string->uninterned-symbol "same"))
    (define two (string->uninterned-symbol "same"))
    (check-exn #rx"ambiguous recovered export binding"
      (lambda () (recover-binding-map (list one two) '((same . canonical)) 'fixture)))
    (check-exn #rx"ambiguous recovered export binding"
      (lambda () (recover-binding-map (list one) '((same . first) (same . second)) 'fixture))))

  (test-case "recovery rejects an export missing from the published binding map"
    (check-exn #rx"missing recovered export binding"
      (lambda () (recover-binding-map '(missing) '() 'fixture)))))
