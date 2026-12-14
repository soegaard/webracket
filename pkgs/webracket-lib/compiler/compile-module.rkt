#lang racket

;; Experimental artifact compiler. Core, provider, and user-module preparation
;; are separate operations; consumers use declarations and optional expansion artifacts. The
;; earlier profile-based prepare-runtime command remains available for v1 files.
(provide prepare-module-runtime prepare-module-core compile-module-artifact compile-module-protocol compile-published-module
         compiler-identity call-with-artifact-config current-artifact-compiler-key current-artifact-core-abi-checks
         current-module-compilation-submit emit-prepared-module-unit!)
(require json racket/hash "private/wasm-sections.rkt"
         "cli-lib.rkt" "driver.rkt" "module-artifact.rkt"
         "core-interface.rkt"
         (only-in "assembler.rkt" wat->wasm)
         "opaque-module-extraction.rkt"
         "expansion-artifact.rkt"
         (only-in "separate-modules.rkt" validate-runtime-source!)
         (only-in "private/browser-options.rkt" set-browser-mode!)
         (only-in "private/parameters.rkt" current-module-unit-interface current-runtime-cache-dir)
         "webify/module-composer.rkt" "webify/module-registry.rkt"
         "webify/module-input.rkt" "webify/module-extractor.rkt"
         (only-in "webify/handler-normalization.rkt" linklet-free-variables)
         "webify/module-protocol.rkt"
         (only-in "webify/module-extractor-spike.rkt" webify-module-syntax-literal-input))

;; The build driver scopes this to one validated configuration and compiler snapshot.
(define current-artifact-compiler-key (make-parameter #f))

;; Keys are validated, immutable descriptors returned by the scoped interface cache.
(define current-artifact-core-abi-checks (make-parameter #f))

;; A build coordinator may queue emission after preparing all declarations.
;; The callback receives immutable worker input and a coordinator-only finalizer.
(define current-module-compilation-submit (make-parameter #f))

;; emit-prepared-module-unit! : hash? -> hash?
;;   Emit one prepared unit without expansion, discovery, or shared publication.
(define (emit-prepared-module-unit! job)
  (define cfg (datum->compile-config (hash-ref job 'config)))
  (define runtime (hash-ref job 'runtime))
  (define start (current-inexact-milliseconds))
  (define-values (binary timings)
    (call-with-artifact-config cfg
      (lambda ()
        (emit-unit! cfg (string->path (hash-ref job 'directory))
                    (hash-ref job 'forms) (hash-ref job 'imports) (hash-ref job 'exports)
                    (hash-ref job 'descriptor) #t
                    #:binding-roles (hash-ref job 'binding-roles (hasheq))
                    #:observer (lambda (program _) (check-core-imports! program runtime))))))
  (hasheq 'binary (path->string binary) 'timings timings
          'emissionMilliseconds (- (current-inexact-milliseconds) start)))

;; artifact-import-hints : list? hash? list? [#:required? boolean?] -> list?
;;   Preserve compiled import owners verified against published native bindings.
(define (artifact-import-hints imports catalog overrides #:required? [required? #f]) ; Default: omit missing hints before normalization.
  (define owners (make-hasheq))
  ;; export-names : symbol? pair? -> hash?
  ;;   Preserve published native spellings across serialized symbol identities.
  (define (export-names owner item)
    (hash-ref! owners owner
      (lambda ()
        (define descriptor (cdr item))
        (define names
          (if (hash-has-key? descriptor 'binding-map)
              (append (map car (hash-ref descriptor 'binding-map))
                      (map car (hash-ref descriptor 'public-exports)))
              (map car (hash-ref descriptor 'exports))))
        (for/hash ([name (in-list names)]) (values (symbol->string name) name)))))
  (define selected-overrides
    (for/list ([row (in-list overrides)])
      (match-define (list local owner binding) row)
      (cond
        [(eq? owner 'webracket/contract)
         ;; Contract erasure deliberately maps private contract workers to
         ;; erased adapter procedures. Validate that explicit policy against
         ;; published exports; native workers still require exact identities.
         (define item (hash-ref catalog owner (lambda () (error 'compile-module "missing erased contract artifact"))))
         (list local owner (webify-module-dependency-export-ref
                            'compile-module owner (hash-values (export-names owner item)) binding))]
        [else row])))
  (define known (for/hasheq ([row (in-list selected-overrides)]) (values (car row) #t)))
  (append
   selected-overrides
   (filter
    values
    (for/list ([row (in-list imports)] #:unless (hash-has-key? known (car row)))
      (match-define (list local owner binding) row)
      (define item (hash-ref catalog owner #f))
      (and item
           (let ([exports (export-names owner item)])
             ;; Compare exact published names. Generated-suffix matching could
             ;; merge distinct private helpers or contract-wrapper bindings.
             (define export (hash-ref exports (symbol->string binding) #f))
             (when (and required? (not export))
               (error 'compile-module
                      "published artifact lacks exact native binding ~a from ~a (import ~a); rebuild the provider"
                      binding owner local))
             (and export (list local owner export))))))))

;; check-artifact-import-bindings! : list? list? hash? list? -> void?
;;   Reject generated-name fallbacks for live imports with published binding ownership.
(define (check-artifact-import-bindings! original resolved catalog overrides)
  (define actual (for/hash ([row (in-list resolved)]) (values (symbol->string (car row)) row)))
  ;; Handler normalization may erase imports entirely. Validate only those
  ;; that survive, including explicit core and runtime-provider substitutions.
  ;; retained? : list? -> boolean?
  ;;   Check whether a published import remains in the normalized input.
  (define (retained? row) (hash-has-key? actual (symbol->string (car row))))
  (define expected
    (artifact-import-hints (filter retained? original) catalog (filter retained? overrides) #:required? #t))
  (for ([row (in-list expected)])
    (define selected (hash-ref actual (symbol->string (car row))))
    (unless (and (eq? (cadr row) (cadr selected))
                 (string=? (symbol->string (caddr row)) (symbol->string (caddr selected))))
      (error 'compile-module "native import binding changed during resolution: ~s became ~s" row selected))))

;; compiler-identity : webracket-compile-config? -> string?
;;   Fingerprint code-generation inputs, separately from the v2 semantic core ABI.
(define (compiler-identity cfg #:independent? [independent? #f]
                           #:implementation-root [implementation-root webracket-root]) ; Default: this installation, legacy identity.
  (if (and independent? (current-artifact-compiler-key) (equal? implementation-root webracket-root))
      (current-artifact-compiler-key)
      (compute-compiler-identity cfg independent? implementation-root)))

;; compute-compiler-identity : config? boolean? path? -> string?
;;   Compute the complete code-generation fingerprint once per build session.
(define (compute-compiler-identity cfg independent? implementation-root)
  ;; Relative names keep the identity stable when an identical installation
  ;; moves. Only the legacy bundle mode folds provider bodies into this identity.
  (define compiler-root (simplify-path implementation-root))
  (define implementation
    (sort
     (for*/list ([package (if independent? '("webracket-lib") '("webracket-lib" "webracket"))]
                 [file (in-list (find-files
                                 (lambda (path)
                                   (and (file-exists? path)
                                        (member (path-get-extension path) '(#".rkt" #".rktl" #".js"))))
                                 (build-path compiler-root "pkgs" package)))]
                 #:unless (and independent?
                               (equal? (simplify-path file)
                                       (build-path compiler-root "pkgs/webracket-lib/compiler/webify/module-protocol.rkt"))))
       (list (path->string (find-relative-path compiler-root file))
             (artifact-file-digest file)))
     string<? #:key car))
  (artifact-digest
   (list 'artifact-compiler 1 (version) implementation
         (webracket-compile-config-browser cfg)
         (webracket-compile-config-debug-allocations? cfg)
         (webracket-compile-config-debug-procedures? cfg)
         (for/list ([entry (in-list (compile-config->datum cfg))]
                     #:when (memq (car entry)
                                  '(enable-simplify? letrec-strategy
                                    tree-shake? strip-wasm-names? print-top-level-results?
                                    internal-bind-treelist-debug-shape?
                                    internal-bind-immutable-hash-debug-shape?)))
           entry)
         (artifact-ffi-interface cfg))))

;; artifact-ffi-interface : config? -> list?
;;   Bind the host conversion declarations, without provider implementations.
(define (artifact-ffi-interface cfg)
  (for/list ([file (in-list (merged-ffi-files 'compile-module
                                             (webracket-compile-config-browser cfg)
                                             (webracket-compile-config-ffi-files cfg)))])
    (artifact-file-digest file)))

;; call-with-artifact-config : config? (-> any/c) -> any/c
;;   Scope host compilation caches and provider substitution to this operation.
(define (call-with-artifact-config cfg thunk)
  (set-browser-mode! (webracket-compile-config-browser cfg))
  (parameterize ([current-provider-cache-dir
                  (path->complete-path (or (webracket-compile-config-provider-cache-dir cfg)
                                          (current-provider-cache-dir)))]
                 [current-runtime-cache-dir
                  (and (webracket-compile-config-runtime-provider-cache-dir cfg)
                       (path->complete-path (webracket-compile-config-runtime-provider-cache-dir cfg)))]
                 [current-webracket/base-provider-substitutions?
                  (webracket-compile-config-provider-substitutions? cfg)])
    (thunk)))

;; emit-unit! : config? path? list? hash? hash? hash? boolean? -> (values path? any/c)
;;   Lowered forms compile once; application artifacts never assemble a core.
(define (emit-unit! cfg directory forms imports exports descriptor artifact-only?
                    #:observer [observer (lambda _ (void))]
                    #:binding-roles [roles (hasheq)] ; Internal generated-binding roles; default: none.
                    #:core-only? [core-only? #f]) ; Default: assemble a reusable unit.
  (make-directory* directory)
  (define source (build-path directory "unit.rkt"))
  (call-with-output-file source
    (lambda (out)
      (displayln "#lang webracket" out)
      (for ([form (in-list forms)]) (write form out) (newline out))
      (displayln "(void)" out)) #:exists 'truncate/replace)
  (define unit-cfg
    (struct-copy webracket-compile-config cfg
      [source-filename (path->string source)] [dest-dir (path->string directory)]
      [wat-filename #f] [wasm-filename #f] [host-filename #f] [run-after #f]
      [stdlib? #f] [stdlib-io-format-provider? #f]
      [expander-read-provider? #f] [expander-read-syntax-provider? #f]
      [webracket-module-bridge? #f] [frontend-cache? #f]
      [closed-world? #f] ; Only the final linker sees the complete application.
      [split-runtime? #t] [split-runtime-core-only? #f]
      [split-runtime-provider-runtime? #f] [split-runtime-provider-module? #f]
      [split-runtime-cache-reference? #f] [split-runtime-core-url #f]
      [split-runtime-ffi-module? #f] [split-runtime-ffi-module-explicit? #t]
      [compiled-output-cache-max-bytes 0] [compiled-output-cache-max-entries 0]))
  (define stage-timings #f)
  (define-values (status timings _paths)
    (parameterize ([current-module-unit-interface
                    (hasheq 'imports imports 'exports exports
                            'binding-roles roles
                            'initializer? (if artifact-only? 'reusable #t)
                            'artifact-only? artifact-only?
                            'observer observer 'core-only? core-only?
                            'timings-observer (lambda (value) (set! stage-timings value))
                            'fingerprint (artifact-interface-hash descriptor))])
      (run-webracket-compile unit-cfg)))
  (unless (zero? status) (error 'compile-module "unit compilation failed"))
  (values (build-path directory "unit.wasm") stage-timings))

;; lower-inputs : (listof webify-module-linklet-input?) [#:binding-roles (or/c hash? #f)] -> list?
;;   Preserve separate module cells while lowering only owned implementations.
(define (lower-inputs inputs #:binding-roles [roles #f]) ; Default: do not collect internal roles.
  (parameterize ([current-composer-primitive-import-cell-overrides (module-composer-primitive-overrides)])
    (for/list ([input (in-list inputs)])
      (webify-lower-independent-linklet
       (webify-linklet-slice-spec (webify-module-linklet-input-name input)
                                 (webify-module-linklet-input-linklet input)
                                 (webify-module-linklet-input-imports input))
       #:binding-roles roles))))

;; save-report! : path? hash? -> hash?
;;   Keep operation timings separate from the portable public interface.
(define (save-report! path report)
  (call-with-output-file path (lambda (out) (write-json report out) (newline out))
                         #:exists 'truncate/replace)
  report)

;; prepare-module-core : config? -> hash?
;;   Prepare only the shared core and its typed ABI, without a provider profile.
(define (prepare-module-core cfg)
  (define started (current-inexact-milliseconds))
  (define directory (path->complete-path (webracket-compile-config-dest-dir cfg)))
  (define target (if (webracket-compile-config-browser cfg) 'browser 'node))
  (define core #f)
  (define program #f)
  (define begin-assembly #f)
  (call-with-artifact-config
   cfg
   (lambda ()
     (emit-unit! cfg (build-path directory ".core-build") '() (hasheq) (hasheq)
                 (hasheq 'version 2 'kind 'core 'id 'core 'target target 'runtime-abi "pending" 'exports '()) #t
                 #:core-only? #t
                 #:observer (lambda (unit force-core) (set! program unit) (set! core (force-core))))))
  (define boundary (hash-set (core-interface-boundary core #:program program)
                             'ffi-declarations (artifact-ffi-interface cfg)))
  (define abi (core-interface-abi boundary target))
  (define binary (build-path directory "core.wasm"))
  (set! begin-assembly (current-inexact-milliseconds))
  (unless (wat->wasm
           `(module ,@(cdr core)
                    (global $artifact-core-abi (export ,(string-append "webracket:core-abi:1:" abi))
                            i32 (i32.const 1)))
           #:wat (build-path directory ".core-build/core.wat") #:wasm binary)
    (error 'prepare-core "core assembly failed"))
  (when (webracket-compile-config-strip-wasm-names? cfg)
    (strip-wasm-name-section! binary))
  (define end-assembly (current-inexact-milliseconds))
  (define interface (build-path directory "core.wri"))
  (write-module-interface! interface
                           (hasheq 'version 2 'kind 'core 'id 'core 'target target
                                   'runtime-abi abi 'boundary boundary 'exports '()
                                   'wasm "core.wasm" 'wasm-hash (artifact-file-digest binary)))
  (save-report! (build-path directory "prepare.json")
                (hasheq 'operation "prepare-core" 'interface (path->string interface) 'coreABI abi
                        'milliseconds (- (current-inexact-milliseconds) started)
                        'compileMilliseconds (- begin-assembly started)
                        'assemblyMilliseconds (- end-assembly begin-assembly)
                        'coreBytes (file-size binary) 'interfaceBytes (file-size interface))))

;; compile-module-protocol : config? path-string? -> hash?
;;   Publish the synthetic module protocol as an ordinary standalone provider.
(define (compile-module-protocol cfg runtime-path)
  (define started (current-inexact-milliseconds))
  (define core (read-module-interface runtime-path))
  (unless (eq? (hash-ref core 'kind) 'core) (error 'compile-protocol "expected a core interface"))
  (unless (eq? (hash-ref core 'target) (if (webracket-compile-config-browser cfg) 'browser 'node))
    (error 'compile-protocol "core target mismatch"))
  (unless (equal? (artifact-ffi-interface cfg) (hash-ref (hash-ref core 'boundary) 'ffi-declarations))
    (error 'compile-protocol "core host/FFI interface mismatch"))
  (define directory (path->complete-path (webracket-compile-config-dest-dir cfg)))
  (define id webify-module-protocol-name)
  (define public (for/list ([name (in-list (caddr webify-module-protocol-linklet))]) (list name id name)))
  (define descriptor (hasheq 'version 2 'kind 'provider 'id id 'target (hash-ref core 'target)
                             'runtime-abi (hash-ref core 'runtime-abi) 'exports public 'imports '()
                             'requirements '() 'initializations '() 'module-paths '()
                             'wasm "module-protocol.wasm"))
  (define-values (binary timings)
    (call-with-artifact-config
     cfg
     (lambda ()
       (define roles (make-hasheq))
       (define forms (lower-inputs (list webify-module-protocol-input) #:binding-roles roles))
       (emit-unit! cfg (build-path directory ".build") forms
                   (hasheq)
                   (for/hasheq ([row (in-list public)])
                     (define cell (webify-module-cell-id id (car row)))
                     (values cell (symbol->string cell)))
                   descriptor #t #:binding-roles roles
                   #:observer (lambda (program _) (check-core-imports! program core))))))
  (materialize-artifact! binary (build-path directory "module-protocol.wasm"))
  (define interface (build-path directory "module-protocol.wri"))
  (write-module-interface! interface (hash-set descriptor 'wasm-hash (artifact-file-digest binary)))
  (save-report! (build-path directory "compile.json")
                (hasheq 'operation "compile-protocol" 'interface (path->string interface)
                        'milliseconds (- (current-inexact-milliseconds) started)
                        'compileMilliseconds (hash-ref timings 'compileMilliseconds)
                        'assemblyMilliseconds (hash-ref timings 'assemblyMilliseconds)
                        'bytes (file-size binary) 'interfaceBytes (file-size interface)
                        'compilations 1 'assemblies 1 'dependencyCompilations 0)))

;; prepare-module-runtime : config? -> hash?
;;   Compile installed providers selected by a profile, excluding the profile body.
(define (prepare-module-runtime cfg)
  (define started (current-inexact-milliseconds))
  (define directory (simplify-path (path->complete-path (webracket-compile-config-dest-dir cfg))))
  (make-directory* directory)
  (call-with-artifact-config
   cfg
   (lambda ()
     (define source (path->complete-path (webracket-compile-config-source-filename cfg)))
     (validate-runtime-source! source)
     (define-values (graph paths) (opaque-file->module-graph+sources source))
     (unless (= (length paths) 1)
       (error 'prepare-runtime "runtime profiles may not depend on application source modules"))
     (define registry (webracket/base-local-module-graph-registry graph))
     (define root (webracket/base-local-module-graph-root graph))
     (define members
       (filter (lambda (name) (not (or (eq? name root)
                                      (equal? name (string->symbol (format "~a:syntax-literals" root))))))
               (webify-module-registry-plan registry (list root))))
     (define inputs
       (for/list ([name (in-list members)])
         (define entry (webify-module-registry-ref registry name))
         (webify-module-linklet-input name (webify-module-registry-entry-linklet entry)
                                     (webify-module-registry-entry-imports entry))))
     (define provider-exports
       (for/list ([input (in-list inputs)])
         (list (webify-module-linklet-input-name input)
               (map (lambda (binding) (if (pair? binding) (cadr binding) binding))
                    (caddr (webify-module-linklet-input-linklet input))))))
     (define exports
       (for*/hasheq ([row (in-list provider-exports)] [binding (in-list (cadr row))])
         (define cell (webify-module-cell-id (car row) (if (pair? binding) (cadr binding) binding)))
         (values cell (symbol->string cell))))
     (define compiler (compiler-identity cfg))
     (define descriptor
       (hasheq 'kind 'runtime 'id 'providers 'runtime-abi compiler 'compiler compiler
               'target (if (webracket-compile-config-browser cfg) 'browser 'node)
               'exports provider-exports 'wasm "providers.wasm" 'core "core.wasm"))
     (define build (build-path directory ".runtime-build" (artifact-interface-hash descriptor)))
     (define roles (make-hasheq))
     (define forms (lower-inputs inputs #:binding-roles roles))
     (define-values (binary _timings)
       (emit-unit! cfg build forms (hasheq) exports descriptor #f #:binding-roles roles))
     (define cores (filter (lambda (p) (regexp-match? #rx"^webracket-runtime-.*[.]wasm$" p))
                           (directory-list build)))
     (unless (= (length cores) 1) (error 'prepare-runtime "expected one shared core: ~a" cores))
     (define core (build-path build (car cores)))
     (materialize-artifact! binary (build-path directory "providers.wasm"))
     (materialize-artifact! core (build-path directory "core.wasm"))
     (define interface (build-path directory "runtime.wri"))
     (write-module-interface! interface
                              (hash-set* descriptor 'wasm-hash (artifact-file-digest binary)
                                         'core-hash (artifact-file-digest core)))
     (save-report! (build-path directory "prepare.json")
                   (hasheq 'operation "prepare-runtime" 'interface (path->string interface)
                           'milliseconds (- (current-inexact-milliseconds) started)
                           'providerBytes (file-size binary) 'coreBytes (file-size core))))))

;; compile-published-module : config? path-string? path-string? (listof path-string?) -> hash?
;;   Compile stored code using expansion and runtime interfaces, without a source file.
(define (compile-published-module cfg expansion runtime interfaces
                                  #:expansion-interfaces [expansion-interfaces '()]
                                  #:cache-directory [cache-directory #f]
                                  #:prepared [prepared #f]
                                  #:initializations [initializations #f]
                                  #:runtime-dependencies [runtime-dependencies void]) ; Defaults: recover here, no persistent cache or scheduler.
  (define started (current-inexact-milliseconds))
  (define-values (report d result)
    (if prepared (apply values prepared)
        (recover-expansion-artifact expansion expansion-interfaces #:cache-directory cache-directory)))
  (define id (hash-ref d 'id))
  (define directory (path->complete-path (webracket-compile-config-dest-dir cfg)))
  (make-directory* directory)
  (define local-interface (build-path directory (file-name-from-path expansion)))
  (for ([from (in-list (list expansion (expansion-binary-path expansion d)))])
    (define to (build-path directory (file-name-from-path from)))
    (unless (and (file-exists? to) (equal? (artifact-file-digest from) (artifact-file-digest to)))
      (copy-file from to #t)))
  (define logical-source (build-path (find-system-path 'temp-dir) "webracket-artifact-inputs"
                                    (format "~a.rkt" (module-id-file id))))
  (define compiled
    (compile-module-artifact
     (struct-copy webracket-compile-config cfg [source-filename (path->string logical-source)])
     id runtime interfaces #:expansion? #t #:module-paths (hash-ref d 'module-paths)
     #:prepared (list report d (hash-set result 'expansionInterface (path->string local-interface)))
     #:initializations initializations #:runtime-dependencies runtime-dependencies))
  (hash-set compiled 'milliseconds (- (current-inexact-milliseconds) started)))

;; compile-module-artifact : config? symbol? path-string? (listof path-string?) -> hash?
;;   Compile one source using dependency interfaces, without dependency Wasm.
(define (compile-module-artifact cfg id runtime-path interface-paths
                                 #:kind [kind 'module]
                                 #:module-paths [module-paths '()]
                                 #:expansion? [expansion? #f]
                                 #:expansion-interfaces [expansion-interfaces '()]
                                 #:prepared [prepared #f]
                                 #:initializations [phase-initializations #f] ; Default: use the expansion manifest's initialization graph.
                                 #:runtime-dependencies [runtime-dependencies void]) ; Defaults: extract here, no scheduling callback.
  (define started (current-inexact-milliseconds))
  (check-module-id! id)
  (define runtime (read-module-interface runtime-path))
  (define independent? (eq? (hash-ref runtime 'kind) 'core))
  (when (and independent?
             (not (and (current-artifact-core-abi-checks) (hash-ref (current-artifact-core-abi-checks) runtime #f))))
    (unless (equal? (core-interface-abi (hash-ref runtime 'boundary) (hash-ref runtime 'target))
                    (hash-ref runtime 'runtime-abi))
      (error 'compile-module "core semantic/type ABI mismatch"))
    (when (current-artifact-core-abi-checks) (hash-set! (current-artifact-core-abi-checks) runtime #t)))
  (when (and independent?
             (not (equal? (artifact-ffi-interface cfg) (hash-ref (hash-ref runtime 'boundary) 'ffi-declarations))))
    (error 'compile-module "core host/FFI interface mismatch"))
  (unless (memq (hash-ref runtime 'kind) '(core runtime))
    (error 'compile-module "expected a prepared runtime interface"))
  (unless (or independent? (equal? (compiler-identity cfg) (hash-ref runtime 'compiler)))
    (error 'compile-module "prepared runtime/compiler ABI mismatch"))
  (unless (eq? (hash-ref runtime 'target) (if (webracket-compile-config-browser cfg) 'browser 'node))
    (error 'compile-module "core target mismatch"))
  (unless (or (eq? kind 'module) (and independent? (eq? kind 'provider)))
    (error 'compile-module "independent providers require a version 2 core interface"))
  (define catalog (module-interface-catalog interface-paths))
  (when (hash-has-key? catalog id) (error 'compile-module "input catalog contains the module being compiled: ~a" id))
  (for ([(dependency item) (in-hash catalog)])
    (unless (and (if independent?
                     (and (memv (hash-ref (cdr item) 'version) '(2 3 4))
                          (memq (hash-ref (cdr item) 'kind) '(module provider)))
                     (eq? (hash-ref (cdr item) 'kind) 'module))
                 (eq? (hash-ref (cdr item) 'target) (hash-ref runtime 'target))
                 (equal? (hash-ref (cdr item) 'runtime-abi) (hash-ref runtime 'runtime-abi)))
      (error 'compile-module "incompatible dependency runtime ABI: ~a" dependency)))
  (define source (simplify-path (path->complete-path (webracket-compile-config-source-filename cfg))))
  (when (and expansion? (not independent?))
    (error 'compile-module "expansion artifacts require a version 2 core interface"))
  (unless expansion? (validate-runtime-source! source #:recursive? #f))
  ;; Logical IDs are project-relative paths without .rkt. Resolve relative file
  ;; requires from the importer's logical directory, independent of its checkout.
  (define logical-root (build-path (find-system-path 'temp-dir) "webracket-logical-module-root"))
  (define logical-source (build-path logical-root (string-append (symbol->string (module-id-file id)) ".rkt")))
  (define id-paths
    (for/hasheq ([dependency (in-list (hash-keys catalog))])
      (define dependency-file
        (build-path logical-root (string-append (symbol->string (module-id-file dependency)) ".rkt")))
      (define path
        (simplify-path (build-path (path-only source)
                                  (find-relative-path (path-only logical-source) dependency-file))))
      (values dependency (module-id-name path dependency))))
  (define path-names
    (hash-set (for/hash ([(dependency path) (in-hash id-paths)]) (values path dependency)) source id))
  (define interfaces
    (for/hash ([(dependency path) (in-hash id-paths)] #:unless expansion?)
      (values path
              (for/list ([row (in-list (hash-ref (cdr (hash-ref catalog dependency)) 'exports))])
                (match-define (list public origin binding) row)
                (define origin-path
                  (if (primitive-module-name? origin) path
                      (hash-ref id-paths origin
                                (lambda () (error 'compile-module "missing re-export origin interface: ~a" origin)))))
                ;; A runtime-only consumer sees the provider's exported cell.
                ;; Its placeholder must not expose a host primitive to folding.
                (list public origin-path (if (primitive-module-name? origin) public binding))))))
  (define collection-interfaces
    (and independent?
         (for*/fold ([names (hasheq)]) ([(dependency item) (in-hash catalog)]
                                       [declared-name (in-list (hash-ref (cdr item) 'module-paths '()))]
                                       [name (in-list
                                              (remove-duplicates
                                               (list declared-name
                                                     (parameterize ([current-webracket/base-provider-substitutions?
                                                                     (webracket-compile-config-provider-substitutions? cfg)])
                                                       (webracket/base-provider-substitute declared-name)))))])
           (when (and (hash-has-key? names name)
                      (not (equal? (hash-ref names name) (hash-ref id-paths dependency))))
             (error 'compile-module "conflicting collection alias: ~a" name))
           (hash-set names name (hash-ref id-paths dependency)))))
  (call-with-artifact-config
   cfg
   (lambda ()
     (define events '())
     (define expansion-result #f)
     (define expansion-descriptor #f)
     (define directory (simplify-path (path->complete-path (webracket-compile-config-dest-dir cfg))))
     (define-values (_root reports _sources)
       (if expansion?
           (let-values ([(report descriptor result)
                         (if prepared (apply values prepared)
                           (compile-expansion-artifact
                            source id directory
                            (append expansion-interfaces
                                    (for/list ([(dependency item) (in-hash catalog)]
                                                #:when (hash-has-key? (cdr item) 'expansion))
                                      (artifact-binary-path (car item) (cdr item) 'expansion)))
                            catalog
                            (for/fold ([names collection-interfaces]) ([name (in-list module-paths)])
                              (hash-set names name source))))])
             (unless (eq? id (hash-ref descriptor 'id))
               (error 'compile-module "prepared expansion identity mismatch"))
             (set! expansion-result result)
             (set! expansion-descriptor descriptor)
             (values id (list report) (list source)))
           (parameterize ([current-opaque-extraction-events '()])
         (begin0
           (opaque-file->module-reports
            source #:interfaces interfaces
            #:module-paths collection-interfaces
            #:path->name (lambda (path)
                           (hash-ref path-names path
                                     (lambda () (error 'compile-module "missing dependency interface: ~a" path))))
            #:provider-interfaces
            (and (not independent?)
                 (for/hasheq ([row (in-list (hash-ref runtime 'exports))])
                   (values (car row) (map (lambda (b) (if (pair? b) (cadr b) b)) (cadr row))))))
           (set! events (reverse (current-opaque-extraction-events)))))))
     (define report (car reports))
     ;; Host-only code phases can remain in an expansion directory without Wasm.
     ;; Diagnose missing runtime phase providers only if this unit is demanded.
     (define unavailable
       (for/first ([entry (in-list (webify-module-report-bundle-entries report))]
                   #:when (eq? (webify-module-bundle-entry-key entry) 'unavailable-phase-imports))
         (webify-module-bundle-entry-datum entry)))
     (when (pair? unavailable)
       (error 'compile-module "shifted host bindings require phase artifacts: ~s in ~a" unavailable id))
     (define public (opaque-report-interface report))
     ;; host-exports : hash? -> list?
     ;;   Resolve native import names before translating to stable runtime cells.
     (define (host-exports descriptor)
       (if (and expansion? (hash-has-key? descriptor 'binding-map))
           (remove-duplicates (append (map car (hash-ref descriptor 'binding-map))
                                       (map car (hash-ref descriptor 'public-exports))
                                       (map car (hash-ref descriptor 'unavailable-runtime-exports '()))))
           (map car (hash-ref descriptor 'exports))))
     (define dependency-exports
       (append (hash-ref runtime 'exports)
               (for/list ([(dependency item) (in-hash catalog)])
                 (list dependency (map car (hash-ref (cdr item) 'exports))))))
     (define host-dependency-exports
       (append (hash-ref runtime 'exports)
               (for/list ([(dependency item) (in-hash catalog)])
                 (list dependency (host-exports (cdr item))))))
     ;; Host re-export declarations retain the defining binding's identity.
     ;; Prefer those canonical owners when resolving generated import names;
     ;; aliases must not appear to be competing definitions of the same cell.
     (define defining-exports
       (append (hash-ref runtime 'exports)
               (for/list ([(dependency item) (in-hash catalog)])
                 (list dependency
                       (if (and expansion? (hash-has-key? (cdr item) 'binding-map))
                           (map car (hash-ref (cdr item) 'binding-map))
                           (for/list ([row (in-list (hash-ref (cdr item) 'exports))]
                                   #:when (and (eq? dependency (cadr row))
                                               (eq? (car row) (caddr row))))
                             (car row)))))))
     (define stx-input (webify-module-syntax-literal-input report))
     (define import-overrides
       (if expansion?
           (append (hash-ref expansion-descriptor 'core-imports '())
                   (hash-ref expansion-descriptor 'runtime-provider-imports '()))
           '()))
     (define host-input
       (webify-module-report->resolved-linklet-input/providers
        report '() #:provider-dependency-exports defining-exports
        #:dependency-exports host-dependency-exports
        #:reflection-hints
        (if expansion?
            (artifact-import-hints
             (webify-module-report-linked-imports report) catalog
             import-overrides)
            '())
        #:module-protocol-dependency webify-module-protocol-dependency))
     (when expansion?
       (check-artifact-import-bindings! (webify-module-report-linked-imports report)
                                       (webify-module-linklet-input-imports host-input) catalog import-overrides))
     (define input
       (webify-module-linklet-input/with-initializations
        (struct-copy webify-module-linklet-input host-input
         [imports
          (for/list ([row (in-list (webify-module-linklet-input-imports host-input))])
            (match-define (list local dependency binding) row)
            (define item (hash-ref catalog dependency #f))
            (define mapping (and expansion? item (assoc binding (hash-ref (cdr item) 'binding-map '()))))
            (list local dependency (if mapping (cdr mapping) binding)))])
        (remove-duplicates (append (or phase-initializations (and expansion-descriptor (hash-ref expansion-descriptor 'runtime-initializations '())) '())
                                           (webify-module-linklet-input-initializations host-input)))))
     ;; Normalization can remove native helper references. Diagnose only the
     ;; bindings still demanded by the selected runtime linklet, never its
     ;; host-only phases or unused re-export declarations.
     (when expansion-descriptor
       (define free (linklet-free-variables (webify-module-linklet-input-linklet input) #:normalized? #t))
       (for ([row (in-list (hash-ref expansion-descriptor 'unavailable-runtime-imports))]
              #:when (memq (car row) free))
         (match-define (list local owner binding phase) row)
         (error 'compile-module "unsupported native runtime binding ~a from ~a at phase ~a in ~a (reference ~a)"
                binding owner phase id local)))
     (for ([row (in-list (webify-module-linklet-input-imports input))])
       (match-define (list local dependency binding) row)
       (define item (hash-ref catalog dependency #f))
       (define unavailable (and item (assoc binding (hash-ref (cdr item) 'unavailable-runtime-exports '()))))
       (when unavailable
         (match-define (list _public owner original phase) unavailable)
         (error 'compile-module "unsupported native runtime binding ~a from ~a at phase ~a in ~a (import ~a from ~a)"
                original owner phase id local dependency)))
     (define inputs (append (if stx-input (list stx-input) '()) (list input)))
     (define owned (map webify-module-linklet-input-name inputs))
     (define aliases
       (for/list ([row (in-list public)]
                   #:unless (and (eq? (cadr row) id) (eq? (car row) (caddr row))))
         (list (webify-module-cell-id id (car row)) (cadr row) (caddr row))))
     (define imported
       (remove-duplicates
        (for/list ([row (in-list (append (append-map webify-module-linklet-input-imports inputs) aliases))]
                    #:unless (or (primitive-module-name? (cadr row)) (memq (cadr row) owned)))
          (cdr row))))
     (define imports
       (for/hasheq ([row (in-list imported)])
         (match-define (list dependency binding) row)
         (define dep-exports (assoc dependency dependency-exports))
         (unless (and dep-exports
                      (member binding (map (lambda (b) (if (pair? b) (cadr b) b)) (cadr dep-exports))))
           (error 'compile-module "missing public export ~a from ~a" binding dependency))
         (define cell (webify-module-cell-id dependency binding))
         (values cell (list (if (hash-has-key? catalog dependency) (format "module/~a" dependency) "providers")
                            (symbol->string cell)))))
     (define initializations
       (remove-duplicates (append (append-map webify-module-linklet-input-initializations inputs)
                                  (map car imported))))
     (runtime-dependencies initializations)
     (define requirements
       (for/list ([dependency (in-list initializations)] #:when (hash-has-key? catalog dependency))
         (list dependency (hash-ref (cdr (hash-ref catalog dependency)) 'interface-hash))))
     (define stem (module-id-stem id))
     (make-directory* directory)
     (define descriptor/base
       (hasheq 'kind kind 'id id 'runtime-abi (hash-ref runtime 'runtime-abi)
               'runtime-interface (hash-ref runtime 'interface-hash)
               'target (hash-ref runtime 'target) 'exports public 'imports imported
               'requirements requirements 'initializations (map car requirements)
               'wasm (string-append stem ".wasm")))
     (define runtime-descriptor
       (if independent?
           (hash-set* (hash-remove descriptor/base 'runtime-interface)
                      'version (cond [(not (zero? (module-id-phase id))) 4] [(null? (module-id-submodules id)) 2] [else 3]) 'module-paths (sort (remove-duplicates module-paths) symbol<?))
           descriptor/base))
     (define descriptor
       (if expansion-result
           (hash-set* runtime-descriptor
                      'expansion (path->string (file-name-from-path (hash-ref expansion-result 'expansionInterface)))
                      'expansion-manifest-hash (hash-ref expansion-descriptor 'manifest-hash)
                      'public-exports (hash-ref expansion-descriptor 'runtime-exports)
                      'hidden-exports (hash-ref expansion-descriptor 'hidden-exports)
                      'native-export-version 1
                      'unavailable-runtime-exports (hash-ref expansion-descriptor 'unavailable-runtime-exports)
                      'binding-map (hash-ref expansion-descriptor 'binding-map))
           runtime-descriptor))
     (define exports
       (for/hasheq ([row (in-list public)])
         (define cell (webify-module-cell-id id (car row)))
         (values cell (symbol->string cell))))
     (define roles (make-hasheq))
     (define forms
       (append (lower-inputs inputs #:binding-roles roles)
               (for/list ([row (in-list aliases)])
                 `(define ,(car row)
                    ,(if (primitive-module-name? (cadr row))
                         `(let ([cell (module-variable-make ',(caddr row))])
                            (module-variable-define! cell ,(caddr row) 'constant)
                            cell)
                         (webify-module-cell-id (cadr row) (caddr row)))))))
     (define interface (build-path directory (string-append stem ".wri")))
     ;; Expansion runs (or validates its host-input cache) before this lookup.
     ;; Thus macro changes invalidate code, but unrelated provider bodies do not.
     (define build-key
       (and independent?
            (artifact-digest (list (compiler-identity cfg #:independent? #t)
                                   (and (not expansion?) (artifact-file-digest source)) forms imports exports
                                   (sort (hash->list roles) symbol<? #:key car)
                                   (artifact-interface-hash descriptor) requirements))))
     (define cached
       (and independent? (file-exists? interface)
            (with-handlers ([exn:fail? (lambda (_) #f)])
              (define previous (read-module-interface interface))
              (and (equal? (hash-ref previous 'build-key #f) build-key)
                   (check-artifact-binary! interface previous) previous))))
     (define base-report
       (hash-union (or expansion-result (hasheq))
         (hasheq 'operation "compile" 'module (symbol->string id)
                 'interface (path->string interface) 'interfaceHash (artifact-interface-hash descriptor)
                 'cacheHit (and cached #t) 'compilations (if cached 0 1)
                 'assemblies (if cached 0 1) 'dependencyCompilations 0
                 'extractionMilliseconds
                 (if expansion-result (hash-ref expansion-result 'expansionMilliseconds)
                     (for/sum ([event (in-list events)] #:when (equal? (hash-ref event 'kind) "extraction"))
                       (hash-ref event 'milliseconds)))
                 'extraction events)))
     ;; finish! : hash? -> hash?
     ;;   Install a validated worker result in the coordinator's private generation.
     (define (finish! result)
       (define binary (string->path (hash-ref result 'binary)))
       (define timings (hash-ref result 'timings))
       (materialize-artifact! binary (build-path directory (hash-ref descriptor 'wasm)))
       (define complete
         (write-module-interface! interface
           (hash-set* descriptor 'wasm-hash (artifact-file-digest binary) 'build-key build-key)))
       (save-report! (build-path directory (string-append stem ".compile.json"))
         (hash-set* base-report 'wasmHash (hash-ref complete 'wasm-hash) 'bytes (file-size binary)
                    'interfaceBytes (file-size interface)
                    'compileMilliseconds (hash-ref timings 'compileMilliseconds)
                    'assemblyMilliseconds (hash-ref timings 'assemblyMilliseconds)
                    'emissionMilliseconds (hash-ref result 'emissionMilliseconds 0)
                    'milliseconds (- (current-inexact-milliseconds) started))))
     (cond
       [(and independent? (not cached) (current-module-compilation-submit))
        ;; This declaration stays private. Its semantic hash is final, but it
        ;; cannot be linked or published until finish! installs the binary hash.
        (write-module-interface! interface (hash-set descriptor 'pending-compilation #t))
        ((current-module-compilation-submit)
         (hasheq 'module (symbol->string id) 'config (compile-config->datum cfg)
                 'directory (path->string (build-path directory (string-append ".build-" stem)))
                 'forms forms 'imports imports 'exports exports 'descriptor descriptor 'runtime runtime
                 'binding-roles (make-immutable-hasheq (hash->list roles)))
         finish!)
        (hash-set* base-report 'pendingCompilation #t 'compileMilliseconds 0 'assemblyMilliseconds 0)]
       [else
        (define-values (binary timings)
          (if cached
              (values (artifact-binary-path interface cached) (hasheq 'compileMilliseconds 0 'assemblyMilliseconds 0))
              (emit-unit! cfg (build-path directory (string-append ".build-" stem))
                          forms imports exports descriptor #t
                          #:binding-roles roles
                          #:observer (lambda (program _) (when independent? (check-core-imports! program runtime))))))
        (finish! (hasheq 'binary (path->string binary) 'timings timings))]))))

(module+ test
  (require rackunit)
  (test-case "native workers cannot resolve to public wrappers with similar names"
    (define worker (gensym 'choose.))
    (define recovered (string->symbol (symbol->string worker)))
    (define imports `((call fixture/provider ,recovered)))
    (define catalog
      (hasheq 'fixture/provider
              (cons #f (hasheq 'binding-map `((,worker . private-worker) (choose . choose))
                              'public-exports '((choose fixture/provider choose))))))
    (check-not-exn
     (lambda () (check-artifact-import-bindings! imports `((call fixture/provider ,worker)) catalog '())))
    (check-exn #rx"native import binding changed"
     (lambda () (check-artifact-import-bindings! imports '((call fixture/provider choose)) catalog '())))
    (define missing
      (hasheq 'fixture/provider (cons #f (hasheq 'binding-map '((choose . choose)) 'public-exports '()))))
    (check-exn #rx"lacks exact native binding.*rebuild the provider"
     (lambda () (check-artifact-import-bindings! imports '((call fixture/provider choose)) missing '())))
    (check-not-exn (lambda () (check-artifact-import-bindings! imports '() missing '())))
    (check-not-exn
     (lambda () (check-artifact-import-bindings! imports '((call #%kernel car)) missing '((call #%kernel car))))))
  (test-case "artifact import owners distinguish public exports and private native names"
    (define catalog
      (hasheq 'fixture/ast
              (cons #f (hasheq 'binding-map '((operator . operator))
                              'public-exports '((operator fixture/ast operator))))
              'fixture/lower
              (cons #f (hasheq 'binding-map '((operator . private-operator)
                                             (helper.1 . private-helper))
                              'public-exports '((lower fixture/lower lower))))))
    (define imports '((accessor fixture/ast operator)
                      (macro-helper fixture/lower operator)
                      (renamed fixture/lower lower)))
    (check-equal? (artifact-import-hints imports catalog '()) imports)
    (check-equal? (artifact-import-hints (reverse imports) catalog '()) (reverse imports))
    (check-equal? (artifact-import-hints '((missing fixture/unknown operator)
                                          (distinct fixture/lower helper.2)) catalog '()) '())
    (check-equal? (artifact-import-hints '((generated fixture/lower helper.1)) catalog '())
                  '((generated fixture/lower helper.1)))
    (check-equal? (artifact-import-hints imports catalog '((accessor #%kernel car)))
                  '((accessor #%kernel car) (macro-helper fixture/lower operator)
                    (renamed fixture/lower lower))))
  (test-case "unproven duplicate exports still report an ambiguity"
    (define report
      (webify-module-report 'fixture/consumer '() '(0) '()
                            '((operator)) '() '(linklet ((operator)) () (operator 1)) #t '()))
    (check-exn #rx"ambiguous"
      (lambda ()
        (webify-module-report->resolved-linklet-input/providers
         report '() #:provider-dependency-exports '((fixture/ast (operator))
                                                   (fixture/lower (operator)))))))
  (test-case "repro: provider body changes are build inputs only for that provider"
    (define root (make-temporary-file "provider-identity-~a" 'directory))
    (define compiler-dir (build-path root "pkgs/webracket-lib"))
    (define provider-dir (build-path root "pkgs/webracket"))
    (make-directory* compiler-dir)
    (make-directory* provider-dir)
    (define compiler-source (build-path compiler-dir "compiler.rkt"))
    (define provider-source (build-path provider-dir "string.rkt"))
    (display-to-file "compiler implementation" compiler-source)
    (display-to-file "(define (predicate x) (and x #t))" provider-source)
    (define cfg (webracket-cli-command-payload (parse-webracket-cli #("--node" "unused.rkt"))))
    (define legacy (compiler-identity cfg #:implementation-root root))
    (define independent (compiler-identity cfg #:independent? #t #:implementation-root root))
    (display-to-file "(define (predicate x) (if x #t #f))" provider-source #:exists 'replace)
    (check-not-equal? legacy (compiler-identity cfg #:implementation-root root))
    (check-equal? independent (compiler-identity cfg #:independent? #t #:implementation-root root))
    ;; The synthetic protocol is also a provider implementation, despite living
    ;; beside the compiler. Its public interface already participates in keys.
    (define protocol-source (build-path compiler-dir "compiler/webify/module-protocol.rkt"))
    (make-directory* (path-only protocol-source))
    (display-to-file "changed protocol implementation" protocol-source)
    (check-equal? independent (compiler-identity cfg #:independent? #t #:implementation-root root))
    (check-not-equal? independent
                      (compiler-identity (struct-copy webracket-compile-config cfg
                                           [strip-wasm-names? (not (webracket-compile-config-strip-wasm-names? cfg))])
                                         #:independent? #t #:implementation-root root))
    (display-to-file "changed compiler implementation" compiler-source #:exists 'replace)
    (check-not-equal? independent (compiler-identity cfg #:independent? #t #:implementation-root root))
    (delete-directory/files root)))

(module+ main
  (define dest #f)
  (define runtime-path #f)
  (define id #f)
  (define interfaces '())
  (define module-paths '())
  (define target "--node")
  (define providers #f)
  (define runtime-cache #f)
  (define expansion? #f)
  (define expansion-interfaces '())
  (define recovery-cache #f)
  (define strip-names? #f)
  (define submodules '())
  (command-line
   #:program "compile-module.rkt"
   #:once-each
   [("--dest") path "Artifact destination" (set! dest path)]
   [("--runtime") path "Prepared runtime interface" (set! runtime-path path)]
   [("--module-id") name "Stable logical identity" (set! id (string->symbol name))]
   [("--node") "Node runtime" (set! target "--node")]
   [("--browser") "Browser runtime" (set! target "--browser")]
   [("--provider-cache-dir") path "Host extraction cache" (set! providers path)]
   [("--runtime-provider-cache-dir") path "Runtime assembly cache" (set! runtime-cache path)]
   [("--expansion") "Publish and consume compiled expansion directories" (set! expansion? #t)]
   [("--recovery-cache") path "Recovered report cache for compile-artifact" (set! recovery-cache path)]
   [("--strip-wasm-names") "Omit the Wasm names section" (set! strip-names? #t)]
   #:multi
   [("--submodule") name "Select a submodule; repeat for nested names (requires expansion artifacts)"
    (set! submodules (append submodules (list (string->symbol name))))]
   [("--module-path") name "Collection import alias for this provider (repeatable)"
    (set! module-paths (cons (string->symbol name) module-paths))]
   [("--interface") path "Dependency interface (repeatable)" (set! interfaces (cons path interfaces))]
   [("--expansion-interface") path "Compile-time dependency interface (repeatable)"
    (set! expansion-interfaces (cons path expansion-interfaces))]
   #:args (command source)
   (unless dest (error 'compile-module "--dest is required"))
   (when (pair? submodules)
     (unless (and id (or expansion? (equal? command "compile-expansion")))
       (error 'compile-module "--submodule requires --module-id and --expansion or compile-expansion"))
     (set! id (module-id (module-id-file id) (append (module-id-submodules id) submodules))))
   (define cfg
     (webracket-cli-command-payload
      (parse-webracket-cli
       (list->vector
        (append (list target "--dest" dest)
                (if strip-names? '("--strip-wasm-names") '())
                (if providers (list "--provider-cache-dir" providers) '())
                (if runtime-cache (list "--runtime-provider-cache-dir" runtime-cache) '())
                (list source))))))
   (define report
     (cond
       [(equal? command "compile-expansion")
        (unless id (error 'compile-module "--module-id is required"))
        (define-values (_report _descriptor result)
          (call-with-artifact-config cfg
           (lambda ()
             (compile-expansion-artifact
              (path->complete-path source) id (path->complete-path dest)
              (reverse expansion-interfaces) (module-interface-catalog (reverse interfaces))
              (for/hasheq ([name (in-list (cons (module-id-file id) module-paths))]) (values name (path->complete-path source)))))))
        (hash-set* result 'operation "compile-expansion" 'milliseconds (hash-ref result 'expansionMilliseconds)
                   'compilations 0 'assemblies 0 'dependencyCompilations 0)]
       [(equal? command "prepare-core") (prepare-module-core cfg)]
       [(equal? command "compile-protocol")
        (unless runtime-path (error 'compile-module "--runtime is required"))
        (compile-module-protocol cfg runtime-path)]
       [(equal? command "prepare-runtime") (prepare-module-runtime cfg)]
       [(equal? command "compile-artifact")
        (unless runtime-path (error 'compile-module "--runtime is required"))
        (when (and id (not (eq? id (hash-ref (read-expansion-interface source) 'id))))
          (error 'compile-module "--module-id does not match expansion interface"))
        (compile-published-module cfg source runtime-path (reverse interfaces)
                                  #:expansion-interfaces (reverse expansion-interfaces)
                                  #:cache-directory recovery-cache)]
       [(member command '("compile" "compile-provider"))
        (unless (and runtime-path id) (error 'compile-module "--runtime and --module-id are required"))
        (define provider? (equal? command "compile-provider"))
        (compile-module-artifact cfg id runtime-path (reverse interfaces)
                                 #:kind (if provider? 'provider 'module)
                                 #:module-paths (if provider? (cons id module-paths) '())
                                 #:expansion? expansion? #:expansion-interfaces (reverse expansion-interfaces))]
       [else (error 'compile-module "expected prepare-core, compile-protocol, compile-provider, compile, compile-expansion, compile-artifact, or prepare-runtime")]))
   (write-json report) (newline)))
