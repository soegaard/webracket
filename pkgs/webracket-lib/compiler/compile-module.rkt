#lang racket

;; Experimental artifact compiler. The compile command consumes one source and
;; declarations only; prepare-runtime is the explicit provider-compilation step.
(provide prepare-module-runtime compile-module-artifact)
(require json
         "cli-lib.rkt" "driver.rkt" "module-artifact.rkt"
         "opaque-module-extraction.rkt"
         (only-in "separate-modules.rkt" validate-runtime-source!)
         (only-in "private/browser-options.rkt" set-browser-mode!)
         (only-in "private/parameters.rkt" current-module-unit-interface current-runtime-cache-dir)
         "webify/module-composer.rkt" "webify/module-registry.rkt"
         "webify/module-input.rkt" "webify/module-extractor.rkt"
         "webify/module-protocol.rkt"
         (only-in "webify/module-extractor-spike.rkt" webify-module-syntax-literal-input))

;; compiler-identity : webracket-compile-config? -> string?
;;   Conservatively bind the cell/type ABI to this compiler and FFI configuration.
(define (compiler-identity cfg)
  ;; Source content and relative names keep the ABI unchanged when an identical
  ;; compiler installation moves or its file timestamps change.
  (define compiler-root (simplify-path webracket-root))
  (define implementation
    (sort
     (for*/list ([package '("webracket-lib" "webracket")]
                 [file (in-list (find-files
                                 (lambda (path)
                                   (and (file-exists? path)
                                        (member (path-get-extension path) '(#".rkt" #".rktl" #".js"))))
                                 (build-path compiler-root "pkgs" package)))])
       (list (path->string (find-relative-path compiler-root file))
             (artifact-file-digest file)))
     string<? #:key car))
  (artifact-digest
   (list 'artifact-compiler 1 (version) implementation
         (webracket-compile-config-browser cfg)
         (webracket-compile-config-debug-allocations? cfg)
         (webracket-compile-config-debug-procedures? cfg)
         (for/list ([file (in-list (merged-ffi-files 'compile-module
                                                    (webracket-compile-config-browser cfg)
                                                    (webracket-compile-config-ffi-files cfg)))])
           (artifact-file-digest file)))))

;; call-with-artifact-config : config? (-> any/c) -> any/c
;;   Scope host compilation caches and provider substitution to this operation.
(define (call-with-artifact-config cfg thunk)
  (set-browser-mode! (webracket-compile-config-browser cfg))
  (parameterize ([current-provider-cache-dir
                  (path->complete-path (webracket-compile-config-provider-cache-dir cfg))]
                 [current-runtime-cache-dir
                  (path->complete-path (webracket-compile-config-runtime-provider-cache-dir cfg))]
                 [current-webracket/base-provider-substitutions?
                  (webracket-compile-config-provider-substitutions? cfg)])
    (thunk)))

;; emit-unit! : config? path? list? hash? hash? hash? boolean? -> (values path? any/c)
;;   Lowered forms compile once; application artifacts never assemble a core.
(define (emit-unit! cfg directory forms imports exports descriptor artifact-only?)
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
      [split-runtime? #t] [split-runtime-core-only? #f]
      [split-runtime-provider-runtime? #f] [split-runtime-provider-module? #f]
      [split-runtime-cache-reference? #f] [split-runtime-core-url #f]
      [split-runtime-ffi-module? #f] [split-runtime-ffi-module-explicit? #t]
      [compiled-output-cache-max-bytes 0] [compiled-output-cache-max-entries 0]))
  (define-values (status timings _paths)
    (parameterize ([current-module-unit-interface
                    (hasheq 'imports imports 'exports exports
                            'initializer? (if artifact-only? 'reusable #t)
                            'artifact-only? artifact-only?
                            'fingerprint (artifact-interface-hash descriptor))])
      (run-webracket-compile unit-cfg)))
  (unless (zero? status) (error 'compile-module "unit compilation failed"))
  (values (build-path directory "unit.wasm") timings))

;; lower-inputs : (listof webify-module-linklet-input?) -> list?
;;   Preserve separate module cells while lowering only owned implementations.
(define (lower-inputs inputs)
  (parameterize ([current-composer-primitive-import-cell-overrides (module-composer-primitive-overrides)])
    (for/list ([input (in-list inputs)])
      (webify-lower-independent-linklet
       (webify-linklet-slice-spec (webify-module-linklet-input-name input)
                                 (webify-module-linklet-input-linklet input)
                                 (webify-module-linklet-input-imports input))))))

;; save-report! : path? hash? -> hash?
;;   Keep operation timings separate from the portable public interface.
(define (save-report! path report)
  (call-with-output-file path (lambda (out) (write-json report out) (newline out))
                         #:exists 'truncate/replace)
  report)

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
     (define-values (binary _timings)
       (emit-unit! cfg build (lower-inputs inputs) (hasheq) exports descriptor #f))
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

;; compile-module-artifact : config? symbol? path-string? (listof path-string?) -> hash?
;;   Compile one source using dependency declarations, never dependency binaries.
(define (compile-module-artifact cfg id runtime-path interface-paths)
  (define started (current-inexact-milliseconds))
  (check-module-id! id)
  (define runtime (read-module-interface runtime-path))
  (unless (eq? (hash-ref runtime 'kind) 'runtime)
    (error 'compile-module "expected a prepared runtime interface"))
  (unless (equal? (compiler-identity cfg) (hash-ref runtime 'compiler))
    (error 'compile-module "prepared runtime/compiler ABI mismatch"))
  (define catalog (module-interface-catalog interface-paths))
  (when (hash-has-key? catalog id) (error 'compile-module "input catalog contains the module being compiled: ~a" id))
  (for ([(dependency item) (in-hash catalog)])
    (unless (and (eq? (hash-ref (cdr item) 'kind) 'module)
                 (equal? (hash-ref (cdr item) 'runtime-abi) (hash-ref runtime 'runtime-abi)))
      (error 'compile-module "incompatible dependency runtime ABI: ~a" dependency)))
  (define source (simplify-path (path->complete-path (webracket-compile-config-source-filename cfg))))
  (validate-runtime-source! source #:recursive? #f)
  ;; Logical IDs are project-relative paths without .rkt. Resolve relative file
  ;; requires from the importer's logical directory, independent of its checkout.
  (define logical-root (build-path (find-system-path 'temp-dir) "webracket-logical-module-root"))
  (define logical-source (build-path logical-root (string-append (symbol->string id) ".rkt")))
  (define id-paths
    (for/hasheq ([dependency (in-list (hash-keys catalog))])
      (values dependency
              (simplify-path
               (build-path (path-only source)
                           (find-relative-path (path-only logical-source)
                                               (build-path logical-root (string-append (symbol->string dependency) ".rkt"))))))))
  (define path-names
    (hash-set (for/hash ([(dependency path) (in-hash id-paths)]) (values path dependency)) source id))
  (define interfaces
    (for/hash ([(dependency path) (in-hash id-paths)])
      (values path
              (for/list ([row (in-list (hash-ref (cdr (hash-ref catalog dependency)) 'exports))])
                (match-define (list public origin binding) row)
                (define origin-path
                  (hash-ref id-paths origin
                            (lambda () (error 'compile-module "missing re-export origin interface: ~a" origin))))
                (list public origin-path binding)))))
  (call-with-artifact-config
   cfg
   (lambda ()
     (define events '())
     (define-values (_root reports _sources)
       (parameterize ([current-opaque-extraction-events '()])
         (begin0
           (opaque-file->module-reports
            source #:interfaces interfaces
            #:path->name (lambda (path)
                           (hash-ref path-names path
                                     (lambda () (error 'compile-module "missing dependency interface: ~a" path))))
            #:provider-interfaces
            (for/hasheq ([row (in-list (hash-ref runtime 'exports))])
              (values (car row) (map (lambda (b) (if (pair? b) (cadr b) b)) (cadr row)))))
           (set! events (reverse (current-opaque-extraction-events))))))
     (define report (car reports))
     (define public (opaque-report-interface report))
     (define dependency-exports
       (append (hash-ref runtime 'exports)
               (for/list ([(dependency item) (in-hash catalog)])
                 (list dependency (map car (hash-ref (cdr item) 'exports))))))
     ;; Host re-export declarations retain the defining binding's identity.
     ;; Prefer those canonical owners when resolving generated import names;
     ;; aliases must not appear to be competing definitions of the same cell.
     (define defining-exports
       (append (hash-ref runtime 'exports)
               (for/list ([(dependency item) (in-hash catalog)])
                 (list dependency
                       (for/list ([row (in-list (hash-ref (cdr item) 'exports))]
                                   #:when (and (eq? dependency (cadr row))
                                               (eq? (car row) (caddr row))))
                         (car row))))))
     (define stx-input (webify-module-syntax-literal-input report))
     (define input
       (webify-module-report->resolved-linklet-input/providers
        report '() #:provider-dependency-exports defining-exports
        #:dependency-exports dependency-exports
        #:module-protocol-dependency webify-module-protocol-dependency))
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
     (define requirements
       (for/list ([dependency (in-list initializations)] #:when (hash-has-key? catalog dependency))
         (list dependency (hash-ref (cdr (hash-ref catalog dependency)) 'interface-hash))))
     (define stem (format "~a-~a" (last (string-split (symbol->string id) "/"))
                          (substring (artifact-digest id) 0 8)))
     (define directory (simplify-path (path->complete-path (webracket-compile-config-dest-dir cfg))))
     (make-directory* directory)
     (define descriptor
       (hasheq 'kind 'module 'id id 'runtime-abi (hash-ref runtime 'runtime-abi)
               'runtime-interface (hash-ref runtime 'interface-hash)
               'target (hash-ref runtime 'target) 'exports public 'imports imported
               'requirements requirements 'initializations (map car requirements)
               'wasm (string-append stem ".wasm")))
     (define exports
       (for/hasheq ([row (in-list public)])
         (define cell (webify-module-cell-id id (car row)))
         (values cell (symbol->string cell))))
     (define-values (binary _timings)
       (emit-unit! cfg (build-path directory (string-append ".build-" stem))
                   (append (lower-inputs inputs)
                           (for/list ([row (in-list aliases)])
                             `(define ,(car row) ,(webify-module-cell-id (cadr row) (caddr row)))))
                   imports exports descriptor #t))
     (materialize-artifact! binary (build-path directory (hash-ref descriptor 'wasm)))
     (define interface (build-path directory (string-append stem ".wri")))
     (define complete
       (write-module-interface! interface (hash-set descriptor 'wasm-hash (artifact-file-digest binary))))
     (save-report! (build-path directory (string-append stem ".compile.json"))
                   (hasheq 'operation "compile" 'module (symbol->string id)
                           'interface (path->string interface) 'interfaceHash (hash-ref complete 'interface-hash)
                           'wasmHash (hash-ref complete 'wasm-hash) 'bytes (file-size binary)
                           'compilations 1 'assemblies 1 'dependencyCompilations 0
                           'milliseconds (- (current-inexact-milliseconds) started)
                           'extraction events)))))

(module+ main
  (define dest #f)
  (define runtime-path #f)
  (define id #f)
  (define interfaces '())
  (define target "--node")
  (define providers #f)
  (define runtime-cache #f)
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
   #:multi
   [("--interface") path "Dependency interface (repeatable)" (set! interfaces (cons path interfaces))]
   #:args (command source)
   (unless dest (error 'compile-module "--dest is required"))
   (define cfg
     (webracket-cli-command-payload
      (parse-webracket-cli
       (list->vector
        (append (list target "--dest" dest)
                (if providers (list "--provider-cache-dir" providers) '())
                (if runtime-cache (list "--runtime-provider-cache-dir" runtime-cache) '())
                (list source))))))
   (define report
     (cond
       [(equal? command "prepare-runtime") (prepare-module-runtime cfg)]
       [(equal? command "compile")
        (unless (and runtime-path id) (error 'compile-module "--runtime and --module-id are required"))
        (compile-module-artifact cfg id runtime-path (reverse interfaces))]
       [else (error 'compile-module "expected prepare-runtime or compile")]))
   (write-json report) (newline)))
