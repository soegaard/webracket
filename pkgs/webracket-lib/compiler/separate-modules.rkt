#lang racket

;; Experimental runtime-only module compiler. Invoke this file with ordinary
;; compiler arguments; the ordinary CLI and its compilation modes are unchanged.
(provide compile-separate-modules validate-runtime-source!)

(require file/sha1
         json
         "cli-lib.rkt"
         "driver.rkt"
         "opaque-module-extraction.rkt"
         (only-in "assembler.rkt" runtime)
         (only-in "private/browser-options.rkt" set-browser-mode!)
         (only-in "private/parameters.rkt"
                  current-module-unit-interface current-runtime-cache-dir)
         "webify/module-composer.rkt"
         "webify/module-registry.rkt"
         "webify/module-extractor.rkt"
         "webify/primitive-modules.rkt"
         (only-in "webify/module-extractor-spike.rkt"
                  webify-module-bundle-entry-key webify-module-bundle-entry-datum))

;; declared-exports : webify-module-report? -> (listof symbol?)
;;   Read the source interface, excluding definitions private to the linklet.
(define (declared-exports report)
  (define metadata
    (for/first ([entry (in-list (webify-module-report-bundle-entries report))]
                #:when (eq? (webify-module-bundle-entry-key entry) 'source-interface))
      (webify-module-bundle-entry-datum entry)))
  (unless metadata
    (error 'separate-modules "missing source interface: ~a"
           (webify-module-report-name report)))
  (unless (null? (cadr metadata))
    (error 'separate-modules "local syntax exports are not supported by the runtime-only prototype: ~a"
           (webify-module-report-name report)))
  (sort (car metadata) symbol<?))

;; validate-runtime-source! : path? [hash?] -> void?
;;   Reject expansion-time forms until the prototype tracks their dependency ABI.
(define (validate-runtime-source! path [seen (make-hash)]
                                  #:recursive? [recursive? #t]) ; Default: validate the source graph.
  (define datum
    (parameterize ([read-accept-reader #t])
      (call-with-input-file path read)))
  ;; walk : any/c -> void?
  ;;   Find unsupported phase forms without treating quoted data as code.
  (define (walk value)
    (match value
      [(list (or 'quote 'quote-syntax) _) (void)]
      [(cons (or 'begin-for-syntax 'for-syntax 'for-template 'for-meta
                 'include 'include-at/relative-to 'include/reader 'include-lib) _)
       (error 'separate-modules "expansion-time dependencies are not supported by the runtime-only prototype: ~a" path)]
      [(cons a d) (walk a) (walk d)]
      [_ (void)]))
  (unless (hash-ref seen path #f)
    (hash-set! seen path #t)
    (walk datum)
    ;; visit-requires : any/c -> void?
    ;;   Check source-visible local dependencies before invoking the expander.
    (define (visit-requires value)
      (match value
        [(list (or 'quote 'quote-syntax) _) (void)]
        [(cons 'require _)
         (for ([dependency (in-list (local-require-form-paths value (path-only path)))])
           (validate-runtime-source! dependency seen))]
        [(cons a d) (visit-requires a) (visit-requires d)]
        [_ (void)]))
    (when recursive? (visit-requires datum))))

;; write-datum! : path? any/c -> void?
;;   Persist a readable build artifact after successful generation.
(define (write-datum! path datum)
  (call-with-output-file path
    (lambda (out) (write datum out) (newline out)) #:exists 'truncate/replace))

;; materialize! : path? path-string? -> void?
;;   Leave an unchanged output binary and its modification time untouched.
(define (materialize! source target)
  (unless (and (file-exists? target)
               (equal? (file->bytes source) (file->bytes target)))
    (copy-file source target #t)))

;; file-digest : path-string? -> string?
;;   Hash the exact bytes of an artifact or compiler input.
(define (file-digest path)
  (call-with-input-file path sha1))

;; canonical-datum : any/c -> any/c
;;   Make cache keys independent of hash-table iteration order.
(define (canonical-datum datum)
  (cond
    [(hash? datum)
     (list 'hash
           (cond [(hash-eq? datum) 'eq] [(hash-eqv? datum) 'eqv]
                 [(hash-equal-always? datum) 'equal-always] [else 'equal])
           (immutable? datum)
           (sort (for/list ([(key value) (in-hash datum)])
                   (list (canonical-datum key) (canonical-datum value)))
                 string<? #:key (lambda (entry) (format "~s" entry))))]
    [(pair? datum) (list 'pair (canonical-datum (car datum)) (canonical-datum (cdr datum)))]
    [(vector? datum) (list 'vector (map canonical-datum (vector->list datum)))]
    [(box? datum) (list 'box (canonical-datum (unbox datum)))]
    [else (list 'atom datum)]))

(module+ test
  (require rackunit)
  ;; Sorting metadata must not make a literal hash indistinguishable from a
  ;; literal association list, or merge hashes with different equality modes.
  (check-not-equal? (canonical-datum '#hash((a . 1))) (canonical-datum '((a 1))))
  (check-not-equal? (canonical-datum '#hash((a . 1))) (canonical-datum '#hasheq((a . 1))))
  (check-not-equal? (canonical-datum '#(#hash((a . 1))))
                    (canonical-datum '#(#hasheq((a . 1)))))
  (check-equal? (canonical-datum (make-hasheq '((a . 1) (b . 2))))
                (canonical-datum (make-hasheq '((b . 2) (a . 1))))))

;; compile-separate-modules : webracket-compile-config? -> hash?
;;   Compile independent runtime modules, cache each binary, and write a loader.
(define (compile-separate-modules cfg)
  (define started (current-inexact-milliseconds))
  (unless (and (webracket-compile-config-split-runtime? cfg)
               (not (webracket-compile-config-split-runtime-core-only? cfg))
               (not (webracket-compile-config-split-runtime-provider-runtime? cfg))
               (not (webracket-compile-config-split-runtime-provider-module? cfg))
               (not (webracket-compile-config-console-bridge? cfg)))
    (error 'separate-modules "prototype requires ordinary split runtime without provider modes or console bridge"))
  (define source (simplify-path (path->complete-path (webracket-compile-config-source-filename cfg))))
  (define output-paths
    (resolve-compilation-output-paths source
     (webracket-compile-config-wat-filename cfg)
     (webracket-compile-config-wasm-filename cfg)
     (webracket-compile-config-host-filename cfg)
     (webracket-compile-config-dest-dir cfg)
     (webracket-compile-config-nodejs cfg)))
  (define out-wasm (simplify-path (path->complete-path (compilation-output-paths-wasm output-paths))))
  (define out-host (simplify-path (path->complete-path (compilation-output-paths-host output-paths))))
  (define out-dir (path-only out-wasm))
  (make-directory* out-dir)
  (define cache-root (build-path out-dir ".separate-module-cache"))
  (set-browser-mode! (webracket-compile-config-browser cfg))
  (validate-runtime-source! source)
  (parameterize ([current-provider-cache-dir
                  (path->complete-path (webracket-compile-config-provider-cache-dir cfg))]
                 [current-runtime-cache-dir
                  (path->complete-path (webracket-compile-config-runtime-provider-cache-dir cfg))]
                 [current-provider-cache-force? (webracket-compile-config-force-provider-cache-refresh? cfg)]
                 [current-provider-cache-verbose? (webracket-compile-config-verbose-mode cfg)]
                 [current-webracket/base-provider-substitutions?
                  (webracket-compile-config-provider-substitutions? cfg)])
    (define extraction-events '())
    (define-values (graph source-paths)
      (parameterize ([current-opaque-extraction-events '()])
        (begin0 (opaque-file->module-graph+sources source)
          (set! extraction-events (reverse (current-opaque-extraction-events))))))
    (for-each validate-runtime-source! source-paths)
    (define registry (webracket/base-local-module-graph-registry graph))
    (define root (webracket/base-local-module-graph-root graph))
    (define kinds (webracket/base-local-module-graph-module-kinds graph))
    (define plan (webify-module-registry-plan registry (list root)))
    (define locals
      (filter (lambda (name) (eq? (hash-ref kinds name #f) 'local-user)) plan))
    (define public
      (for/hasheq ([report (in-list (webracket/base-local-module-graph-reports graph))]
                   #:when (memq (webify-module-report-name report) locals))
        (values (webify-module-report-name report) (declared-exports report))))
    (define public-origins
      (for/hasheq ([report (in-list (webracket/base-local-module-graph-reports graph))]
                   #:when (memq (webify-module-report-name report) locals))
        (values (webify-module-report-name report) (opaque-report-interface report))))
    ;; owner : symbol? -> (or/c symbol? #f)
    ;;   Keep source-owned syntax literals with their source module.
    (define (owner name)
      (or (and (memq name locals) name)
          (for/first ([local (in-list locals)]
                      #:when (equal? (symbol->string name)
                                     (format "~a:syntax-literals" local)))
            local)
          #f))
    ;; namespace : (or/c symbol? #f) -> string?
    ;;   Keep library and local module identities in separate namespaces.
    (define (namespace unit)
      (if unit (format "module/~a" unit) "providers"))
    (define owners (remove-duplicates (map owner plan)))
    ;; entry : symbol? -> webify-module-registry-entry?
    ;;   Look up a resolved linklet in the discovered graph.
    (define (entry name) (webify-module-registry-ref registry name))
    ;; imports : symbol? -> list?
    ;;   Return resolved binding dependencies for one linklet.
    (define (imports name) (webify-module-registry-entry-imports (entry name)))
    ;; Validate imports before consulting consumer binaries, including cache hits.
    (for* ([name (in-list plan)] [import (in-list (imports name))])
      (match-define (list _local dependency export) import)
      (when (and (memq dependency locals) (not (eq? dependency name))
                 (not (memq export (hash-ref public dependency))))
        (error 'separate-modules "module ~a requires missing public export ~a from ~a"
               name export dependency)))
    ;; A shared library bundle cannot depend on local application state.
    (for* ([name (in-list plan)] #:unless (owner name)
           [dependency (in-list (append (map cadr (imports name))
                                        (webify-module-registry-entry-initializations (entry name))))])
      (when (and (not (primitive-module-name? dependency))
                 (owner dependency))
        (error 'separate-modules "shared providers depend on local module ~a" dependency)))
    (define compiler-key (compilation-output-cache-compiler-fingerprint))
    (define ffi-key
      (for/list ([path (in-list (merged-ffi-files 'separate-modules
                                                 (webracket-compile-config-browser cfg)
                                                 (webracket-compile-config-ffi-files cfg)))])
        (list (path->string path) (file-digest path))))
    ;; Conservatively reject binaries from another compiler/runtime build even
    ;; when their exported cell names match. User implementation edits do not
    ;; change this ABI identity.
    (define runtime-abi
      (datum-sha1 (canonical-datum (list 'webracket-runtime-abi 1 (version) compiler-key ffi-key
                                        (webracket-compile-config-browser cfg)))))
    (define option-key
      (for/list ([field (in-list (compile-config->datum cfg))]
                 #:unless (memq (car field)
                                '(run-after verbose-mode timings? wat-filename wasm-filename
                                  host-filename dest-dir source-filename
                                  provider-cache-dir runtime-provider-cache-dir)))
        field))
    (define records '())
    (define core-digest #f)
    (define core-output #f)
    (for ([unit (in-list owners)])
      (define unit-started (current-inexact-milliseconds))
      (define members (filter (lambda (name) (eq? unit (owner name))) plan))
      (define exports
        (for*/hasheq ([name (in-list members)]
                     [export (in-list (if (memq name locals)
                                         (hash-ref public name)
                                         (webify-module-registry-entry-exports (entry name))))])
          (define cell (webify-module-cell-id name export))
          (values cell (symbol->string cell))))
      ;; Public aliases share the original ModuleVariable object, including live
      ;; set! updates. Never copy a re-export's current value into a new cell.
      (define aliases
        (for*/list ([name (in-list members)] #:when (memq name locals)
                    [row (in-list (hash-ref public-origins name))]
                    #:unless (and (eq? name (cadr row)) (eq? (car row) (caddr row))))
          (list (webify-module-cell-id name (car row))
                (cadr row) (caddr row))))
      (define imported
        (for/hasheq ([import (in-list (append (append-map imports members) aliases))]
                    #:unless (or (primitive-module-name? (cadr import))
                                  (eq? unit (owner (cadr import)))))
          (match-define (list _local dependency export) import)
          (define cell (webify-module-cell-id dependency export))
          (values cell (list (namespace (owner dependency)) (symbol->string cell)))))
      (define interface-hash
        (datum-sha1 (list 'webracket-module-interface 1 runtime-abi unit 'mutable-eq-module-variable-cell
                         (sort (hash-values exports) string<?))))
      (define interface
        (hasheq 'imports imported 'exports exports 'initializer? (not (eq? unit root))
                'fingerprint interface-hash))
      (define interface-description
        (hasheq 'version 1 'module (namespace unit) 'fingerprint interface-hash
                'runtimeAbi runtime-abi
                'abi "mutable-eq-module-variable-cell"
                'exports
                (for*/list ([name (in-list members)]
                            [binding (in-list (if (memq name locals)
                                                   (hash-ref public name)
                                                   (webify-module-registry-entry-exports (entry name))))])
                  (hasheq 'module (symbol->string name) 'binding (symbol->string binding)
                          'wasm (symbol->string (webify-module-cell-id name binding))))
                'imports
                (for/list ([import (in-list (append (append-map imports members) aliases))]
                           #:unless (or (primitive-module-name? (cadr import))
                                        (eq? unit (owner (cadr import)))))
                  (hasheq 'module (symbol->string (cadr import))
                          'binding (symbol->string (caddr import))))))
      (define key
        (datum-sha1
         (canonical-datum
          (list 'separate-module-code 2 compiler-key ffi-key option-key interface aliases
               (for/list ([name (in-list members)])
                 (list name (webify-module-registry-entry-linklet (entry name))
                       (imports name)))))))
      (define unit-dir (build-path cache-root key))
      (define unit-source (build-path unit-dir "unit.rkt"))
      (define unit-wasm (build-path unit-dir "unit.wasm"))
      (define complete (build-path unit-dir "complete.rktd"))
      (define hit?
        (and (file-exists? complete) (file-exists? unit-wasm)
             (not (current-provider-cache-force?))
             (with-handlers ([exn:fail? (lambda (_) #f)])
               (define cached (call-with-input-file complete read))
               (and (equal? (hash-ref cached 'interface) interface)
                    (equal? (hash-ref cached 'wasm) (file-digest unit-wasm))
                    (equal? (hash-ref cached 'core-hash)
                            (file-digest (build-path unit-dir (hash-ref cached 'core-file))))))))
      (unless hit?
        (make-directory* unit-dir)
        (define forms
          (parameterize ([current-composer-primitive-import-cell-overrides
                          (module-composer-primitive-overrides)])
            (for/list ([name (in-list members)])
              (webify-lower-independent-linklet
               (webify-linklet-slice-spec
                name (webify-module-registry-entry-linklet (entry name)) (imports name))))))
        (call-with-output-file unit-source
          (lambda (out)
            (displayln "#lang webracket" out)
            (for ([form (in-list forms)]) (write form out) (newline out))
            (for ([alias (in-list aliases)])
              (write `(define ,(car alias) ,(webify-module-cell-id (cadr alias) (caddr alias))) out)
              (newline out))
            (displayln "(void)" out))
          #:exists 'truncate/replace)
        (define unit-cfg
          (struct-copy webracket-compile-config cfg
            [source-filename (path->string unit-source)] [dest-dir (path->string unit-dir)]
            [wat-filename #f] [wasm-filename #f] [host-filename #f]
            [run-after #f]
            [stdlib? #f] [stdlib-io-format-provider? #f]
            [expander-read-provider? #f] [expander-read-syntax-provider? #f]
            [webracket-module-bridge? #f] [frontend-cache? #f]
            [split-runtime-cache-reference? #f] [split-runtime-core-url #f]
            [split-runtime-ffi-module? #f] [split-runtime-ffi-module-explicit? #t]
            [compiled-output-cache-max-bytes 0] [compiled-output-cache-max-entries 0]))
        (define-values (status _timings _paths)
          (parameterize ([current-module-unit-interface interface])
            (run-webracket-compile unit-cfg)))
        (unless (zero? status) (error 'separate-modules "compilation failed: ~a" unit)))
      (define cores
        (filter (lambda (path) (regexp-match? #rx"^webracket-runtime-.*[.]wasm$" (path->string path)))
                (directory-list unit-dir)))
      (unless (= (length cores) 1)
        (error 'separate-modules "expected one shared runtime for ~a, found ~a" unit cores))
      (define core-source (build-path unit-dir (car cores)))
      (define this-core-digest (file-digest core-source))
      (when (and core-digest (not (equal? core-digest this-core-digest)))
        (error 'separate-modules "incompatible runtime/type ABI for ~a" unit))
      (unless core-digest
        (set! core-digest this-core-digest)
        (set! core-output (build-path out-dir (car cores)))
        (materialize! core-source core-output))
      (unless hit?
        (write-datum! complete
                      (hasheq 'interface interface 'wasm (file-digest unit-wasm)
                              'core-file (path->string (car cores)) 'core-hash this-core-digest)))
      (define target
        (if (eq? unit root) out-wasm
            (build-path out-dir (format "module-~a.wasm" key))))
      (materialize! unit-wasm target)
      (when (eq? unit root)
        (materialize! (build-path unit-dir "unit.wat")
                      (compilation-output-paths-wat output-paths)))
      (set! records
        (append records
                (list (hasheq 'module (if unit (symbol->string unit) "library") 'key key
                              'namespace (namespace unit)
                              'interface interface-hash 'cacheHit (and hit? #t)
                              'moduleInterface interface-description
                              'lowerings (if hit? 0 (length members))
                              'compilations (if hit? 0 1) 'assemblies (if hit? 0 1)
                              'milliseconds (- (current-inexact-milliseconds) unit-started)
                              'bytes (file-size target) 'wasm (path->string target)
                              'wasmHash (file-digest target))))))
    (define browser? (webracket-compile-config-browser cfg))
    ;; reference : path-string? -> string?
    ;;   Use relative browser URLs or absolute Node filesystem paths.
    (define (reference path) (format "~a" (host-wasm-reference browser? out-host path)))
    (define root-record (last records))
    (unless (equal? (hash-ref root-record 'module) (symbol->string root))
      (error 'separate-modules "root is not last in initialization order"))
    (call-with-output-file out-host
      (lambda (out)
        (display (runtime #:out (reference out-wasm) #:core-out (reference core-output)
                          #:host (if browser? 'browser 'node) #:core-initialize? #t
                          #:program-interface (hash-ref root-record 'interface)
                          #:module-artifacts
                          (for/list ([record (in-list (drop-right records 1))])
                            (hasheq 'id (hash-ref record 'namespace)
                                    'out (reference (hash-ref record 'wasm))
                                    'interface (hash-ref record 'interface)))
                          #:vfs-preloads (webracket-compile-config-vfs-preloads cfg)
                          #:vfs-mounts (webracket-compile-config-vfs-mounts cfg)) out))
      #:exists 'truncate/replace)
    (define result
      (hasheq 'version 1 'modules records 'host (path->string out-host)
              'extraction extraction-events
              'milliseconds (- (current-inexact-milliseconds) started)))
    (call-with-output-file (path-replace-extension out-wasm ".modules.json")
      (lambda (out) (write-json result out) (newline out)) #:exists 'truncate/replace)
    result))

(module+ main
  (define command (parse-webracket-cli #:command-form "racket separate-modules.rkt"))
  (unless (eq? (webracket-cli-command-kind command) 'compile)
    (error 'separate-modules "expected a compilation request"))
  (define cfg (webracket-cli-command-payload command))
  (define result (compile-separate-modules cfg))
  (for ([record (in-list (hash-ref result 'modules))])
    (printf "separate module ~a: ~a (~a bytes)\n" (hash-ref record 'module)
            (if (hash-ref record 'cacheHit) "reused" "compiled") (hash-ref record 'bytes)))
  (when (webracket-compile-config-run-after cfg)
    (unless (system* (find-executable-path "node") (hash-ref result 'host)) (exit 1))))
