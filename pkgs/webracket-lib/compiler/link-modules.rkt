#lang racket

;; Deliberately independent of driver, extractor, and compiler. Linking consumes
;; declarations and finished binaries, and only writes copies and a host loader.
(provide link-module-artifacts)
(require json file/sha1 "private/wasm-sections.rkt" "module-artifact.rkt" "private/browser-loader-config.rkt" (only-in "assembler.rkt" runtime))

;; link-module-artifacts : symbol? path-string? (listof path-string?) path-string? -> hash?
;;   Validate and order runtime artifacts without reading application sources.
(define (link-module-artifacts root runtime-path interface-paths destination
                               #:closed-world? [closed-world? #f] ; Default: reusable core.
                               #:strip-wasm-names? [strip? #f] ; Default: preserve producer names.
                               #:browser-load-concurrency [browser-load-concurrency default-browser-load-concurrency]) ; Default: 4 browser preparations.
  (unless (browser-load-concurrency? browser-load-concurrency)
    (raise-argument-error 'link-module-artifacts "positive JavaScript-safe integer" browser-load-concurrency))
  (define started (current-inexact-milliseconds))
  (check-module-id! root)
  (define sdk (read-module-interface runtime-path))
  (define independent? (eq? (hash-ref sdk 'kind) 'core))
  (unless (memq (hash-ref sdk 'kind) '(runtime core)) (error 'module-link "expected a runtime interface"))
  (define catalog (module-interface-catalog interface-paths))
  (define active (make-hasheq))
  (define done (make-hasheq))
  (define order '())
  ;; visit! : symbol? -> void?
  ;;   Follow ordered initialization edges, retaining side-effect-only requires.
  (define (visit! id)
    (when (hash-ref active id #f) (error 'module-link "module dependency cycle: ~a" id))
    (unless (hash-ref done id #f)
      (define item (hash-ref catalog id (lambda () (error 'module-link "missing module interface: ~a" id))))
      (define descriptor (cdr item))
      (unless (and (if independent?
                       (and (memv (hash-ref descriptor 'version) '(2 3 4))
                            (memq (hash-ref descriptor 'kind) '(module provider)))
                       (eq? (hash-ref descriptor 'kind) 'module))
                   (equal? (hash-ref descriptor 'runtime-abi) (hash-ref sdk 'runtime-abi))
                   (or independent?
                       (equal? (hash-ref descriptor 'runtime-interface) (hash-ref sdk 'interface-hash)))
                   (eq? (hash-ref descriptor 'target) (hash-ref sdk 'target)))
        (error 'module-link "incompatible runtime ABI: ~a" id))
      (hash-set! active id #t)
      (for ([dependency (in-list (hash-ref descriptor 'initializations))]) (visit! dependency))
      (for ([row (in-list (hash-ref descriptor 'requirements))])
        (match-define (list dependency fingerprint) row)
        (define provider (cdr (hash-ref catalog dependency
                                        (lambda () (error 'module-link "missing module interface: ~a" dependency)))))
        (unless (equal? fingerprint (hash-ref provider 'interface-hash))
          (error 'module-link "dependency interface mismatch: ~a requires ~a" id dependency)))
      (for ([row (in-list (hash-ref descriptor 'imports))])
        (match-define (list dependency binding) row)
        (define names
          (cond
            [(hash-has-key? catalog dependency)
             (map car (hash-ref (cdr (hash-ref catalog dependency)) 'exports))]
            [else
             (define provider (assoc dependency (hash-ref sdk 'exports)))
             (if provider (map (lambda (b) (if (pair? b) (cadr b) b)) (cadr provider)) '())]))
        (unless (memq binding names)
          (error 'module-link "missing public export ~a from ~a required by ~a" binding dependency id)))
      (hash-remove! active id)
      (hash-set! done id #t)
      (set! order (cons id order))))
  (visit! root)
  (set! order (reverse order))
  ;; Validate every reachable binary before creating an output loader.
  (define provider-binary (and (not independent?) (check-artifact-binary! runtime-path sdk)))
  (define core (if independent? (check-artifact-binary! runtime-path sdk)
                   (artifact-binary-path runtime-path sdk 'core)))
  (define core-hash (hash-ref sdk (if independent? 'wasm-hash 'core-hash)))
  (unless (equal? (artifact-file-digest core) core-hash)
    (error 'module-link "core binary digest mismatch"))
  (define binaries
    (for/hasheq ([id (in-list order)])
      (define item (hash-ref catalog id))
      (values id (check-artifact-binary! (car item) (cdr item)))))
  (define directory (path->complete-path destination))
  (make-directory* directory)
  (define browser? (eq? (hash-ref sdk 'target) 'browser))
  (define host (build-path directory (if browser? "main.html" "main.js")))
  ;; copy! : path? string? [boolean?] -> string?
  ;;   Apply link options to private copies, including supplied source-free
  ;;   artifacts. Name each published binary by its final content digest.
  (define (copy! binary hash [specialize? #f])
    (define original (and (or strip? specialize?) (file->bytes binary)))
    (define linked
      (if specialize?
          (specialize-core original (filter values (cons provider-binary (hash-values binaries))))
          original))
    (define final (if strip? (strip-wasm-names linked) linked))
    (define changed? (not (eq? original final)))
    (define name (string-append (if changed? (sha1 (open-input-bytes final)) hash) ".wasm"))
    (define target (build-path directory name))
    (if changed?
        (call-with-atomic-output-file target (lambda (out tmp) (write-bytes final out)))
        (materialize-artifact! binary target))
    name)
  (define core-reference (copy! core core-hash closed-world?))
  (define provider-reference (and provider-binary (copy! provider-binary (hash-ref sdk 'wasm-hash))))
  (define references
    (for/hasheq ([id (in-list order)])
      (values id (copy! (hash-ref binaries id) (hash-ref (cdr (hash-ref catalog id)) 'wasm-hash)))))
  (call-with-output-file host
    (lambda (out)
      (display
       (runtime #:out (hash-ref references root) #:core-out core-reference
                #:host (if browser? 'browser 'node) #:core-initialize? #t
                #:browser-load-concurrency (and browser? browser-load-concurrency)
                #:relative-wasm-paths? #t
                #:program-interface (hash-ref (cdr (hash-ref catalog root)) 'interface-hash)
                #:module-artifacts
                (append (if provider-binary
                            (list (hasheq 'id "providers" 'out provider-reference
                                          'interface (hash-ref sdk 'interface-hash))) '())
                      (for/list ([id (in-list (drop-right order 1))])
                        (hasheq 'id (format "module/~a" id) 'out (hash-ref references id)
                                'interface (hash-ref (cdr (hash-ref catalog id)) 'interface-hash))))) out))
    #:exists 'truncate/replace)
  (define result
    (hasheq 'operation "link" 'host (path->string host)
            'browserLoadConcurrency (and browser? browser-load-concurrency)
            'modules (map symbol->string order)
            'coreBytes (file-size (build-path directory core-reference))
            'moduleBytes (for/sum ([name (in-hash-values references)]) (file-size (build-path directory name)))
            'hostBytes (file-size host)
            'sourceExtractions 0 'compilations 0 'assemblies 0
            'milliseconds (- (current-inexact-milliseconds) started)))
  (call-with-output-file (build-path directory "link.json")
    (lambda (out) (write-json result out) (newline out)) #:exists 'truncate/replace)
  result)

(module+ main
  (define root #f)
  (define sdk #f)
  (define dest #f)
  (define submodules '())
  (define browser-load-concurrency default-browser-load-concurrency)
  (command-line
   #:program "link-modules.rkt"
   #:once-each
   [("--root") id "Root module identity" (set! root (string->symbol id))]
   [("--runtime") path "Prepared runtime interface" (set! sdk path)]
   [("--dest") path "Loader destination" (set! dest path)]
   [("--browser-load-concurrency") value "Concurrent browser artifact preparations (default: 4)"
    (set! browser-load-concurrency (string->number value))]
   #:multi
   [("--submodule") name "Select a submodule entry; repeat for nested names"
    (set! submodules (append submodules (list (string->symbol name))))]
   #:args interfaces
   (unless (and root sdk dest) (error 'module-link "--root, --runtime, and --dest are required"))
   (set! root (module-id (module-id-file root) (append (module-id-submodules root) submodules)))
   (write-json (link-module-artifacts root sdk interfaces dest #:browser-load-concurrency browser-load-concurrency)) (newline)))
