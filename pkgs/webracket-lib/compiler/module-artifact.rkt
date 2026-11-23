#lang racket

;; Portable runtime declarations. Reading an interface never opens its binary or
;; any source file. Binary validation belongs to the separate linker.
(provide artifact-digest artifact-file-digest artifact-interface-hash
         read-module-interface write-module-interface! module-interface-catalog
         check-module-id! artifact-binary-path check-artifact-binary!
         materialize-artifact! wasm-export-names current-module-interface-cache check-unavailable-exports!
         (all-from-out "module-identity.rkt"))
(require file/sha1 "module-identity.rkt")

;; A serial build scopes this cache to immutable generations and checks their
;; content digests before publishing. Writers invalidate entries they replace.
(define current-module-interface-cache (make-parameter #f))

;; artifact-digest : any/c -> string?
;;   Hash canonical metadata independently of hash iteration order and paths.
(define (artifact-digest value)
  ;; canonical : any/c -> any/c
  ;;   Make metadata ordering deterministic without conflating hashes and lists.
  (define (canonical v)
    (cond
      [(hash? v)
       (list 'hash (sort (for/list ([(k x) (in-hash v)]) (list (canonical k) (canonical x)))
                        string<? #:key (lambda (row) (format "~s" (car row)))))]
      [(pair? v) (list 'pair (canonical (car v)) (canonical (cdr v)))]
      [else (list 'atom v)]))
  (sha1 (open-input-string (format "~s" (canonical value)))))

;; artifact-file-digest : path-string? -> string?
;;   Identify the complete binary independently of its public interface.
(define (artifact-file-digest path) (call-with-input-file path sha1))

;; check-module-id! : any/c -> void?
;;   Require a stable logical identity, without file extensions or checkout paths.
(define (check-module-id! id)
  (unless (module-id-valid? id)
    (error 'module-interface "invalid module identity: ~s" id)))

;; artifact-interface-hash : hash? -> string?
;;   Exclude implementation imports, binary hashes, and producer locations.
(define (artifact-interface-hash descriptor)
  (artifact-digest
   (append (list 'webracket-module-interface (hash-ref descriptor 'version 1) 'mutable-eq-module-variable-cell
         (hash-ref descriptor 'kind) (hash-ref descriptor 'id)
         (hash-ref descriptor 'runtime-abi) (hash-ref descriptor 'target)
         (sort (hash-ref descriptor 'exports) string<? #:key (lambda (v) (format "~s" v))))
           (if (>= (hash-ref descriptor 'version 1) 2)
               (list (sort (hash-ref descriptor 'module-paths '()) symbol<?)
                     (hash-ref descriptor 'boundary #f))
               '())
           (if (hash-has-key? descriptor 'unavailable-runtime-exports)
               (list 'native-exports (hash-ref descriptor 'native-export-version #f)
                     (sort (hash-ref descriptor 'unavailable-runtime-exports) symbol<? #:key car))
               '()))))

;; check-unavailable-exports! : hash? list? -> void?
;;   Validate native declarations separately from the concrete Wasm export cells.
(define (check-unavailable-exports! descriptor exports)
  (when (or (hash-has-key? descriptor 'native-export-version)
            (hash-has-key? descriptor 'unavailable-runtime-exports))
    (define rows (hash-ref descriptor 'unavailable-runtime-exports #f))
    (unless (and (eqv? (hash-ref descriptor 'native-export-version #f) 1)
                 (list? rows)
                 (for/and ([row (in-list rows)])
                   (match row
                     [(list (? symbol? public) (? symbol?) (? symbol?) (? exact-integer?))
                      (not (assoc public exports))]
                     [_ #f]))
                 (= (length rows) (length (remove-duplicates (map car rows)))))
      (error 'module-interface "invalid native re-export metadata: ~a" (hash-ref descriptor 'id)))))

;; artifact-binary-path : path-string? hash? [symbol?] -> path?
;;   Resolve an artifact filename relative to its interface, after relocation.
(define (artifact-binary-path interface descriptor [field 'wasm]) ; Default: module binary.
  (define name (hash-ref descriptor field))
  (unless (and (string? name) (equal? (file-name-from-path name) (string->path name))
               (not (member name '("." ".."))))
    (error 'module-interface "artifact filename must be a basename: ~s" name))
  (build-path (path-only (path->complete-path interface)) name))

;; read-module-interface : path-string? -> hash?
;;   Validate declarations without consulting dependency sources, caches, or Wasm.
(define (read-module-interface path)
  (define cache (current-module-interface-cache))
  (define key (simplify-path (path->complete-path path) #f))
  (cond
    [(and cache (hash-ref cache key #f)) => cdr]
    [else
     (define descriptor (read-module-interface/uncached path))
     (when cache (hash-set! cache key (cons (artifact-file-digest path) descriptor)))
     descriptor]))

;; read-module-interface/uncached : path-string? -> hash?
;;   Check the complete schema and public fingerprint before caching declarations.
(define (read-module-interface/uncached path)
  (define descriptor (call-with-input-file path read))
  (unless (and (hash? descriptor)
               (eq? (hash-ref descriptor 'format #f) 'webracket-module-artifact)
               (or (and (equal? (hash-ref descriptor 'version #f) 1)
                        (memq (hash-ref descriptor 'kind #f) '(module runtime)))
                   (and (memv (hash-ref descriptor 'version #f) '(2 3 4))
                        (memq (hash-ref descriptor 'kind #f) '(module provider core)))))
    (error 'module-interface "unsupported interface schema: ~a" path))
  (case (hash-ref descriptor 'kind)
    [(module provider core) (check-module-id! (hash-ref descriptor 'id))]
    [(runtime)
     (unless (eq? (hash-ref descriptor 'id) 'providers)
       (error 'module-interface "invalid runtime identity: ~a" path))])
  (when (and (< (hash-ref descriptor 'version) 4) (not (zero? (module-id-phase (hash-ref descriptor 'id)))))
    (error 'module-interface "phase identities require runtime interface version 4: ~a" path))
  (when (= (hash-ref descriptor 'version) 3)
    (define id (hash-ref descriptor 'id))
    (unless (and (memq (hash-ref descriptor 'kind) '(module provider))
                 (pair? (module-id-submodules id))
                 (eq? (hash-ref descriptor 'file-id #f) (module-id-file id))
                 (equal? (hash-ref descriptor 'submodule-path #f) (module-id-submodules id)))
      (error 'module-interface "inconsistent submodule identity: ~a" path)))
  (when (= (hash-ref descriptor 'version) 4)
    (define id (hash-ref descriptor 'id))
    (unless (and (memq (hash-ref descriptor 'kind) '(module provider))
                 (not (zero? (module-id-phase id)))
                 (eq? (hash-ref descriptor 'module-id #f) (module-id-base id))
                 (eqv? (hash-ref descriptor 'code-phase #f) (module-id-phase id))
                 (eq? (hash-ref descriptor 'file-id #f) (module-id-file id))
                 (equal? (hash-ref descriptor 'submodule-path #f) (module-id-submodules id)))
      (error 'module-interface "inconsistent phase identity: ~a" path)))
  (check-unavailable-exports! descriptor (hash-ref descriptor 'exports))
  (unless (equal? (hash-ref descriptor 'interface-hash #f) (artifact-interface-hash descriptor))
    (error 'module-interface "interface fingerprint mismatch: ~a" path))
  (artifact-binary-path path descriptor)
  descriptor)

;; write-module-interface! : path-string? hash? -> hash?
;;   Publish a complete versioned interface only after its binary is ready.
(define (write-module-interface! path descriptor)
  (when (>= (hash-ref descriptor 'version 1) 3)
    (define id (hash-ref descriptor 'id))
    (set! descriptor (hash-set* descriptor 'file-id (module-id-file id) 'submodule-path (module-id-submodules id))))
  (when (= (hash-ref descriptor 'version 1) 4)
    (define id (hash-ref descriptor 'id))
    (set! descriptor (hash-set* descriptor 'module-id (module-id-base id) 'code-phase (module-id-phase id))))
  (when (current-module-interface-cache)
    (hash-remove! (current-module-interface-cache) (simplify-path (path->complete-path path) #f)))
  (define complete
    (hash-set* descriptor 'format 'webracket-module-artifact 'version (hash-ref descriptor 'version 1)
               'interface-hash (artifact-interface-hash descriptor)))
  (call-with-output-file path (lambda (out) (write complete out) (newline out))
                         #:exists 'truncate/replace)
  complete)

;; module-interface-catalog : (listof path-string?) -> hash?
;;   Reject conflicting identities before any module is expanded or linked.
(define (module-interface-catalog paths)
  (for/fold ([catalog (hasheq)]) ([path (in-list paths)])
    (define descriptor (read-module-interface path))
    (define id (hash-ref descriptor 'id))
    (when (and (hash-has-key? catalog id)
               (not (equal? descriptor (cdr (hash-ref catalog id)))))
      (error 'module-interface "conflicting module identity: ~a" id))
    (hash-set catalog id (cons (path->complete-path path) descriptor))))

;; materialize-artifact! : path-string? path-string? -> void?
;;   Preserve output timestamps when the artifact's bytes have not changed.
(define (materialize-artifact! source target)
  (unless (and (file-exists? target)
               (equal? (artifact-file-digest source) (artifact-file-digest target)))
    (copy-file source target #t)))

;; wasm-export-names : path-string? -> (listof string?)
;;   Read the standard export section without invoking a compiler or assembler.
(define (wasm-export-names path)
  (call-with-input-file path
    (lambda (in)
      (unless (equal? (read-bytes 8 in) #"\0asm\1\0\0\0")
        (error 'module-link "invalid Wasm header: ~a" path))
      ;; u32 : input-port? -> exact-nonnegative-integer?
      ;;   Decode a bounded unsigned LEB128 length or index.
      (define (u32 p)
        (let loop ([shift 0] [n 0])
          (define b (read-byte p))
          (when (or (eof-object? b) (> shift 28) (and (= shift 28) (> b 15)))
            (error 'module-link "invalid Wasm integer: ~a" path))
          (define result (bitwise-ior n (arithmetic-shift (bitwise-and b 127) shift)))
          (if (< b 128) result (loop (+ shift 7) result))))
      (let loop ()
        (define id (read-byte in))
        (cond
          [(eof-object? id) '()]
          [else
           (define length (u32 in))
           (define bytes (read-bytes length in))
           (unless (and (bytes? bytes) (= (bytes-length bytes) length))
             (error 'module-link "truncated Wasm section: ~a" path))
           (cond
             [(= id 7)
              (define exports (open-input-bytes bytes))
              (for/list ([_ (in-range (u32 exports))])
                (define size (u32 exports))
                (define name (read-bytes size exports))
                (unless (and (bytes? name) (= (bytes-length name) size))
                  (error 'module-link "truncated Wasm export: ~a" path))
                (read-byte exports)
                (u32 exports)
                (bytes->string/utf-8 name))]
             [else (loop)])])))))

;; check-artifact-binary! : path-string? hash? -> path?
;;   Reject stale or damaged binaries before writing a loader.
(define (check-artifact-binary! path descriptor)
  (define binary (artifact-binary-path path descriptor))
  (unless (equal? (artifact-file-digest binary) (hash-ref descriptor 'wasm-hash))
    (error 'module-link "binary digest mismatch: ~a" binary))
  (define exports (wasm-export-names binary))
  (define core? (eq? (hash-ref descriptor 'kind) 'core))
  (unless (member (if core?
                      (string-append "webracket:core-abi:1:" (hash-ref descriptor 'runtime-abi))
                      (string-append "webracket:module-abi:1:" (hash-ref descriptor 'interface-hash))) exports)
    (error 'module-link "binary interface marker mismatch: ~a" binary))
  (unless (or core? (and (member "initialize" exports)
                        (or (eq? (hash-ref descriptor 'kind) 'runtime) (member "entry" exports))))
    (error 'module-link "missing reusable entry points: ~a" binary))
  binary)
