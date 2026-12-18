#lang racket/base

;; Compiler inputs are shared across clients, unlike module and FFI inputs.
;; Keep one immutable snapshot per compiler instance. A concurrent caller
;; can safely complete its own scan and publish a newer snapshot.
(provide make-compiler-fingerprint)

(require file/sha1 racket/fasl racket/file racket/list racket/match racket/path
         "../webify/provider-cache.rkt")

(struct entry (path kind stamp) #:prefab)
(struct snapshot (entries key) #:prefab)

;; source? : path? -> boolean?
;;   Include the same compiler and generated host sources as the output cache.
(define (source? path)
  (and (member (path-get-extension path) '(#".rkt" #".rktl" #".js")) #t))

;; file-stamp : path? -> vector?
;;   Notice in-place writes, replaced files and changes in directory membership.
(define (file-stamp path)
  (define st (file-or-directory-stat path))
  (vector-immutable (hash-ref st 'device-id) (hash-ref st 'inode)
                    (hash-ref st 'mode) (hash-ref st 'size)
                    (hash-ref st 'modify-time-nanoseconds)
                    (hash-ref st 'change-time-nanoseconds)))

;; current? : (listof entry?) -> boolean?
;;   Check every directory as well as each source. A previously dangling
;;   link can become a new input without a change in its parent directory.
(define (current? entries)
  (with-handlers ([exn:fail:filesystem? (lambda (_) #f)])
    (for/and ([e (in-list entries)])
      (define p (entry-path e))
      (case (entry-kind e)
        [(dangling) (and (link-exists? p) (not (file-exists? p)) (not (directory-exists? p)))]
        [else (equal? (entry-stamp e) (file-stamp p))]))))

;; reusable? : (listof entry?) -> boolean?
;;   Rescan on platforms without reliable change times, coarse clocks or
;;   live symlinks whose targets may be outside the package directories.
(define (reusable? entries)
  (and (not (eq? (system-type 'os) 'windows))
       (for/and ([e (in-list entries)])
         (case (entry-kind e)
           [(dangling) #t]
           [(linked) #f]
           [else (not (zero? (modulo (vector-ref (entry-stamp e) 5) 1000000000)))]))))

;; discover : (listof path?) -> (listof entry?)
;;   Record directories before visiting children, including empty directories.
(define (discover roots)
  ;; visit : path? symbol? (listof entry?) -> (listof entry?)
  ;;   Watch live links separately, including links to non-source files.
  (define (visit p kind acc)
    (cond
      [(eq? kind 'link) (cons (entry p 'dangling #f) acc)]
      [else
       (define linked? (link-exists? p))
       (define rest (if linked? (cons (entry p 'linked (file-stamp p)) acc) acc))
       (cond
         [(eq? kind 'dir) (cons (entry p 'dir (file-stamp p)) rest)]
         [(source? p)     (cons (entry p 'source (file-stamp p)) rest)]
         [else rest])]))
  (for/fold ([acc '()]) ([root (in-list roots)])
    (fold-files visit acc root)))

;; scan : (listof path?) -> snapshot?
;;   Avoid publishing a mixture of states if a source changes during discovery.
(define (scan roots)
  (let loop ([remaining 2])
    (define entries (discover roots))
    (define key
      (path-fingerprint 'compilation-output-cache-compiler 1
                        (for/list ([e (in-list entries)] #:when (eq? (entry-kind e) 'source))
                          (entry-path e))))
    (cond
      [(current? entries) (snapshot entries key)]
      [(positive? remaining) (loop (sub1 remaining))]
      [else (error 'compiler-fingerprint "compiler sources changed during discovery")])))

(define manifest-version 1)
(define max-manifest-bytes (* 16 1024 1024))

;; manifest-name : (listof path?) -> string?
;;   Keep installations that share a runtime cache independent.
(define (manifest-name roots)
  (string-append (bytes->hex-string (sha256-bytes (s-exp->fasl roots))) ".fasl"))

;; read-manifest : path? (listof path?) -> (or/c snapshot? #f)
;;   Verify the entire payload before deserializing. The caller must still
;;   validate the filesystem stamps before using this snapshot.
(define (read-manifest path roots)
  (with-handlers ([exn:fail? (lambda (_) #f)])
    (and (file-exists? path)
         (<= 32 (file-size path) max-manifest-bytes)
         (let ([data (file->bytes path)])
           (and (bytes=? (subbytes data 0 32) (sha256-bytes data 32))
                (match (fasl->s-exp (subbytes data 32))
                  [(list (== manifest-version) (== roots) (and saved (snapshot entries _)))
                   (and (list? entries) (andmap entry? entries)
                        (for/and ([root (in-list roots)])
                          (for/or ([e (in-list entries)])
                            (and (eq? (entry-kind e) 'dir) (equal? root (entry-path e)))))
                        (reusable? entries)
                        saved)]
                  [_ #f]))))))

;; write-manifest! : path? (listof path?) snapshot? -> void?
;;   Readers see a complete old or new snapshot. Contention or a read-only
;;   cache may cost a future scan but must not prevent compilation.
(define (write-manifest! path roots fresh)
  (with-handlers ([exn:fail:filesystem? (lambda (_) (void))])
    (call-with-provider-cache-lock/try
     path
     (lambda ()
       (define data (s-exp->fasl (list manifest-version roots fresh)))
       (when (and (<= (+ 32 (bytes-length data)) max-manifest-bytes)
                  (current? (snapshot-entries fresh)))
         (call-with-atomic-output-file path
           (lambda (out tmp)
             (write-bytes (sha256-bytes data) out)
             (write-bytes data out)))))))
  (void))

;; make-compiler-fingerprint : (listof path?) [procedure?] -> (-> list?)
;;   Scope reuse to one installation, cache directory and security context.
(define (make-compiler-fingerprint roots [cache-root (lambda () #f)])
  (define guard (current-security-guard))
  (define name (manifest-name roots))
  (define last #f)
  (lambda ()
    (define local? (eq? guard (current-security-guard)))
    (define dir (and local? (cache-root)))
    (define path (and dir (build-path dir "compiler-inputs" name)))
    (define cached last)
    (define prior
      (and local? (not (current-provider-cache-force?))
           (cond
             [(and cached (equal? path (car cached))) (cdr cached)]
             [path (read-manifest path roots)]
             [else #f])))
    (cond
      [(and prior (current? (snapshot-entries prior)))
       (set! last (cons path prior))
       (snapshot-key prior)]
      [else
       (define fresh (scan roots))
       (when local?
         (define safe? (reusable? (snapshot-entries fresh)))
         (set! last (and safe? (cons path fresh)))
         (when (and safe? path)
           (write-manifest! path roots fresh)))
       (snapshot-key fresh)])))

(module+ test
  (require rackunit)
  (define temp (make-temporary-file "compiler-fingerprint-~a" 'directory))
  (define root (build-path temp "pkg"))
  (define nested (build-path root "nested"))
  (define src (build-path nested "source.rkt"))
  (define js (build-path root "host.js"))
  (define inc (build-path nested "more.rktl"))
  (make-directory* nested)
  (define get (make-compiler-fingerprint (list root)))
  ;; put! : path? string? -> void?
  ;;   Write an input without relying on timestamp resolution.
  (define (put! p text)
    (display-to-file text p #:exists 'truncate/replace))
  (put! src "initial")
  (test-case "reuse retains the original sorted compiler key and respects refresh"
    (define first (get))
    (check-equal? first (path-fingerprint 'compilation-output-cache-compiler 1 (list src)))
    (when (reusable? (discover (list root)))
      (check-eq? first (get)))
    (parameterize ([current-provider-cache-force? #t])
      (check-not-eq? first (get))))
  (test-case "in-place edits, new subdirectories, renames, removals and ignored files"
    (define init (get))
    (put! src "longer source")
    (define edited (get))
    (check-not-equal? edited init)
    (put! js "host")
    (define added (get))
    (check-not-equal? added edited)
    (rename-file-or-directory js inc)
    (check-not-equal? added (get))
    (delete-file inc)
    (define sub (build-path nested "deeper"))
    (make-directory sub)
    (put! (build-path sub "new.rkt") "nested")
    (check-not-equal? edited (get))
    (delete-directory/files sub)
    (put! (build-path nested "output.zo") "ignored")
    (check-equal? edited (get)))
  (unless (eq? (system-type 'os) 'windows)
    (test-case "a dangling link can acquire or lose a source outside the tree"
      (define target (build-path temp "external"))
      (define initial (get))
      (make-file-or-directory-link target js)
      (check-equal? initial (get))
      (put! target "new")
      (check-not-equal? initial (get))
      (delete-file target)
      (check-equal? initial (get))
      (delete-file js)))
  (test-case "cold restoration, root isolation, corruption and forced refresh"
    (define cache (build-path temp "cache"))
    (define paths (list root))
    (define path (build-path cache "compiler-inputs" (manifest-name paths)))
    ;; reopen : -> list?
    ;;   Simulate independent compiler instances sharing the same disk cache.
    (define (reopen) ((make-compiler-fingerprint paths (lambda () cache))))
    (define key (reopen))
    (when (reusable? (discover paths))
      (check-equal? (snapshot-key (read-manifest path paths)) key)
      (check-false (read-manifest path (list nested)))
      (file-or-directory-modify-seconds path 1000000000)
      (check-equal? key (reopen))
      (check-equal? (file-or-directory-modify-seconds path) 1000000000)
      (parameterize ([current-provider-cache-force? #t])
        (check-equal? key (reopen)))
      (check-not-equal? (file-or-directory-modify-seconds path) 1000000000)
      (define data (file->bytes path))
      (bytes-set! data 40 (bitwise-xor 1 (bytes-ref data 40)))
      (for ([bad (in-list (list #"bad" data))])
        (display-to-file bad path #:exists 'truncate/replace)
        (check-false (read-manifest path paths))
        (check-equal? key (reopen))
        (check-not-false (read-manifest path paths))))
    (put! js "added after publication")
    (check-not-equal? key (reopen))
    (delete-file js)
    (check-equal? key (reopen))
    (define blocked (build-path temp "not-a-directory"))
    (put! blocked "unavailable")
    (check-equal? key ((make-compiler-fingerprint paths (lambda () blocked)))))
  (test-case "concurrent compilers publish complete snapshots"
    (define cache (build-path temp "shared"))
    (define expected (get))
    (define answers (make-channel))
    ;; compile-one : -> void?
    ;;   Contend for one cold cache using independent compiler instances.
    (define (compile-one)
      (define lookup (make-compiler-fingerprint (list root) (lambda () cache)))
      (channel-put answers (with-handlers ([exn:fail? values]) (lookup))))
    (define workers (for/list ([i (in-range 4)]) (thread compile-one)))
    (for ([worker (in-list workers)])
      (check-equal? (sync/timeout 10 answers) expected))
    (for-each thread-wait workers)
    (when (reusable? (discover (list root)))
      (define path (build-path cache "compiler-inputs" (manifest-name (list root))))
      (check-equal? (snapshot-key (read-manifest path (list root))) expected)))
  (delete-directory/files temp))
