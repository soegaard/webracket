#lang racket/base

;; Compiler inputs are shared across clients, unlike module and FFI inputs.
;; Keep one immutable snapshot per compiler instance. A concurrent caller
;; can safely complete its own scan and publish a newer snapshot.
(provide make-compiler-fingerprint)

(require racket/file racket/list racket/path
         "../webify/provider-cache.rkt")

(struct entry (path kind stamp) #:prefab)
(struct snapshot (entries key))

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

;; make-compiler-fingerprint : (listof path?) -> (-> list?)
;;   Reuse validated compiler inputs within the original security context.
(define (make-compiler-fingerprint roots)
  (define guard (current-security-guard))
  (define last #f)
  (lambda ()
    (define local? (eq? guard (current-security-guard)))
    (define prior (and local? (not (current-provider-cache-force?)) last))
    (cond
      [(and prior (current? (snapshot-entries prior))) (snapshot-key prior)]
      [else
       (define fresh (scan roots))
       (when local?
         (set! last (and (reusable? (snapshot-entries fresh)) fresh)))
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
  (delete-directory/files temp))
