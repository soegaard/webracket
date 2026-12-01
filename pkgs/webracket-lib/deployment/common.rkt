#lang racket/base

(require file/sha1 json racket/file racket/list racket/path racket/string)
(provide digest safe-relative? contained-file media-type immutable-wasm?
         atomic-write read-manifest variant-bytes)

;; digest : bytes? -> string?
;;   Identify the exact bytes of one representation.
(define (digest bs) (bytes->hex-string (sha256-bytes bs)))

;; safe-relative? : any/c -> boolean?
;;   Accept portable URL paths without traversal or reserved components.
(define (safe-relative? value)
  (and (string? value) (not (string=? value ""))
       (not (regexp-match? #rx"[\\\\:?#%\u0000]" value))
       (for/and ([part (in-list (string-split value "/" #:trim? #f))])
         (not (member part '("" "." ".."))))))

;; contained-file : path-string? string? -> path?
;;   Resolve an allowlisted relative file, rejecting symbolic links along its path.
(define (contained-file root relative)
  (unless (safe-relative? relative) (error 'deployment "invalid relative path: ~e" relative))
  (for/fold ([base (path->complete-path root)]) ([part (in-list (string-split relative "/"))])
    (define next (build-path base part))
    (when (link-exists? next) (error 'deployment "symbolic link in deployment path: ~a" next))
    next))

;; media-type : string? -> string?
;;   Keep the original media type when a compressed representation is selected.
(define (media-type name)
  (define ext (string->bytes/utf-8 (string-downcase (bytes->string/utf-8 (or (path-get-extension name) #"")))))
  (hash-ref (hash #".wasm" "application/wasm" #".html" "text/html; charset=utf-8"
                  #".js" "text/javascript; charset=utf-8" #".mjs" "text/javascript; charset=utf-8"
                  #".css" "text/css; charset=utf-8" #".json" "application/json"
                  #".svg" "image/svg+xml" #".png" "image/png" #".jpg" "image/jpeg"
                  #".woff2" "font/woff2" #".txt" "text/plain; charset=utf-8")
            ext "application/octet-stream"))

;; immutable-wasm? : string? bytes? -> boolean?
;;   Trust a content-addressed URL only after checking its embedded digest.
(define (immutable-wasm? name bs)
  (define match (regexp-match #px"(?:^|/)([a-f0-9]{40}|[a-f0-9]{64})[.]wasm$" name))
  (and match
       (equal? (cadr match) (if (= (string-length (cadr match)) 40)
                               (sha1 (open-input-bytes bs)) (digest bs)))))

;; atomic-write : path-string? bytes? -> boolean?
;;   Replace a file atomically, preserving its timestamp when bytes are unchanged.
(define (atomic-write path bs)
  (cond
    [(and (file-exists? path) (equal? (file->bytes path) bs)) #f]
    [else
     (define temporary (make-temporary-file ".deployment-~a" #f (path-only path)))
     (dynamic-wind void
                   (lambda ()
                     (call-with-output-file temporary #:exists 'truncate
                       (lambda (out) (write-bytes bs out)))
                     (rename-file-or-directory temporary path #t))
                   (lambda () (when (file-exists? temporary) (delete-file temporary))))
     #t]))

;; read-manifest : path-string? -> hash?
;;   Read the portable deployment index, which contains no compiler inputs.
(define (read-manifest root)
  (define manifest (call-with-input-file (contained-file root "deployment.json") read-json))
  (unless (and (hash? manifest) (equal? (hash-ref manifest 'version #f) 1)
               (list? (hash-ref manifest 'files #f))
               (safe-relative? (hash-ref manifest 'entry #f)))
    (error 'deployment "invalid deployment manifest"))
  (define names (map (lambda (entry) (hash-ref entry 'url #f)) (hash-ref manifest 'files)))
  (unless (and (andmap safe-relative? names) (= (length names) (length (remove-duplicates names)))
               (member (hash-ref manifest 'entry) names))
    (error 'deployment "invalid or duplicate deployment URLs"))
  manifest)

;; variant-bytes : path-string? hash? -> bytes?
;;   Verify an object before reuse or serving, including same-size corruption.
(define (variant-bytes root variant)
  (define sha (hash-ref variant 'sha256))
  (define name (hash-ref variant 'object))
  (unless (and (string? sha) (regexp-match? #px"^[a-f0-9]{64}$" sha)
               (member name (list (string-append "objects/" sha) (string-append "objects/" sha ".br"))))
    (error 'deployment "invalid object identity"))
  (define bs (file->bytes (contained-file root name)))
  (unless (and (= (bytes-length bs) (hash-ref variant 'bytes)) (equal? (digest bs) sha))
    (error 'deployment "object digest or size mismatch: ~a" name))
  bs)
