#lang racket/base

(require json racket/cmdline racket/file racket/list racket/path racket/string
         "brotli.rkt" "common.rkt")
(provide prepare-deployment main)

;; wasm-references : bytes? -> (listof string?)
;;   Collect literal local Wasm URLs from a generated WebRacket loader.
(define (wasm-references html)
  (remove-duplicates
   (for/list ([literal (in-list (regexp-match* #px"\"[^\"\r\n]+[.]wasm\"|'[^'\r\n]+[.]wasm'"
                                               (bytes->string/utf-8 html)))])
     (define name (if (string-prefix? literal "\"") (string->jsexpr literal)
                      (substring literal 1 (sub1 (string-length literal)))))
     (unless (safe-relative? name) (error 'prepare-deployment "nonlocal Wasm URL: ~e" name))
     name)))

;; prepare-deployment : path-string? path-string? [#:assets list? #:quality integer?] -> hash?
;;   Publish original and Brotli representations, then atomically switch the manifest.
;;   Additional assets default to none; Brotli quality defaults to 11.
(define (prepare-deployment host dest #:assets [assets '()] #:quality [quality 11])
  (unless (and (exact-integer? quality) (<= 0 quality 11))
    (raise-argument-error 'prepare-deployment "integer in [0, 11]" quality))
  (define started (current-inexact-monotonic-milliseconds))
  (define source (path->complete-path host))
  (define root (path->complete-path dest))
  (define source-root (path-only source))
  (define entry (path->string (file-name-from-path source)))
  (define html (file->bytes (contained-file source-root entry)))
  (define names (sort (remove-duplicates (append (list entry) (wasm-references html) assets)) string<?))
  ;; Read every source before writing: an incomplete build cannot replace a deployment.
  (define inputs (for/list ([name (in-list names)])
                   (cons name (file->bytes (contained-file source-root name)))))
  (make-directory* root)
  (define objects (contained-file root "objects"))
  (make-directory* objects)
  (define manifest-path (contained-file root "deployment.json"))
  (define previous (and (file-exists? manifest-path) (read-manifest root)))
  (define settings (hasheq 'encoder "libbrotli-one-shot" 'version brotli-version
                           'format 1 'quality quality 'window 22 'mode 0))
  (define compressed 0)
  (define reused 0)
  ;; store-object : bytes? string? -> hash?
  ;;   Store each immutable object once, repairing damaged cached bytes if necessary.
  (define (store-object bs suffix)
    (define sha (digest bs))
    (define name (string-append "objects/" sha suffix))
    (atomic-write (contained-file root name) bs)
    (hasheq 'object name 'sha256 sha 'bytes (bytes-length bs)))
  (define files
    (for/list ([input (in-list inputs)])
      (define name (car input))
      (define bs (cdr input))
      (define identity (store-object bs ""))
      (define old (and previous
                       (findf (lambda (file)
                                (and (equal? name (hash-ref file 'url))
                                     (equal? settings (hash-ref file 'brotli #f))
                                     (equal? identity (hash-ref file 'identity))))
                              (hash-ref previous 'files))))
      (define cached
        (and old
             (with-handlers ([exn:fail? (lambda (_) #f)])
               (define br (variant-bytes root (hash-ref old 'br)))
               (and (verify-brotli br bs) br))))
      (define br
        (cond [cached (set! reused (add1 reused)) cached]
              [else
               (set! compressed (add1 compressed))
               (define result (compress-brotli bs quality))
               (unless (verify-brotli result bs)
                 (error 'prepare-deployment "Brotli round trip failed: ~a" name))
               result]))
      (hasheq 'url name 'type (media-type name) 'immutable (immutable-wasm? name bs) 'brotli settings
            'identity identity 'br (store-object br ".br"))))
  ;; Keep verified immutable URLs used by older loaders. Stable URLs follow the new build.
  (define retained
    (if previous
        (for/list ([file (in-list (hash-ref previous 'files))]
                   #:when (and (hash-ref file 'immutable #f) (not (member (hash-ref file 'url) names))))
          (unless (immutable-wasm? (hash-ref file 'url) (variant-bytes root (hash-ref file 'identity)))
            (error 'prepare-deployment "invalid retained immutable URL"))
          (variant-bytes root (hash-ref file 'br))
          file)
        '()))
  (define manifest (hasheq 'version 1 'entry entry 'brotli settings
                         'files (sort (append files retained) string<? #:key (lambda (f) (hash-ref f 'url)))))
  (define changed (if (equal? manifest previous) #f
                      (atomic-write manifest-path (jsexpr->bytes manifest))))
  (hasheq 'manifest (path->string manifest-path) 'files (length files) 'retained (length retained)
        'compressed compressed 'reused reused 'published changed
        'identityBytes (for/sum ([f (in-list files)]) (hash-ref (hash-ref f 'identity) 'bytes))
        'brotliBytes (for/sum ([f (in-list files)]) (hash-ref (hash-ref f 'br) 'bytes))
        'elapsedSeconds (/ (- (current-inexact-monotonic-milliseconds) started) 1000.0)))

;; main : -> void?
;;   Prepare a deployment from public files without loading the compiler.
(define (main)
  (define dest #f)
  (define quality 11)
  (define assets '())
  (command-line #:program "webracket precompress"
                #:once-each
                [("--dest") directory "Prepared deployment directory" (set! dest directory)]
                [("--quality") number "Brotli quality, 0 to 11 (default 11)" (set! quality (string->number number))]
                #:multi
                [("--asset") name "Additional file relative to the HTML directory" (set! assets (cons name assets))]
                #:args (host)
                (unless dest (error 'precompress "--dest is required"))
                (write-json (prepare-deployment host dest #:assets assets #:quality quality))
                (newline)))
(module+ main (main))
