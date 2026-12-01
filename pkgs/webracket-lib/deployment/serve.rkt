#lang racket/base

(require json net/url racket/async-channel racket/cmdline racket/list racket/string
         web-server/http (prefix-in lift: web-server/dispatchers/dispatch-lift)
         (prefix-in server: web-server/web-server) "common.rkt")
(provide make-deployment-handler make-deployment-dispatcher serve-deployment main)

;; encoding-quality : string? -> (or/c #f real?)
;;   Parse an HTTP qvalue without accepting out-of-range or malformed values.
(define (encoding-quality text)
  (and (regexp-match? #px"^(?:0(?:[.][0-9]{0,3})?|1(?:[.]0{0,3})?)$" text)
       (string->number text)))

;; select-encoding : (or/c #f string?) boolean? -> (or/c #f symbol?)
;;   Honor explicit exclusions, wildcard weights, and the identity fallback.
(define (select-encoding accept brotli?)
  (define weights (make-hash))
  (when accept
    (for ([item (in-list (string-split (string-downcase accept) ","))])
      (define parts (map string-trim (string-split item ";")))
      (when (pair? parts)
        (define q (cond [(null? (cdr parts)) 1]
                        [(and (= (length parts) 2) (string-prefix? (cadr parts) "q="))
                         (or (encoding-quality (substring (cadr parts) 2)) 0)]
                        [else 0]))
        ;; Conservatively retain an explicit exclusion if a token is repeated.
        (hash-update! weights (car parts) (lambda (old) (min old q)) q))))
  (define br (if (and accept brotli?) (hash-ref weights "br" (hash-ref weights "*" 0)) 0))
  (define identity (hash-ref weights "identity" (if (equal? (hash-ref weights "*" #f) 0) 0 1)))
  (cond [(and (> br 0) (>= br identity)) 'br]
        [(> identity 0) 'identity]
        [(> br 0) 'br]
        [else #f]))

;; request-header : request? bytes? -> (or/c #f string?)
;;   Join repeated HTTP fields before negotiating a representation.
(define (request-header req name)
  (define values (for/list ([h (in-list (request-headers/raw req))]
                           #:when (string-ci=? (bytes->string/latin-1 (header-field h)) (bytes->string/latin-1 name)))
                   (bytes->string/latin-1 (header-value h))))
  (and (pair? values) (string-join values ",")))

;; make-deployment-handler : path-string? [#:brotli? boolean? #:log procedure?] -> procedure?
;;   Verify and load one deployment snapshot before accepting requests.
;;   Brotli negotiation defaults to enabled; request logging defaults to no-op.
(define (make-deployment-handler directory #:brotli? [brotli? #t] #:log [log void])
  (define manifest (read-manifest directory))
  (define files
    (for/hash ([entry (in-list (hash-ref manifest 'files))])
      (define name (hash-ref entry 'url))
      (define identity (variant-bytes directory (hash-ref entry 'identity)))
      (define br (variant-bytes directory (hash-ref entry 'br)))
      (unless (and (equal? (hash-ref entry 'type) (media-type name))
                   (equal? (hash-ref entry 'immutable) (immutable-wasm? name identity)))
        (error 'serve-deployment "invalid media type or cache policy: ~a" name))
      (values name (hash-set* entry 'identity-body identity 'br-body br))))
  (lambda (req)
    (define method (request-method req))
    (define parts (url-path (request-uri req)))
    (define raw-name (string-join (map (lambda (p) (format "~a" (path/param-path p))) parts) "/"))
    (define name (if (or (string=? raw-name "") (string=? raw-name "/"))
                     (hash-ref manifest 'entry) raw-name))
    (define entry (and (safe-relative? name) (andmap (lambda (p) (null? (path/param-param p))) parts)
                       (hash-ref files name #f)))
    ;; reply : integer? bytes? (listof header?) bytes? symbol? -> response?
    ;;   Emit byte-accurate lengths; HEAD and 304 never send a representation body.
    (define (reply status mime headers body encoding)
      (define no-body? (or (bytes=? method #"HEAD") (= status 304)))
      (define response-headers
        (append headers (if (= status 304) '()
                            (list (header #"Content-Length" (string->bytes/utf-8 (number->string (bytes-length body))))))))
      (log (hash 'file name 'status status 'encoding (symbol->string encoding)
                 'acceptEncoding (or (request-header req #"Accept-Encoding") 'null)
                 'bodyBytes (if no-body? 0 (bytes-length body))))
      (response status (case status [(200) #"OK"] [(304) #"Not Modified"] [(404) #"Not Found"]
                             [(405) #"Method Not Allowed"] [(406) #"Not Acceptable"])
                (current-seconds) mime response-headers
                (lambda (out) (unless no-body? (write-bytes body out)))))
    (cond
      [(not (member method '(#"GET" #"HEAD")))
       (reply 405 #"text/plain" (list (header #"Allow" #"GET, HEAD")) #"Method not allowed\n" 'identity)]
      [(not entry) (reply 404 #"text/plain" '() #"Not found\n" 'identity)]
      [else
       (define encoding (select-encoding (request-header req #"Accept-Encoding") brotli?))
       (define vary (list (header #"Vary" #"Accept-Encoding")))
       (cond
         [(not encoding) (reply 406 #"text/plain" vary #"No acceptable representation\n" 'identity)]
         [else
          (define variant (hash-ref entry encoding))
          (define body (hash-ref entry (if (eq? encoding 'br) 'br-body 'identity-body)))
          (define etag (format "\"~a-~a\"" (hash-ref variant 'sha256) encoding))
          (define headers
            (append vary (if (eq? encoding 'br) (list (header #"Content-Encoding" #"br")) '())
                    (list (header #"ETag" (string->bytes/utf-8 etag))
                          (header #"X-Content-Type-Options" #"nosniff")
                          ;; Range is deliberately ignored: a full 200 is valid for both encodings.
                          (header #"Accept-Ranges" #"none")
                          (header #"Cache-Control" (if (hash-ref entry 'immutable)
                                                        #"public, max-age=31536000, immutable" #"no-cache")))))
          (define condition (request-header req #"If-None-Match"))
          (define matched? (and condition
                                (for/or ([token (in-list (string-split condition ","))])
                                  (member (string-trim token) (list "*" etag (string-append "W/" etag))))))
          (reply (if matched? 304 200) (string->bytes/utf-8 (hash-ref entry 'type)) headers body encoding)])])))

;; make-deployment-dispatcher : path-string? [#:brotli? boolean? #:log procedure?] -> procedure?
;;   Adapt the verified handler to Racket web-server's dispatcher interface.
(define (make-deployment-dispatcher directory #:brotli? [brotli? #t] #:log [log void])
  (lift:make (make-deployment-handler directory #:brotli? brotli? #:log log)))

;; serve-deployment : path-string? [#:port integer? #:listen-ip string? #:brotli? boolean? #:log procedure? #:certificate path-string? #:key path-string?] -> (values procedure? integer?)
;;   Start an HTTP server; defaults are port 8000, loopback, and Brotli enabled.
;;   Certificate and key both default to #f; supplying both enables HTTPS.
(define (serve-deployment directory #:port [port 8000] #:listen-ip [ip "127.0.0.1"]
                          #:brotli? [brotli? #t] #:log [log void]
                          #:certificate [certificate #f] #:key [key #f])
  (unless (eq? (not certificate) (not key))
    (error 'serve-deployment "supply both certificate and key for HTTPS"))
  (define dispatch (make-deployment-dispatcher directory #:brotli? brotli? #:log log))
  (define ready (make-async-channel))
  (define stop (server:serve #:dispatch dispatch #:port port #:listen-ip ip #:confirmation-channel ready
                            #:dispatch-server-connect@
                            (if certificate (server:make-ssl-connect@ certificate key)
                                server:raw:dispatch-server-connect@)))
  (define actual-port (async-channel-get ready))
  (when (exn? actual-port) (stop) (raise actual-port))
  (values stop actual-port))

;; main : -> void?
;;   Serve a prepared snapshot without compiler sources, caches, or a Brotli encoder.
(define (main)
  (define port 8000)
  (define ip "127.0.0.1")
  (define brotli? #t)
  (define log? #f)
  (define certificate #f)
  (define key #f)
  (define lock (make-semaphore 1))
  ;; emit : hash? -> void?
  ;;   Keep machine-readable startup and request records on complete lines.
  (define (emit record)
    (call-with-semaphore lock (lambda () (write-json record) (newline) (flush-output))))
  (command-line #:program "webracket serve" #:once-each
                [("--port") number "HTTP port (default 8000; 0 selects a free port)" (set! port (string->number number))]
                [("--listen") address "Listen address (default 127.0.0.1)" (set! ip address)]
                [("--identity-only") "Disable Brotli negotiation for comparison" (set! brotli? #f)]
                [("--log-requests") "Emit JSON request records" (set! log? #t)]
                [("--certificate") file "PEM certificate for HTTPS (also requires --key)" (set! certificate file)]
                [("--key") file "PEM private key for HTTPS" (set! key file)]
                #:args (directory)
                (define-values (stop actual-port)
                  (serve-deployment directory #:port port #:listen-ip ip #:brotli? brotli?
                                    #:certificate certificate #:key key
                                    #:log (if log? (lambda (r) (emit (hash-set r 'event "request"))) void)))
                (emit (hash 'event "ready" 'port actual-port 'scheme (if certificate "https" "http")
                            'entry (hash-ref (read-manifest directory) 'entry)))
                (dynamic-wind void (lambda () (sync never-evt)) stop)))
(module+ main (main))
