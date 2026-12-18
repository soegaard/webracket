#lang racket/base

;; Run through tools/verify-separate.py tests with an explicit --racket.
(require json racket/match racket/file racket/list racket/runtime-path racket/system
         rackunit "run.rkt")

(define-runtime-path root "../..")
(define-runtime-path here ".")

;; hoot-binding : datum? -> datum?
;;   Translate declarations and byte literals only. Hoot records retain
;;   inherited fields, the parent predicate and mutable planet accessors.
(define (hoot-binding form)
  (match form
    ['(struct leaf (val))
     '(define-tree-type <leaf> #:extensible? #t (leaf val) leaf? (val leaf-val))]
    ['(struct node leaf (left right))
     '(define-tree-type <node> #:parent <leaf> (node val left right) node?
        (left node-left) (right node-right))]
    ['(struct body (x y z vx vy vz mass) #:mutable #:constructor-name make-body)
     '(define-record-type <body> (make-body x y z vx vy vz mass) body?
        (x body-x set-body-x!) (y body-y set-body-y!) (z body-z set-body-z!)
        (vx body-vx set-body-vx!) (vy body-vy set-body-vy!) (vz body-vz set-body-vz!)
        (mass body-mass set-body-mass!))]
    [`(define expected-bitmap ,(? bytes? bs))
     `(define expected-bitmap (apply bytevector ',(bytes->list bs)))]
    [_ form]))

;; hoot-supported? : symbol? -> boolean?
;;   Require the representation being benchmarked on the target itself.
(define (hoot-supported? name)
  (not (eq? name 'nbody-flvector)))

;; emit-inputs! : symbol? list? procedure? -> void?
;;   Use ordinary Racket modules and Hoot's Scheme base library. Neither
;;   module setup nor writing the 36 answers is part of a timed batch.
(define (emit-inputs! name bindings batch)
  (define top-level? (eq? name 'takr))
  (define local-bindings (if top-level? '() bindings))
  (define native
    `(module benchmark racket/base
       ,@(if (null? (native-requires name)) '() `((require ,@(native-requires name))))
       ,@(if top-level? bindings '())
       (define bench-clock
         (if (getenv "BENCH_NATIVE_BYTES")
             (lambda () (current-memory-use 'cumulative))
             current-inexact-monotonic-milliseconds))
       (define bench-samples (make-vector 36))
       (write
        (let ()
          ,@local-bindings
          (let samples ([left 36] [answers '()])
            (if (zero? left)
                answers
                (let* ([start (bench-clock)] [answer ,(batch '(sub1 n))] [end (bench-clock)])
                  (vector-set! bench-samples (- 36 left) (- end start))
                  (samples (sub1 left) (cons answer answers)))))))
       (for ([v (in-vector bench-samples)]) (eprintf "SAMPLE ~a\n" v))))
  (write-to-file native (format "~a.native.rkt" name))
  (when (hoot-supported? name)
    (emit-hoot! name bindings local-bindings batch top-level?)))

;; emit-hoot! : symbol? list? list? procedure? boolean? -> void?
;;   Emit only workloads supported by the Hoot target libraries.
(define (emit-hoot! name bindings local-bindings batch top-level?)
  (define extra
    (case name
      [(nbody-struct) '((scheme inexact))]
      [(binarytrees-struct)
       '((rename (only (hoot records) define-record-type) (define-record-type define-tree-type))
         (rename (only (scheme base) = + - *)
                 (= unsafe-fx=) (+ unsafe-fx+) (- unsafe-fx-) (* unsafe-fx*)))]
      [(hash-remove hash-iterate)
       '((rename (only (hoot hashtables) make-eq-hashtable hashtable-size hashtable-copy
                       hashtable-delete! hashtable-set! hashtable-for-each)
                 (make-eq-hashtable hasheq) (hashtable-size hash-count)))]
      [(mandelbrot-generic)
       '((rename (only (scheme base) inexact open-output-bytevector get-output-bytevector write-u8)
                 (inexact exact->inexact) (open-output-bytevector open-output-bytes)
                 (get-output-bytevector get-output-bytes) (write-u8 write-byte))
         (rename (only (hoot bitwise) logand ash)
                 (logand bitwise-and) (ash arithmetic-shift))
         (rename (only (hoot bytevectors) bytevector=?) (bytevector=? bytes=?)))]
      [(strcat)
       '((rename (only (scheme base) open-output-bytevector string->utf8 write-bytevector)
                 (open-output-bytevector open-output-bytes) (string->utf8 string->bytes/utf-8)
                 (write-bytevector display)))]
      [(hash hash2)
       '((rename (only (hoot hashtables) make-hashtable hashtable-set! hashtable-ref hashtable-for-each)
                 (make-hashtable make-hash) (hashtable-set! hash-set!)))]
      [(meteor)
       '((only (hoot lists) sort)
         (rename (only (hoot bitwise) logand logior ash)
                 (logand bitwise-and) (logior bitwise-ior) (ash arithmetic-shift))
         (rename (only (scheme base) cons car cdr set-car! set-cdr! truncate/
                       make-bytevector bytevector-u8-ref bytevector-u8-set! utf8->string)
                 (cons mcons) (car mcar) (cdr mcdr) (set-car! set-mcar!) (set-cdr! set-mcdr!)
                 (truncate/ quotient/remainder) (make-bytevector make-bytes)
                 (bytevector-u8-ref bytes-ref) (bytevector-u8-set! bytes-set!)
                 (utf8->string bytes->string/utf-8)))]
      [(sum1 read1) '((scheme read))]
      [(fft ray moments spectralnorm nbody partialsums nucleic) '((scheme inexact))]
      [(pi chudnovsky)
       '((rename (only (scheme base) exact-integer-sqrt)
                 (exact-integer-sqrt integer-sqrt/remainder)))]
      [(bv2string)
       '((rename (only (scheme base) make-bytevector bytevector-u8-set! utf8->string string->utf8)
                 (make-bytevector make-bytes) (bytevector-u8-set! bytes-set!)
                 (utf8->string bytes->string/utf-8) (string->utf8 string->bytes/utf-8)))]
      [(nsievebits)
       '((rename (only (scheme base) make-bytevector bytevector-u8-ref bytevector-u8-set!)
                 (make-bytevector make-bytes) (bytevector-u8-ref bytes-ref)
                 (bytevector-u8-set! bytes-set!))
         (rename (only (hoot bitwise) logand lognot ash)
                 (logand bitwise-and) (lognot bitwise-not) (ash arithmetic-shift)))]
      [(mbrot-z) '((scheme complex))]
      [(parsing) '((scheme char))]
      [(nqueens) '((scheme write))]
      [else      '()]))
  (call-with-output-file (format "~a.scm" name)
    (lambda (out)
      (writeln `(import (scheme base) (scheme cxr) ,@extra (hoot ffi)) out)
      (writeln '(define-foreign tick "bench" "tick" -> f64) out)
      (when (memq name '(nbody-struct binarytrees-struct
                         mandelbrot-generic hash-remove hash-iterate))
        (display (file->string (build-path here "hoot-racket3.scm")) out))
      (case name
        [(hash-remove hash-iterate)
         (writeln '(define (sub1 n) (- n 1)) out)
         (display (file->string (build-path here "hoot-racket3-hash.scm")) out)]
        [(mandelbrot-generic)
         (writeln '(define (fprintf port fmt width height)
                     (write-bytevector
                      (string->utf8 (string-append "P4\n" (number->string width) " "
                                                   (number->string height) "\n")) port)) out)]
        [(strcat)
         (writeln '(define (sub1 n) (- n 1)) out)
         ;; Hoot 0.10's port-position fails on a bytevector port in append
         ;; mode. The position is the length because this port never seeks.
         (writeln '(define (file-position* port)
                     (bytevector-length (get-output-bytevector port))) out)]
        [(hash hash2)
         ;; Preserve the lazy failure thunk even when the stored value is false.
         (for ([form '((define (add1 x) (+ x 1))
                       (define (sub1 x) (- x 1))
                       (define (hash-for-each table f) (hashtable-for-each f table))
                       (define missing (list 'missing))
                       (define (hash-ref table key . failure)
                         (let ((v (hashtable-ref table key missing)))
                           (cond ((not (eq? v missing)) v)
                                 ((pair? failure) ((car failure)))
                                 (else (error "missing key" key))))))])
           (writeln form out))]
        [(except)
         ;; Unwind before dispatch, re-raising unmatched symbols outside the handler.
         (writeln '(define-syntax with-handlers
                     (syntax-rules ()
                       ((_ ((pred handler) ...) body ...)
                        (with-exception-handler
                         (lambda (e) (cond ((pred e) (handler e)) ... (else (raise e))))
                         (lambda () body ...) #:unwind? #t)))) out)]
        [(meteor) (display (file->string (build-path here "hoot-meteor.scm")) out)])
      (when top-level?
        (for ([form bindings]) (writeln form out)))
      (writeln
       `(let ()
          ,@(map hoot-binding local-bindings)
          (let samples ([left 36] [answers '()])
            (if (zero? left)
                answers
                (begin
                  (tick)
                  (let ([answer ,(batch '(- n 1))])
                    (tick)
                    (samples (- left 1) (cons answer answers)))))))
       out))))

;; native-build! : string? -> real?
;;   Time reading, compiling and serializing a fresh module in a loaded Racket.
(define (native-build! name)
  (define start (current-inexact-monotonic-milliseconds))
  (define compiled (compile (file->value (string-append name ".native.rkt"))))
  (write-to-file compiled (string-append name ".zo") #:exists 'truncate)
  (- (current-inexact-monotonic-milliseconds) start))

;; builds : (listof string?) procedure? -> hash?
;;   Discard one warmup, then rotate the first program in each round.
(define (builds names build!)
  (define times (make-hash))
  (build! (car names))
  (for ([round (in-range 3)])
    (define offset (modulo round (length names)))
    (for ([name (in-list (append (drop names offset) (take names offset)))])
      (define ms (build! name))
      (hash-update! times (string->symbol name) (lambda (xs) (append xs (list ms))) '())))
  times)

;; compare! : path? path? -> void?
;;   Compile identical workloads, then run all three engines in fresh processes.
(define (compare! work output)
  (define guile
    (path->complete-path (or (getenv "GUILE_HOOT") ".local-tools/guile-hoot") root))
  (define hoot
    (path->complete-path
     (or (getenv "HOOT_RUNTIME") ".local-tools/hoot-0.10.0/share/guile-hoot/0.10.0") root))
  (define executable (find-system-path 'exec-file))
  (printf "Comparison output ~a\n" output)
  (flush-output)
  (define cases
    (for/list ([j (in-list (selected-jobs))])
      (prepare! j work #:batches 36 #:emit emit-inputs!)))
  (define names (map (lambda (row) (hash-ref row 'name)) cases))
  (define-values (shared excluded)
    (partition (lambda (n) (hoot-supported? (string->symbol n))) names))
  (for ([n excluded])
    (printf "Skipping Hoot for ~a (no native flvectors)\n" n)
    (check-false (file-exists? (string-append n ".scm"))))
  (unless (or (null? shared)
              (and (file-exists? guile) (file-exists? (build-path hoot "reflect-js" "reflect.js"))))
    (error 'compare! "set GUILE_HOOT and HOOT_RUNTIME to the Hoot compiler wrapper and runtime directory"))
  (define native
    (parameterize ([current-namespace (make-base-namespace)])
      (builds names native-build!)))
  (define web
    (parameterize ([current-directory root])
      (call-with-webracket-expansion-batch
       (lambda ()
         ;; The normal first-program warmup covers the shared core runtime.
         (define reader (findf reader-job? names))
         (when (and reader (not (reader-job? (car names))))
           (compile! work reader))
         (builds names (lambda (name) (compile! work name)))))))
  (call-with-output-file "inputs.json"
    (lambda (out)
      (write-json (hash 'cases cases 'racket (version) 'vm (symbol->string (system-type 'vm))
                        'native native 'web web 'hoot_excluded excluded) out)))
  (parameterize ([current-environment-variables
                  (environment-variables-copy (current-environment-variables))])
    (putenv "GUILE_AUTO_COMPILE" "0")
    (putenv "XDG_CACHE_HOME" (path->string (build-path work "cache")))
    (unless (or (null? shared) (apply system* guile (build-path here "compile-hoot.scm") shared))
      (error 'compare! "Hoot build failed")))
  (unless (system* (find-executable-path "python3") "-B" (build-path here "compare.py")
                   executable hoot output)
    (error 'compare! "benchmark verification failed"))
  (define report (call-with-input-file (build-path output "samples.json") read-json))
  (check-equal? (hash-count (hash-ref report 'cases)) (length names))
  (unless (null? excluded)
    (check-true (file-exists? (build-path output "without-hoot.csv")))
    (for ([n excluded])
      (define row (hash-ref (hash-ref report 'cases) (string->symbol n)))
      (check-false (hash-has-key? row 'hoot))))
  (for ([file '("index.html" "web-vs-hoot.html" "results.md" "comparison.csv")])
    (check-true (positive? (file-size (build-path output file))) file))
  (for* ([name (in-list names)] [engine '(web hoot native)]
         #:unless (and (eq? engine 'hoot) (member name excluded)))
    (define row (hash-ref (hash-ref (hash-ref report 'cases) (string->symbol name)) engine))
    (check-equal? (length (hash-ref row 'build_ms)) 3)
    (check-equal? (map length (hash-ref row 'batches_ms)) '(36 36 36))))

(module+ test
  (define dir (simplify-path (build-path root "local" "closure-benchmarks")))
  (make-directory* dir)
  (define output (make-temporary-file "comparison-~a" 'directory dir))
  (define work (make-temporary-file "build-~a" 'directory output))
  (dynamic-wind
    void
    (lambda ()
      (parameterize ([current-directory work])
        (compare! work output)
        (printf "Three-way results ~a\n" output)))
    (lambda () (delete-directory/files work))))
