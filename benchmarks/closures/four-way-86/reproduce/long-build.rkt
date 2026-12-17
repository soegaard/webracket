#lang racket/base

;; Run through tools/verify-separate.py tests with an explicit --racket.
(require json racket/file racket/list racket/runtime-path racket/system
         rackunit "../../../benchmarks/closures/run.rkt")

(define-runtime-path root "../../..")
(define-runtime-path here ".")

;; emit-inputs! : symbol? list? procedure? -> void?
;;   Use ordinary Racket modules and Hoot's Scheme base library. Neither
;;   module setup nor writing the 36 answers is part of a timed batch.
(define (emit-inputs! name bindings batch)
  (define native
    `(module benchmark racket/base
       (define bench-clock
         (if (getenv "BENCH_NATIVE_BYTES")
             (lambda () (current-memory-use 'cumulative))
             current-inexact-monotonic-milliseconds))
       (define bench-samples (make-vector 36))
       (write
        (let ()
          ,@bindings
          (let samples ([left 36] [answers '()])
            (if (zero? left)
                answers
                (let* ([start (bench-clock)] [answer ,(batch '(sub1 n))] [end (bench-clock)])
                  (vector-set! bench-samples (- 36 left) (- end start))
                  (samples (sub1 left) (cons answer answers)))))))
       (for ([v (in-vector bench-samples)]) (eprintf "SAMPLE ~a\n" v))))
  (write-to-file native (format "~a.native.rkt" name))
  (call-with-output-file (format "~a.chez.ss" name)
    (lambda (out)
      (writeln '(import (chezscheme)) out)
      (writeln '(define (bench-ns t) (+ (* (time-second t) 1000000000) (time-nanosecond t))) out)
      (writeln '(define probe (getenv "BENCH_NATIVE_BYTES")) out)
      (writeln '(define (bench-clock) (if probe (bytes-allocated) (bench-ns (current-time 'time-monotonic)))) out)
      (writeln '(define bench-samples (make-vector 36)) out)
      (writeln
       `(write (let ()
          ,@bindings
          (let samples ([left 36] [answers '()])
            (if (zero? left)
                answers
                (let* ([start (bench-clock)] [answer ,(batch '(- n 1))] [end (bench-clock)])
                  (vector-set! bench-samples (- 36 left) (- end start))
                  (samples (- left 1) (cons answer answers))))))) out)
      (writeln '(vector-for-each (lambda (v) (fprintf (current-error-port) "SAMPLE ~a~%" v)) bench-samples) out)))
  (define extra
    (case name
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
      (writeln
       `(let ()
          ,@bindings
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
;;   Build each extended workload once for execution only.
(define (builds names build!)
  (define times (make-hash))

  (for ([round (in-range 1)])
    (define offset (modulo round (length names)))
    (for ([name (in-list (append (drop names offset) (take names offset)))])
      (define ms (build! name))
      (hash-update! times (string->symbol name) (lambda (xs) (append xs (list ms))) '())))
  times)

;; compare! : path? path? -> void?
;;   Prepare all four inputs and build the Racket, WebRacket and Hoot programs.
(define (compare! work output)
  (define guile
    (path->complete-path (or (getenv "GUILE_HOOT") ".local-tools/guile-hoot") root))
  (define hoot
    (path->complete-path
     (or (getenv "HOOT_RUNTIME") ".local-tools/hoot-0.10.0/share/guile-hoot/0.10.0") root))
  (unless (and (file-exists? guile) (file-exists? (build-path hoot "reflect-js" "reflect.js")))
    (error 'compare! "set GUILE_HOOT and HOOT_RUNTIME to the Hoot compiler wrapper and runtime directory"))
  (printf "Comparison output ~a\n" output)
  (flush-output)
  (define cases
    (for/list ([j (in-list (selected-jobs "active86"))])
      (prepare! j work #:batches 36 #:emit emit-inputs!)))
  (define names (map (lambda (row) (hash-ref row 'name)) cases))
  (check-equal? (length names) 86)
  (define native
    (parameterize ([current-namespace (make-base-namespace)])
      (builds names native-build!)))
  (printf "native ready\n")(flush-output)
  (define web
    (parameterize ([current-directory root])
      (builds names (lambda (name) (compile! work name)))))
  (printf "web ready\n")(flush-output)
  (call-with-output-file "inputs.json"
    (lambda (out)
      (write-json (hash 'cases cases 'racket (version) 'vm (symbol->string (system-type 'vm))
                        'native native 'web web) out)))
  (parameterize ([current-environment-variables
                  (environment-variables-copy (current-environment-variables))])
    (putenv "GUILE_AUTO_COMPILE" "0")
    (putenv "XDG_CACHE_HOME" (path->string (build-path work "cache")))
    (unless (apply system* guile (build-path here "compile-hoot.scm") names)
      (error 'compare! "Hoot build failed")))
  (check-equal? (length (file->lines "hoot-builds.txt")) (length names)))
(define-runtime-path work "work")
(module+ test
  (parameterize ([current-directory work]) (compare! work work)))
