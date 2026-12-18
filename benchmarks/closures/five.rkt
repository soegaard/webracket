#lang racket/base

;; Emit two more targets from the same bindings and timed loop as compare.rkt.
(require json racket/file racket/list racket/match racket/runtime-path racket/string
         rackunit "run.rkt")

(define-runtime-path here ".")
(define-runtime-path root "../..")

;; chez-binding : datum? -> datum?
;;   Use Chez record declarations and bytevector literals.
(define (chez-binding form)
  (match form
    ['(struct leaf (val))
     '(define-record-type (leaf-type leaf leaf?) (fields (immutable val leaf-val)))]
    ['(struct node leaf (left right))
     '(define-record-type (node-type node node?) (parent leaf-type)
        (fields (immutable left node-left) (immutable right node-right)))]
    ['(struct body (x y z vx vy vz mass) #:mutable #:constructor-name make-body)
     '(define-record-type (body make-body body?)
        (fields (mutable x body-x set-body-x!) (mutable y body-y set-body-y!)
                (mutable z body-z set-body-z!) (mutable vx body-vx set-body-vx!)
                (mutable vy body-vy set-body-vy!) (mutable vz body-vz set-body-vz!)
                (mutable mass body-mass set-body-mass!)))]
    [`(define expected-bitmap ,(? bytes? bs))
     `(define expected-bitmap (bytevector ,@(bytes->list bs)))]
    [_ form]))

;; preamble : symbol? symbol? output-port? -> void?
;;   Supply host-specific declarations and spellings before the kernel.
(define (preamble host name out)
  (define source (build-path here (format "~a-prelude.scm" host)))
  (for ([group (in-list (file->list source))] #:when (memq name (car group)))
    (for ([form (in-list (cdr group))]) (writeln form out)))
  (when (eq? host 'chez)
    (when (memq name '(nbody-struct nbody-flvector binarytrees-struct mandelbrot-generic hash-iterate))
      (display (file->string (build-path here "hoot-racket3.scm")) out))
    (when (eq? name 'meteor)
      (define macros (file->string (build-path here "hoot-meteor.scm")))
      (display (string-replace (string-replace macros "#:when" "when")
                               "(syntax-rules ()" "(syntax-rules (when)") out))))

;; bigloo-binding : datum? -> datum?
;;   Translate field declarations to native accessors or Bigloo records.
(define (bigloo-binding form)
  (match form
    ['(struct body (x y z vx vy vz mass) #:mutable #:constructor-name make-body)
     '(begin (define-struct body x y z vx vy vz mass)
             (define set-body-x! body-x-set!) (define set-body-y! body-y-set!)
             (define set-body-z! body-z-set!) (define set-body-vx! body-vx-set!)
             (define set-body-vy! body-vy-set!) (define set-body-vz! body-vz-set!))]
    [`(define-syntax-rule (deffield . ,_) ,_) '(begin)]
    [`(deffield ,index ,getter ,setter)
     `(begin (define (,getter b) (unsafe-flvector-ref b ,index))
             (define (,setter b x) (unsafe-flvector-set! b ,index x)))]
    [_ form]))

;; emit! : symbol? list? procedure? -> void?
;;   Keep all 36 answers live and write them after measurement.
(define (emit! name bindings batch)
  (define top? (eq? name 'takr))
  (define local (if top? '() bindings))
  (define body (batch '(- n 1)))
  (call-with-output-file (format "~a.chez.ss" name) #:exists 'truncate
    (lambda (out)
      (displayln "#!chezscheme" out)
      (writeln (if (eq? name 'mandelbrot-generic)
                   '(import (rename (chezscheme) (fprintf print-sample)))
                   '(import (chezscheme))) out)
      (when top? (for ([form bindings]) (writeln form out)))
      (writeln '(define (bench-ns t) (+ (* (time-second t) 1000000000) (time-nanosecond t))) out)
      (writeln '(define probe (getenv "BENCH_NATIVE_BYTES")) out)
      (writeln '(define (bench-clock)
                  (if probe (+ (bytes-allocated) (bytes-deallocated))
                      (bench-ns (current-time 'time-monotonic)))) out)
      (writeln '(define bench-samples (make-vector 36)) out)
      (displayln "(write (let ()" out)
      (preamble 'chez name out)
      (for ([form local])
        (cond
          [(eq? name 'meteor)
           (displayln (string-replace (format "~s" form) "#:when" "when") out)]
          [else (writeln (chez-binding form) out)]))
      (writeln
       `(let samples ([left 36] [answers '()])
          (if (zero? left) answers
              (let* ([start (bench-clock)] [answer ,body] [end (bench-clock)])
                (vector-set! bench-samples (- 36 left) (- end start))
                (samples (- left 1) (cons answer answers))))) out)
      (displayln "))" out)
      (writeln `(vector-for-each
                 (lambda (v) (,(if (eq? name 'mandelbrot-generic) 'print-sample 'fprintf)
                              (current-error-port) "SAMPLE ~a~%" v))
                 bench-samples) out)))
  (call-with-output-file (format "~a.bgl.scm" name) #:exists 'truncate
    (lambda (out)
      (writeln '(module benchmark (main bench-main)) out)
      (when top? (for ([form bindings]) (writeln form out)))
      ;; The JS host timestamps the two imports. Compare as unboxed longs
      ;; so the opening marker contributes no Wasm GC constructor.
      (displayln "(define (bench-tick) (if (<llong (current-milliseconds) #l0) (error \"clock\" \"negative\" 0)))" out)
      (preamble 'bigloo name out)
      (writeln
       `(define (bench-main argv)
          (write (let ()
                   ,@(map bigloo-binding local)
                   (let samples ([left 36] [answers '()])
                     (if (zero? left) answers
                         (begin (bench-tick)
                                (let ([answer ,body])
                                  (bench-tick)
                                  (samples (- left 1) (cons answer answers))))))))
          (newline)) out))))

(module+ test
  (define work (path->complete-path
                (or (getenv "FIVE_WORK") "local/closure-benchmarks/five/work") root))
  (make-directory* work)
  (parameterize ([current-directory work])
    (define cases
      (for/list ([j (in-list (selected-jobs))])
        (prepare! j work #:emit emit! #:batches 36)))
    (check-true (pair? cases))
    (call-with-output-file "cases.json" #:exists 'truncate
      (lambda (out) (write-json cases out)))))
