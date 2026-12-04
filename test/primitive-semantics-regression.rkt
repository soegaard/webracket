#lang racket

;; Run via tools/verify-separate.py tests with an explicit --racket. The test
;; exercises the primitives with restricted arity and single-result consumers.
(require json rackunit racket/runtime-path)

(define-runtime-path repo "..")
(define work (make-temporary-file "primitive-semantics-~a" 'directory (build-path repo "local")))
(define source (build-path work "probe.rkt"))
(define native (build-path work "native.rkt"))
(define operations '())

(define definitions
  '((define (outcome thunk)
      (with-handlers ([exn:fail:contract:arity? (lambda (e) 'arity)]
                      [exn:fail:contract? (lambda (e) 'contract)]
                      [exn:fail? (lambda (e) 'failure)])
        (call-with-values thunk (lambda results 'returned))))
    (define (try-call proc args) (outcome (lambda () (apply proc args))))
    (define (port-check)
      (define original (current-output-port))
      (define port (open-output-string))
      (define setter-result
        (dynamic-wind
          void
          (lambda ()
            (list (void? (current-output-port port))
                  (eq? port (current-output-port))
                  (begin (display "setter") #t)))
          (lambda () (current-output-port original))))
      (define parameter-result
        (parameterize ([current-output-port port])
          (display "parameter")
          (eq? port (current-output-port))))
      (list setter-result parameter-result (eq? original (current-output-port))
            (string=? (get-output-string port) "setterparameter")))))

(define cases
  '((not-results (map not (list #f #t 0 '() (void) (box 1))))
    (not-errors (list (try-call not '()) (try-call not '(1 2))))
    (fixnum-boundaries
     (map target-fixnum-under-test '(-536870913 -536870912 0 536870911 536870912 1.0 #f)))
    (fixnum-errors (list (try-call fixnum? '()) (try-call fixnum? '(1 2))))
    (argument-value-checks
     (list (outcome (lambda () (fixnum? (values))))
           (outcome (lambda () (fixnum? (values 1 2))))
           (outcome (lambda () (not (values 1 2))))))
    (argument-effects
     (let ([events '()])
       (define answer (not (begin (set! events '(visited)) #f)))
       (list answer events)))
    (vector-read
     (let ([v (vector 10 20)])
       (define before (vector-ref v 1))
       (vector-set! v 1 30)
       (list before (vector-ref v 1))))
    (vector-errors
     (list (try-call vector-ref (list '#(1)))
           (try-call vector-ref (list '(1) 0))
           (try-call vector-ref (list '#(1) -1))
           (try-call vector-ref (list '#(1) 1))
           (try-call vector-ref (list '#(1) 0.0))
           (try-call vector-ref (list '#(1) 18446744073709551616))))
    (vector-construction
     (let ([fill (box 'fill)])
       (define v (make-vector 2 fill))
       (list (vector->list (make-vector 3)) (vector-length (make-vector 0))
             (immutable? v) (eq? (vector-ref v 0) fill) (eq? (vector-ref v 1) fill))))
    (constructor-errors
     (list (try-call make-vector '()) (try-call make-vector '(1 2 3))
           (try-call make-vector '(-1)) (try-call make-vector '(1.0))
           (try-call make-vector '(18446744073709551616))
           (outcome (lambda () (vector-length (make-vector -1))))
           (outcome (lambda () (vector-length (make-vector 18446744073709551616))))))
    (fresh-boxes
     (let ([a (box 1)] [b (box 1)])
       (set-box! a 9)
       (list (eq? a b) (unbox a) (unbox b))))
    (box-errors (list (try-call box '()) (try-call box '(1 2))))
    (value-counts
     (list (call-with-values (lambda () (values)) list)
           (call-with-values (lambda () (values 1)) list)
           (call-with-values (lambda () (values 1 2)) list)))
    (value-identity
     (let ([a (box 1)])
       (call-with-values (lambda () (values a a)) (lambda (x y) (list (eq? x a) (eq? x y))))))
    (callback-effects
     (let ([events '()])
       (define results
         (call-with-values
           (lambda () (set! events (cons 'producer events)) (values 3 4))
           (lambda (x y) (set! events (cons 'consumer events)) (list x y))))
       (list results (reverse events))))
    (callback-errors
     (list (try-call call-with-values (list (lambda () 1)))
           (try-call call-with-values (list #f list))
           (try-call call-with-values (list (lambda (x) x) list))
           (outcome (lambda () (call-with-values (lambda () (values 1 2)) (lambda (x) x))))))
    (port-behavior (port-check))
    (port-errors (list (try-call current-output-port '(#f))
                       (try-call current-output-port '(#f #f))))))

(define expected
  '((not-results (#t #f #f #f #f #f)) (not-errors (arity arity))
    (fixnum-boundaries (#f #t #t #t #f #f #f)) (fixnum-errors (arity arity))
    (argument-value-checks (arity arity arity)) (argument-effects (#t (visited)))
    (vector-read (20 30)) (vector-errors (arity contract contract contract contract contract))
    (vector-construction ((0 0 0) 0 #f #t #t))
    (constructor-errors (arity arity contract contract failure contract failure))
    (fresh-boxes (#f 9 1)) (box-errors (arity arity))
    (value-counts (() (1) (1 2))) (value-identity (#t #t))
    (callback-effects ((3 4) (producer consumer)))
    (callback-errors (arity contract arity arity))
    (port-behavior ((#t #t #t) #t #t #t))
    (port-errors (contract arity))))

;; write-source : path? boolean? -> void?
;;   Emit the same probe with an explicit target-range oracle for the native control.
(define (write-source path native?)
  (call-with-output-file path
    (lambda (out)
      (when native? (displayln "#lang racket/base" out))
      ;; Host fixnums have a different range. Only the native control substitutes
      ;; this independently expressed target predicate; Wasm tests real fixnum?.
      (write (if native?
                 '(define (target-fixnum-under-test n)
                    (and (exact-integer? n) (<= -536870912 n 536870911)))
                 '(define target-fixnum-under-test fixnum?)) out)
      (newline out)
      (for ([form (in-list definitions)]) (write form out) (newline out))
      (write `(displayln (list ,@(for/list ([entry (in-list cases)])
                                 `(list ',(car entry) ,(cadr entry))))) out)
      (newline out))))

;; invoke! : string? path? list? -> string?
;;   Save actual output and timings, failing on subprocess or diagnostic errors.
(define (invoke! label executable args)
  (define out (open-output-string))
  (define err (open-output-string))
  (define start (current-inexact-monotonic-milliseconds))
  (define status
    (parameterize ([current-directory repo] [current-output-port out] [current-error-port err]
                   [current-environment-variables (environment-variables-copy (current-environment-variables))])
      (putenv "WEBRACKET_COMPILE_SERVER" "0")
      (apply system*/exit-code executable (map ~a args))))
  (define stdout (get-output-string out))
  (define stderr (get-output-string err))
  (display-to-file stdout (build-path work (string-append label ".stdout.log")))
  (display-to-file stderr (build-path work (string-append label ".stderr.log")))
  (set! operations (cons (hasheq 'case label 'status status 'stdout stdout 'stderr stderr
                               'milliseconds (- (current-inexact-monotonic-milliseconds) start)) operations))
  (unless (zero? status) (error 'primitive-semantics-regression "~a: ~a~a" label stdout stderr))
  (check-equal? stderr "")
  stdout)

;; check-output : string? boolean? -> void?
;;   Assert observations and the exact native/bootstrap transcript suffix.
(define (check-output output bootstrap?)
  (define in (open-input-string output))
  (define actual (read in))
  (check-equal? actual expected)
  ;; The module-free bootstrap printer prints the final displayln's void result.
  ;; Accept that exact known line, not arbitrary extra output or diagnostics.
  (check-equal? (port->string in) (if bootstrap? "\n#<void>\n" "\n")))

(write-source source #f)
(write-source native #t)
(test-case "native control with the explicit target fixnum range"
  (define output (invoke! "native" (find-system-path 'exec-file) (list "-y" native)))
  (printf "native actual output: ~a" output)
  (check-output output #f))

(for* ([runtime '("--split-runtime" "--no-split-runtime")] [simplify? '(#f #t)])
  (define label (format "~a-simplify-~a" (substring runtime 2) simplify?))
  (define dest (build-path work label))
  (test-case label
    (dynamic-wind
      void
      (lambda ()
        (invoke! (string-append label "-compile") (find-system-path 'exec-file)
                 (append (list "-y" (build-path repo "webracket.rkt") "--node" "--no-stdlib"
                               "--no-io-format-provider" runtime "--dest" dest)
                         (if simplify? '("--enable-simplify") '()) (list source)))
        (define output (invoke! label (find-executable-path "node") (list (build-path dest "probe.js"))))
        (printf "~a actual output: ~a" label output)
        (check-output output #t))
      (lambda () (when (directory-exists? dest) (delete-directory/files dest))))))

(call-with-output-file (build-path work "results.json")
  (lambda (out) (write-json (hasheq 'operations (reverse operations) 'cases (length cases) 'browsers '()) out)))
(printf "RESULTS ~a\n" (build-path work "results.json"))
