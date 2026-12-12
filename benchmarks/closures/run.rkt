#lang racket/base

(require json racket/file racket/list racket/runtime-path racket/string racket/system rackunit
         "../../pkgs/webracket-lib/compiler/cli-lib.rkt")

(define-runtime-path here ".")
(define-runtime-path root "../..")

;; Both interpreters run the same non-tail countdown. Keep its depth small
;; enough for the Wasm stack and repeat the entire evaluation instead.
(define countdown
  '(let ([Y (lambda (m)
              ((lambda (f) (m (lambda (a) ((f f) a))))
               (lambda (f) (m (lambda (a) ((f f) a))))))])
     (let ([count (Y (lambda (count)
                       (lambda (n)
                         (if (zero? n) 0 (+ 1 (count (- n 1)))))))])
       (count 100))))

(struct job (name iterations setup expression) #:transparent)

(define jobs
  (list (job 'tak       8 '() '(tak 18 12 6))
        (job 'cpstak    8 '() '(cpstak 18 12 6))
        (job 'scheme-c2 500 '() `((comp ',countdown '()) '()))
        (job 'scheme-i2 500 '() `(interp ',countdown '()))
        (job 'lattice2  1 '() '(run))
        (job 'mazefun   50 '() '(make-maze 11 11))
        (job 'nfa       10000
             '((define input (string->list (string-append (make-string 133 #\a) "bc"))))
             '(recursive-nfa input))))

;; prepare! : job? path? -> hash?
;;   Evaluate the workload on Racket and emit the same computation for WebRacket.
(define (prepare! j work)
  (define name (job-name j))
  (define forms (file->list (build-path here "kernels" (format "~a.sch" name))))
  (define bindings (append forms (job-setup j)))
  (define expr (job-expression j))
  (define answer (eval `(let () ,@bindings ,expr) (make-base-namespace)))
  (printf "~a reference ~s\n" name answer)
  (flush-output)
  ;; The host records the two clock imports around each batch. Returning
  ;; every result makes warmups and measured samples independently checkable.
  (define program
    `(let ()
       ,@bindings
       (let samples ([left 5] [answers '()])
         (if (zero? left)
             (format "~s" answers)
             (begin
               (current-inexact-milliseconds)
               (let ([answer (let loop ([n ,(job-iterations j)])
                               (let ([value ,expr])
                                 (if (= n 1) value (loop (sub1 n)))))])
                 (current-inexact-milliseconds)
                 (samples (sub1 left) (cons answer answers))))))))
  (write-to-file program (build-path work (format "~a.rkt" name)) #:exists 'replace)
  (hash 'name (symbol->string name) 'iterations (job-iterations j) 'expected (format "~s" (make-list 5 answer))))

;; compile! : path? symbol? -> real?
;;   Time one split build with a shared provider cache and a loaded compiler.
(define (compile! work name)
  (define args
    (vector "--split-runtime" "--no-stdlib" "--no-io-format-provider"
            "--no-expander-read-provider" "--no-expander-read-syntax-provider"
            "--provider-cache-dir" (path->string (build-path work "providers"))
            "--runtime-provider-cache-dir" (path->string (build-path work "runtime"))
            "--dest" (path->string work) (path->string (build-path work (format "~a.rkt" name)))))
  (define start (current-inexact-monotonic-milliseconds))
  (define status (run-webracket-cli-command (parse-webracket-cli args)))
  (define elapsed (- (current-inexact-monotonic-milliseconds) start))
  (unless (zero? status) (error 'compile! "~a failed" name))
  elapsed)

;; selected-jobs : -> (listof job?)
;;   Allow a focused measurement without silently accepting misspelled names.
(define (selected-jobs)
  (define names (map string->symbol (string-split (or (getenv "CLOSURE_CASES") ""))))
  (for ([name (in-list names)])
    (unless (findf (lambda (j) (eq? name (job-name j))) jobs)
      (error 'selected-jobs "unknown benchmark ~a" name)))
  (filter (lambda (j) (or (null? names) (memq (job-name j) names))) jobs))

;; benchmark! : path? path? -> void?
;;   Warm the compiler once, rotate build order and run the verified Node measurements.
(define (benchmark! work output)
  (define selected (selected-jobs))
  (define cases (for/list ([j (in-list selected)]) (prepare! j work)))
  (define builds (make-hash))
  (compile! work (job-name (first selected)))
  (for ([round (in-range 3)])
    (define offset (modulo round (length selected)))
    (for ([j (in-list (append (drop selected offset) (take selected offset)))])
      (define name (job-name j))
      (define ms (compile! work name))
      (hash-update! builds name (lambda (times) (append times (list ms))) '())))
  (call-with-output-file (build-path work "inputs.json")
    (lambda (out)
      (write-json (hash 'racket (version) 'cases cases 'builds builds) out)))
  (parameterize ([current-directory work])
    (unless (system* (find-executable-path "python3") "-B" (build-path here "measure.py") output)
      (error 'benchmark! "measurement or result verification failed")))
  (define report (call-with-input-file output read-json))
  (for ([j (in-list selected)])
    (define row (hash-ref (hash-ref report 'cases) (job-name j)))
    (check-equal? (hash-ref row 'iterations) (job-iterations j))
    (check-equal? (length (hash-ref row 'run_ms)) 9)
    (check-equal? (length (hash-ref row 'build_ms)) 3)))

(module+ test
  (define dir (simplify-path (build-path root "local" "closure-benchmarks")))
  (make-directory* dir)
  (define work (make-temporary-file "build-~a" 'directory dir))
  (define output (path-replace-extension work #".json"))
  (dynamic-wind
    void
    (lambda ()
      (parameterize ([current-directory root])
        (benchmark! work output)
        (printf "Closure measurements ~a\n" output)))
    (lambda () (delete-directory/files work))))
