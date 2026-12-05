#lang racket/base

;; Run through tools/verify-separate.py tests with an explicit --racket.
(require json racket/file racket/format racket/port racket/runtime-path racket/system rackunit
         "support/primitive-comparison-call-cases.rkt")

(define-runtime-path repo "..")
(define work (make-temporary-file "comparison-contract-~a" 'directory (build-path repo "local")))
(define source (build-path work "repro.rkt"))
(define native (build-path work "native.rkt"))
(define compiler (build-path repo "webracket.rkt"))
(define expected
  (for/list ([row (in-list comparison-contract-cases)]) (list (car row) (caddr row))))
(define operations '())

(define forms
  `((define (runtime-apply proc args) (apply proc args))
    (define (observe thunk)
      (with-handlers ([exn:fail:contract? (lambda (e) 'contract)])
        (call-with-values thunk (lambda results (cons 'returned results)))))
    (displayln
     (list ,@(for/list ([row (in-list comparison-contract-cases)])
               `(list ',(car row) (observe (lambda () ,(cadr row)))))))))

;; emit! : path? boolean? -> void?
;;   Emit the same probes in the module-free compiler and native Racket.
(define (emit! path native?)
  (call-with-output-file path
    (lambda (out)
      (when native? (displayln "#lang racket/base" out))
      (for ([form (in-list forms)]) (write form out) (newline out)))))
(emit! source #f)
(emit! native #t)

;; invoke! : string? path? list? -> string?
;;   Keep stdout and stderr separately so the assertions inspect actual values.
(define (invoke! label executable args)
  (define out (open-output-string))
  (define err (open-output-string))
  (define status
    (parameterize ([current-directory repo] [current-output-port out] [current-error-port err])
      (apply system*/exit-code executable (map ~a args))))
  (define stdout (get-output-string out))
  (define stderr (get-output-string err))
  (set! operations (cons (hasheq 'case label 'status status 'stdout stdout 'stderr stderr) operations))
  (unless (zero? status) (error 'comparison-contract "~a: ~a~a" label stdout stderr))
  (check-equal? stderr "" label)
  stdout)

;; check-output! : string? string? string? -> void?
;;   Check every case and the expected top-level output suffix.
(define (check-output! label stdout suffix)
  (define in (open-input-string stdout))
  (define actual (read in))
  (printf "~a actual results ~s\n" label actual)
  (check-equal? (port->string in) suffix label)
  (check-equal? (map car actual) (map car expected) label)
  (for ([actual-row (in-list actual)] [expected-row (in-list expected)])
    (check-equal? actual-row expected-row (format "~a ~a" label (car expected-row)))))

(test-case "native comparison contracts check a later operand after false"
  (check-output! "native" (invoke! "native" (find-system-path 'exec-file) (list native)) "\n"))

(for* ([runtime '("--split-runtime" "--no-split-runtime")]
       [simplify? '(#f #t)])
  (define label (format "~a-simplify-~a" (substring runtime 2) simplify?))
  (test-case label
    (define dest (build-path work label))
    (dynamic-wind
      void
      (lambda ()
        (invoke! (string-append label "-compile") (find-system-path 'exec-file)
                 (append (list "-y" compiler "--node" "--no-stdlib" "--no-io-format-provider" runtime "--dest" dest)
                         (if simplify? '("--enable-simplify") '()) (list source)))
        (check-output! label
                       (invoke! label (find-executable-path "node") (list (build-path dest "repro.js")))
                       "\n#<void>\n"))
      (lambda () (when (directory-exists? dest) (delete-directory/files dest))))))

(call-with-output-file (build-path work "results.json")
  (lambda (out) (write-json (hasheq 'operations (reverse operations) 'browsers '()) out) (newline out)))
(printf "RESULTS ~a\n" (build-path work "results.json"))
