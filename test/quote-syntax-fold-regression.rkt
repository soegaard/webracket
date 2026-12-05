#lang racket

(require json rackunit racket/runtime-path
         (only-in "support/primitive-fold-cases.rkt" syntax-quote-fold-cases))

(define-runtime-path repo "..")
(define work (make-temporary-file "quote-syntax-fold-regression-~a" 'directory (build-path repo "local")))
(define racket (find-system-path 'exec-file))
(define node (find-executable-path "node"))
(define operations '())
(define expected "(#f #f #t #t)\n")

;; invoke! : string? path? list? -> string?
;;   Capture the program or compiler transcript for each configuration.
(define (invoke! label executable args)
  (define out (open-output-string))
  (define err (open-output-string))
  (define status
    (parameterize ([current-directory repo] [current-output-port out] [current-error-port err])
      (apply system*/exit-code executable args)))
  (define stdout (get-output-string out))
  (define stderr (get-output-string err))
  (display-to-file stdout (build-path work (string-append label ".stdout.log")))
  (display-to-file stderr (build-path work (string-append label ".stderr.log")))
  (set! operations (cons (hasheq 'case label 'status status 'stdout stdout 'stderr stderr) operations))
  (check-equal? status 0 label)
  (check-equal? stderr "" label)
  stdout)

;; Keep these direct top-level calls in a small program so the regression
;; isolates the folder from module syntax-literal lookup inside lifted code.
(define body
  `(displayln (list ,@(map cadr syntax-quote-fold-cases) (boolean? #f) (not #f))))
(for ([name '("native.rkt" "bootstrap.rkt" "module.rkt")]
      [lang '("#lang racket/base" #f "#lang webracket/base")])
  (call-with-output-file (build-path work name)
    (lambda (out)
      (when lang (displayln lang out))
      (writeln body out))))

(test-case "native syntax quotes differ from literal false"
  (check-equal? (invoke! "native" racket (list (build-path work "native.rkt"))) expected))

(for* ([source '("bootstrap" "module")]
       [runtime '("--no-split-runtime" "--split-runtime")]
       [simplify? '(#f #t)])
  (define label (format "~a-~a-simplify-~a" source (substring runtime 2) simplify?))
  (define dest (build-path work label))
  (test-case label
    (dynamic-wind
      void
      (lambda ()
        (invoke! (string-append label "-compile") racket
                 (append (list "-y" (build-path repo "webracket.rkt") "--node" "--no-stdlib"
                               "--no-io-format-provider" runtime "--dest" dest)
                         (if simplify? '("--enable-simplify") '())
                         (list (build-path work (string-append source ".rkt")))))
        (define stdout (invoke! label node (list (build-path dest (string-append source ".js")))))
        (printf "~a actual: ~s\n" label stdout)
        (check-equal? stdout (string-append expected "#<void>\n")))
      (lambda ()
        (when (directory-exists? dest) (delete-directory/files dest))))))

(call-with-output-file (build-path work "results.json")
  (lambda (out) (write-json (hasheq 'operations (reverse operations) 'browsers '()) out)))
(printf "RESULTS ~a\n" (build-path work "results.json"))
